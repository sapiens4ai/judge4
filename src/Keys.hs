module Keys
  ( UserId (..), TokenComponent, KeyId (..), Secret, SHA256Digest, AuthorizationHeader (..), KeyRecord (..)
  , KeyRefusal (..), AuthRefusal (..)
  , tokenPart, tokenText, bearerHeader, sha256, digestHex, digestFromHex, providerKeyVariable, providerKey
  , providerAuthorization, generateKeyId, generateSecret, operatorKeyCreation, issuanceDisplay
  , operatorKeyRevocation, authenticated, requestIdentity
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON, ToJSON, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Char (isDigit, isSpace)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Word (Word8)
import Network.HTTP.Types (Header, hAuthorization)
import System.Entropy (getEntropy)

newtype UserId = UserId Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

newtype TokenComponent = TokenComponent Text deriving (Eq, Ord, Show)

newtype KeyId = KeyId TokenComponent deriving (Eq, Ord, Show)

newtype Secret = Secret Text

newtype SHA256Digest = SHA256Digest ByteString deriving (Eq, Show)

newtype AuthorizationHeader = AuthorizationHeader ByteString

data KeyRecord = KeyRecord
  { keyId :: KeyId
  , owner :: UserId
  , sha256OfSecret :: SHA256Digest
  , revoked :: Bool
  }
  deriving (Eq, Show)

data KeyRefusal
  = MalformedTokenPart
  | MalformedSecret
  | MalformedDigest
  | KeyIdInUse
  | UnknownKeyId
  | MissingProviderKey
  | MalformedKeyFile
  deriving (Eq, Show)

data AuthRefusal
  = MissingAuthorization
  | MalformedAuthorization
  | UnknownKey
  | RevokedKey
  | WrongSecret
  deriving (Eq, Show)

tokenPart :: Text -> Either KeyRefusal TokenComponent
tokenPart text
  | not (Text.null text) && Text.all tokenCharacter text = Right (TokenComponent text)
  | otherwise = Left MalformedTokenPart

tokenCharacter :: Char -> Bool
tokenCharacter character = ('a' <= character && character <= 'z') || isDigit character

tokenText :: TokenComponent -> Text
tokenText (TokenComponent text) = text

bearerPrefix :: ByteString
bearerPrefix = Char8.pack "Bearer judge_sk_"

bearerHeader :: AuthorizationHeader -> Either AuthRefusal (KeyId, Secret)
bearerHeader (AuthorizationHeader header) =
  case Text.splitOn (Text.pack "_") . Encoding.decodeLatin1 <$> ByteString.stripPrefix bearerPrefix header of
    Just [keyText, secretText] -> case (tokenPart keyText, tokenPart secretText) of
      (Right keyPart, Right secretPart) -> Right (KeyId keyPart, Secret (tokenText secretPart))
      _ -> Left MalformedAuthorization
    _ -> Left MalformedAuthorization

sha256 :: Secret -> SHA256Digest
sha256 (Secret text) = SHA256Digest (SHA256.hash (Encoding.encodeUtf8 text))

digestHex :: SHA256Digest -> Text
digestHex (SHA256Digest digest) =
  Encoding.decodeLatin1 (Lazy.toStrict (Builder.toLazyByteString (Builder.byteStringHex digest)))

digestFromHex :: Text -> Either KeyRefusal SHA256Digest
digestFromHex text
  | Text.length text == 64 = SHA256Digest . ByteString.pack <$> hexBytes (Char8.unpack (Encoding.encodeUtf8 text))
  | otherwise = Left MalformedDigest

hexBytes :: String -> Either KeyRefusal [Word8]
hexBytes (high : low : rest) = (:) <$> ((\h l -> h * 16 + l) <$> hexDigit high <*> hexDigit low) <*> hexBytes rest
hexBytes [] = Right []
hexBytes [_] = Left MalformedDigest

hexDigit :: Char -> Either KeyRefusal Word8
hexDigit character = maybe (Left MalformedDigest) Right (lookup character (zip "0123456789abcdef" [0 ..]))

providerKeyVariable :: String
providerKeyVariable = "JUDGE_PROVIDER_KEY"

providerKey :: Maybe String -> Either KeyRefusal Secret
providerKey (Just value) | not (all isSpace value) = Right (Secret (Text.pack value))
providerKey _ = Left MissingProviderKey

providerAuthorization :: Secret -> Header
providerAuthorization (Secret text) = (hAuthorization, Char8.pack "Bearer " <> Encoding.encodeUtf8 text)

tokenAlphabet :: ByteString
tokenAlphabet = Char8.pack "abcdefghijklmnopqrstuvwxyz0123456789"

randomToken :: Int -> IO Text
randomToken size = go []
  where
    alphabetSize = ByteString.length tokenAlphabet
    unbiased byte = fromIntegral byte < 256 - 256 `mod` alphabetSize
    character byte = Char8.index tokenAlphabet (fromIntegral byte `mod` alphabetSize)
    go collected
      | length collected >= size = pure (Text.pack (take size collected))
      | otherwise = do
          bytes <- getEntropy size
          go (collected <> map character (filter unbiased (ByteString.unpack bytes)))

generateKeyId :: IO KeyId
generateKeyId = KeyId . TokenComponent <$> randomToken 16

generateSecret :: IO Secret
generateSecret = Secret <$> randomToken 40

operatorKeyCreation
  :: Map.Map KeyId KeyRecord -> UserId -> KeyId -> Secret -> Either KeyRefusal (Map.Map KeyId KeyRecord)
operatorKeyCreation keys owner keyId secret@(Secret secretText)
  | Map.member keyId keys = Left KeyIdInUse
  | Text.length secretText /= 40 || isLeft (tokenPart secretText) = Left MalformedSecret
  | otherwise = Right (Map.insert keyId KeyRecord {keyId, owner, sha256OfSecret = sha256 secret, revoked = False} keys)

issuanceDisplay :: KeyId -> Secret -> Text
issuanceDisplay (KeyId keyPart) (Secret secretText) =
  let token = Text.concat [Text.pack "judge_sk_", tokenText keyPart, Text.pack "_", secretText]
   in Encoding.decodeUtf8Lenient (Lazy.toStrict (encode (object [Key.fromString "key" .= token])))

operatorKeyRevocation :: Map.Map KeyId KeyRecord -> KeyId -> Either KeyRefusal (Map.Map KeyId KeyRecord)
operatorKeyRevocation keys keyId = case Map.lookup keyId keys of
  Just record -> Right (Map.insert keyId record {revoked = True} keys)
  Nothing -> Left UnknownKeyId

authenticated :: Map.Map KeyId KeyRecord -> KeyId -> Secret -> Either AuthRefusal UserId
authenticated keys keyId secret = case Map.lookup keyId keys of
  Nothing -> Left UnknownKey
  Just record
    | record.revoked -> Left RevokedKey
    | record.sha256OfSecret /= sha256 secret -> Left WrongSecret
    | otherwise -> Right record.owner

requestIdentity :: Map.Map KeyId KeyRecord -> Maybe AuthorizationHeader -> Either AuthRefusal UserId
requestIdentity keys header = do
  value <- maybe (Left MissingAuthorization) Right header
  (keyId, secret) <- bearerHeader value
  authenticated keys keyId secret
