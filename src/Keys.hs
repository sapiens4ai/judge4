module Keys
  ( UserId (..), TokenComponent, KeyId (..), Secret, SHA256Digest, AuthorizationHeader (..), KeyRecord (..)
  , KeyRefusal (..), AuthRefusal (..)
  , tokenPart, tokenText, bearerHeader, sha256, digestHex, digestFromHex, providerKeyVariable, providerKey
  , providerAuthorization, generateKeyId, generateSecret, operatorKeyCreation, issuanceDisplay
  , operatorKeyRevocation, authenticated, requestIdentity
  ) where

import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Network.HTTP.Types (Header)

newtype UserId = UserId Text deriving (Eq, Ord, Show)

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
  deriving (Eq, Show)

data AuthRefusal
  = MissingAuthorization
  | MalformedAuthorization
  | UnknownKey
  | RevokedKey
  | WrongSecret
  deriving (Eq, Show)

tokenPart :: Text -> Either KeyRefusal TokenComponent

tokenText :: TokenComponent -> Text

bearerHeader :: AuthorizationHeader -> Either AuthRefusal (KeyId, Secret)

sha256 :: Secret -> SHA256Digest

digestHex :: SHA256Digest -> Text

digestFromHex :: Text -> Either KeyRefusal SHA256Digest

providerKeyVariable :: String

providerKey :: Maybe String -> Either KeyRefusal Secret

providerAuthorization :: Secret -> Header

generateKeyId :: IO KeyId

generateSecret :: IO Secret

operatorKeyCreation :: Map.Map KeyId KeyRecord -> UserId -> KeyId -> Secret -> Either KeyRefusal (Map.Map KeyId KeyRecord)

issuanceDisplay :: KeyId -> Secret -> Text

operatorKeyRevocation :: Map.Map KeyId KeyRecord -> KeyId -> Either KeyRefusal (Map.Map KeyId KeyRecord)

authenticated :: Map.Map KeyId KeyRecord -> KeyId -> Secret -> Either AuthRefusal UserId

requestIdentity :: Map.Map KeyId KeyRecord -> Maybe AuthorizationHeader -> Either AuthRefusal UserId
