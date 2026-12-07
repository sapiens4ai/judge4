module Storage
  ( ReviewId (..), EpochMillis (..), ClientErrorCode (..), Status (..), Metadata (..), Review (..), AnyReview (..)
  , ReviewQueue
  , newReviewId, startWorker, completeReview, failReview, encodeReport, encodeFailure, createReview, readUpload
  , statusChange, lookupFolder, restartRecovery, readKeyFile, updateKeyFile, newQueue, enqueue, dequeue
  ) where

import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (TVar)
import Control.Exception (IOException, bracket, try)
import Config (DataDir (..), RuntimeConfig)
import Data.Aeson (Value (..), decodeStrict, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import GHC.IO.Handle.Lock (LockMode (..), hLock)
import Input (Upload)
import Keys
  ( KeyId (..), KeyRecord (..), KeyRefusal (..), UserId (..), digestFromHex, digestHex, tokenPart, tokenText
  )
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import System.IO.Error (isDoesNotExistError)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import qualified System.Posix.IO.ByteString as PosixBytes
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)
import Numeric.Natural (Natural)
import Report (Report)
import Runtime (FailureCode)

newtype ReviewId = ReviewId Text deriving (Eq, Ord, Show)

newtype PublicMessage = PublicMessage Text deriving (Eq, Show)

newtype EpochMillis = EpochMillis Natural deriving (Eq, Ord, Show)

data ClientErrorCode = Unauthorized | NotFound | Conflict | QueueFull | InvalidInput | InputOverLimit deriving (Eq, Show)

data Status = Queued | Running | Completed | Failed deriving (Eq, Show)

data Metadata = Metadata
  { reviewId :: ReviewId
  , owner :: UserId
  , createdAtMs :: EpochMillis
  , startedAtMs :: Maybe EpochMillis
  , endedAtMs :: Maybe EpochMillis
  }
  deriving (Eq, Show)

data Review (status :: Status) where
  QueuedReview :: Metadata -> Review 'Queued
  RunningReview :: Metadata -> Review 'Running
  CompletedReview :: Metadata -> Report -> Review 'Completed
  FailedReview :: Metadata -> FailureCode -> Review 'Failed

data AnyReview = forall status. AnyReview (Review status)

data ReviewQueue = ReviewQueue (MVar ()) (TVar (Seq.Seq (Review 'Queued)))

newReviewId :: IO ReviewId
newReviewId = undefined

startWorker :: EpochMillis -> Review 'Queued -> Review 'Running
startWorker = undefined

completeReview :: EpochMillis -> Report -> Review 'Running -> Review 'Completed
completeReview = undefined

failReview :: EpochMillis -> FailureCode -> Review 'Running -> Review 'Failed
failReview = undefined

restartFailure :: EpochMillis -> AnyReview -> Maybe (Review 'Failed)
restartFailure = undefined

failureMessage :: FailureCode -> PublicMessage
failureMessage = undefined

encodeReport :: Report -> ByteString
encodeReport = undefined

decodeReport :: ByteString -> Maybe Report
decodeReport = undefined

encodeFailure :: FailureCode -> ByteString
encodeFailure = undefined

decodeFailure :: ByteString -> Maybe FailureCode
decodeFailure = undefined

durableWrite :: FilePath -> ByteString -> IO ()
durableWrite path bytes = do
  let temporary = path <> ".tmp"
  bracket (openFd temporary WriteOnly defaultFileFlags {creat = Just 0o600, trunc = True}) closeFd $ \descriptor -> do
    writeAll descriptor bytes
    fileSynchronise descriptor
  renameFile temporary path

writeAll :: Fd -> ByteString -> IO ()
writeAll descriptor bytes
  | ByteString.null bytes = pure ()
  | otherwise = do
      written <- PosixBytes.fdWrite descriptor bytes
      writeAll descriptor (ByteString.drop (fromIntegral written) bytes)

createReview :: DataDir -> Metadata -> Upload -> IO (Review 'Queued)
createReview = undefined

readUpload :: DataDir -> Review 'Running -> IO (Maybe Upload)
readUpload = undefined

statusChange :: DataDir -> Review status -> IO ()
statusChange = undefined

lookupFolder :: DataDir -> ReviewId -> IO (Maybe AnyReview)
lookupFolder = undefined

restartRecovery :: DataDir -> EpochMillis -> IO ()
restartRecovery = undefined

keyFilePath :: DataDir -> FilePath
keyFilePath (DataDir directory) = directory </> "keys.json"

encodeKeyFile :: Map.Map KeyId KeyRecord -> ByteString
encodeKeyFile keys = Lazy.toStrict (encode (Object (KeyMap.fromList (map keyEntry (Map.elems keys)))))
  where
    keyEntry record =
      let KeyId part = record.keyId
          UserId owner = record.owner
       in ( Key.fromText (tokenText part)
          , object
              [ Key.fromString "owner" .= owner
              , Key.fromString "revoked" .= record.revoked
              , Key.fromString "sha256OfSecret" .= digestHex record.sha256OfSecret
              ]
          )

decodeKeyFile :: ByteString -> Maybe (Map.Map KeyId KeyRecord)
decodeKeyFile bytes = case decodeStrict bytes of
  Just (Object entries) -> Map.fromList <$> traverse decodeKeyEntry (KeyMap.toList entries)
  _ -> Nothing

decodeKeyEntry :: (Key.Key, Value) -> Maybe (KeyId, KeyRecord)
decodeKeyEntry (name, Object fields) = do
  keyId <- KeyId <$> either (const Nothing) Just (tokenPart (Key.toText name))
  String owner <- KeyMap.lookup (Key.fromString "owner") fields
  Bool revoked <- KeyMap.lookup (Key.fromString "revoked") fields
  String digest <- KeyMap.lookup (Key.fromString "sha256OfSecret") fields
  sha256OfSecret <- either (const Nothing) Just (digestFromHex digest)
  pure (keyId, KeyRecord {keyId, owner = UserId owner, sha256OfSecret, revoked})
decodeKeyEntry _ = Nothing

storedKeys :: DataDir -> IO (Maybe (Map.Map KeyId KeyRecord))
storedKeys dataDir = do
  stored <- try (ByteString.readFile (keyFilePath dataDir))
  pure $ case stored of
    Right bytes -> decodeKeyFile bytes
    Left (failure :: IOException)
      | isDoesNotExistError failure -> Just Map.empty
      | otherwise -> Nothing

readKeyFile :: DataDir -> IO (Map.Map KeyId KeyRecord)
readKeyFile dataDir = fromMaybe Map.empty <$> storedKeys dataDir

updateKeyFile :: DataDir -> (Map.Map KeyId KeyRecord -> Either KeyRefusal (Map.Map KeyId KeyRecord)) -> IO (Either KeyRefusal ())
updateKeyFile dataDir@(DataDir directory) change = do
  createDirectoryIfMissing True directory
  withFile (directory </> "keys.lock") AppendMode $ \lock -> do
    hLock lock ExclusiveLock
    stored <- storedKeys dataDir
    case change <$> stored of
      Nothing -> pure (Left MalformedDigest)
      Just (Left refusal) -> pure (Left refusal)
      Just (Right updated) -> Right () <$ durableWrite (keyFilePath dataDir) (encodeKeyFile updated)

newQueue :: IO ReviewQueue
newQueue = undefined

enqueue :: RuntimeConfig -> ReviewQueue -> UserId -> IO (Review 'Queued) -> IO (Maybe (Review 'Queued))
enqueue = undefined

dequeue :: ReviewQueue -> IO (Review 'Queued)
dequeue = undefined
