module Storage
  ( ReviewId (..), EpochMillis (..), ClientErrorCode (..), Status (..), Metadata (..), Review (..), AnyReview (..)
  , ReviewQueue
  , newReviewId, startWorker, completeReview, failReview, encodeReport, encodeFailure, createReview, readUpload
  , statusChange, lookupFolder, restartRecovery, readKeyFile, updateKeyFile, newQueue, enqueue, dequeue
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (IOException, bracket, try)
import Config (DataDir (..), ReviewCount (..), RuntimeConfig)
import Data.Aeson
  ( FromJSON (..), Options (..), ToJSON (..), camelTo2, decodeStrict, defaultOptions, encode
  , genericParseJSON, genericToJSON, object, withObject, (.:), (.=)
  )
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Lazy
import Data.Either (isRight)
import Control.Monad ((>=>))
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import GHC.Generics (Generic)
import GHC.IO.Handle.Lock (LockMode (..), hLock)
import Input (ArchiveBytes (..), PatchText (..), Upload (..))
import Keys
  ( KeyId (..), KeyRecord (..), KeyRefusal (..), UserId (..), digestFromHex, digestHex, tokenPart, tokenText
  )
import System.Directory (createDirectoryIfMissing, listDirectory, removePathForcibly, renameDirectory, renameFile)
import System.Entropy (getEntropy)
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (..), withFile)
import System.IO.Error (isDoesNotExistError)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import qualified System.Posix.IO.ByteString as PosixBytes
import System.Posix.Types (Fd)
import System.Posix.Unistd (fileSynchronise)
import Numeric.Natural (Natural)
import Report (Report)
import Runtime (FailureCode (..), queueHasRoom)

newtype ReviewId = ReviewId Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

newtype PublicMessage = PublicMessage Text deriving (Eq, Show) deriving newtype (ToJSON)

newtype EpochMillis = EpochMillis Natural deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

data ClientErrorCode = Unauthorized | NotFound | Conflict | QueueFull | InvalidInput | InputOverLimit
  deriving (Eq, Show, Generic)

data Status = Queued | Running | Completed | Failed deriving (Eq, Show, Generic)

data Metadata = Metadata
  { reviewId :: ReviewId
  , owner :: UserId
  , createdAtMs :: EpochMillis
  , startedAtMs :: Maybe EpochMillis
  , endedAtMs :: Maybe EpochMillis
  }
  deriving (Eq, Show, Generic)

data Review (status :: Status) where
  QueuedReview :: Metadata -> Review 'Queued
  RunningReview :: Metadata -> Review 'Running
  CompletedReview :: Metadata -> Report -> Review 'Completed
  FailedReview :: Metadata -> FailureCode -> Review 'Failed

data AnyReview = forall status. AnyReview (Review status)

data ReviewQueue = ReviewQueue (MVar ()) (TVar (Seq.Seq (Review 'Queued)))

wire :: Options
wire = defaultOptions {constructorTagModifier = camelTo2 '_'}

instance ToJSON ClientErrorCode where toJSON = genericToJSON wire
instance ToJSON Status where toJSON = genericToJSON wire
instance FromJSON Status where parseJSON = genericParseJSON wire

field :: String -> Key.Key
field = Key.fromString

metadataWire :: Options
metadataWire = defaultOptions {fieldLabelModifier = \name -> if name == "reviewId" then "id" else name}

instance ToJSON Metadata where toJSON = genericToJSON metadataWire
instance FromJSON Metadata where parseJSON = genericParseJSON metadataWire

data StoredKey = StoredKey {owner :: UserId, revoked :: Bool, sha256OfSecret :: Text} deriving (Generic)

instance ToJSON StoredKey
instance FromJSON StoredKey

newReviewId :: IO ReviewId
newReviewId = ReviewId . hex <$> getEntropy 16
  where
    hex = Encoding.decodeLatin1 . Lazy.toStrict . Builder.toLazyByteString . Builder.byteStringHex

startWorker :: EpochMillis -> Review 'Queued -> Review 'Running
startWorker now (QueuedReview metadata) = RunningReview metadata {startedAtMs = Just now}

completeReview :: EpochMillis -> Report -> Review 'Running -> Review 'Completed
completeReview now report (RunningReview metadata) = CompletedReview metadata {endedAtMs = Just now} report

failReview :: EpochMillis -> FailureCode -> Review 'Running -> Review 'Failed
failReview now code (RunningReview metadata) = FailedReview metadata {endedAtMs = Just now} code

restartFailure :: EpochMillis -> AnyReview -> Maybe (Review 'Failed)
restartFailure now (AnyReview review) = case review of
  QueuedReview metadata -> Just (failReview now ServerRestarted (RunningReview metadata))
  RunningReview _ -> Just (failReview now ServerRestarted review)
  _ -> Nothing

failureMessage :: FailureCode -> PublicMessage
failureMessage code = PublicMessage . Text.pack $ case code of
  ServerRestarted -> "the server restarted before the review finished"
  UploadUnreadable -> "the stored upload could not be read when the review started"
  MissingUsage -> "the model provider returned no usage for a call"
  CostLimit -> "the review needed another model call after reaching its cost limit"
  CallLimit -> "the review needed another model call after reaching its call limit"
  TimeLimit -> "the review reached its running time limit"
  ProviderRejected -> "the model provider rejected the request"

encodeReport :: Report -> ByteString
encodeReport = Lazy.toStrict . encode

decodeReport :: ByteString -> Maybe Report
decodeReport = decodeStrict

encodeFailure :: FailureCode -> ByteString
encodeFailure code = Lazy.toStrict (encode (object [field "code" .= code, field "message" .= failureMessage code]))

decodeFailure :: ByteString -> Maybe FailureCode
decodeFailure bytes = decodeStrict bytes >>= parseMaybe (withObject "error" (.: field "code"))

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

reviewFolder :: DataDir -> ReviewId -> FilePath
reviewFolder (DataDir directory) (ReviewId text) = directory </> "reviews" </> Text.unpack text

stagingFolder :: DataDir -> FilePath
stagingFolder (DataDir directory) = directory </> "staging"

uploadFiles :: [FilePath]
uploadFiles = ["source.tar.gz", "change.patch"]

writeReview :: FilePath -> Review status -> IO ()
writeReview folder review = case review of
  QueuedReview metadata -> publish metadata Queued
  RunningReview metadata -> publish metadata Running
  CompletedReview metadata report -> save "report.json" (encodeReport report) >> finish metadata Completed
  FailedReview metadata code -> save "error.json" (encodeFailure code) >> finish metadata Failed
  where
    save name = durableWrite (folder </> name)
    publish, finish :: Metadata -> Status -> IO ()
    publish metadata status = do
      durableWrite (folder </> "metadata.json") (Lazy.toStrict (encode metadata))
      durableWrite (folder </> "status.json") (Lazy.toStrict (encode (object [field "status" .= status])))
    finish metadata status = traverse_ (removePathForcibly . (folder </>)) uploadFiles >> publish metadata status

createReview :: DataDir -> Metadata -> Upload -> IO (Review 'Queued)
createReview dataDir metadata (Upload (ArchiveBytes archive) (PatchText patch)) = do
  let target = reviewFolder dataDir metadata.reviewId
      staging = stagingFolder dataDir </> takeFileName target
  createDirectoryIfMissing True staging
  traverse_ (\(name, bytes) -> durableWrite (staging </> name) bytes) (zip uploadFiles [archive, patch])
  writeReview staging (QueuedReview metadata)
  createDirectoryIfMissing True (target </> "..")
  renameDirectory staging target
  pure (QueuedReview metadata)

readUpload :: DataDir -> Review 'Running -> IO (Maybe Upload)
readUpload dataDir (RunningReview metadata) = do
  let folder = reviewFolder dataDir metadata.reviewId
  stored <- try (traverse (ByteString.readFile . (folder </>)) uploadFiles)
  pure $ case stored of
    Right [archive, patch] -> Just (Upload (ArchiveBytes archive) (PatchText patch))
    Right _ -> Nothing
    Left (_ :: IOException) -> Nothing

statusChange :: DataDir -> Review status -> IO ()
statusChange dataDir review = writeReview (reviewFolder dataDir (metadataOf review).reviewId) review

metadataOf :: Review status -> Metadata
metadataOf review = case review of
  QueuedReview metadata -> metadata
  RunningReview metadata -> metadata
  CompletedReview metadata _ -> metadata
  FailedReview metadata _ -> metadata

storedJson :: FilePath -> (ByteString -> Maybe a) -> IO (Maybe a)
storedJson path decode = either (\(_ :: IOException) -> Nothing) decode <$> try (ByteString.readFile path)

lookupFolder :: DataDir -> ReviewId -> IO (Maybe AnyReview)
lookupFolder dataDir reviewId@(ReviewId text)
  | not (isRight (tokenPart text)) = pure Nothing
  | otherwise = do
      let folder = reviewFolder dataDir reviewId
      metadata <- storedJson (folder </> "metadata.json") decodeStrict
      let statusField = parseMaybe (withObject "status" (.: field "status"))
      status <- storedJson (folder </> "status.json") (decodeStrict >=> statusField)
      case (metadata, status) of
        (Just stored, Just Queued) -> pure (Just (AnyReview (QueuedReview stored)))
        (Just stored, Just Running) -> pure (Just (AnyReview (RunningReview stored)))
        (Just stored, Just Completed) ->
          fmap (AnyReview . CompletedReview stored) <$> storedJson (folder </> "report.json") decodeReport
        (Just stored, Just Failed) ->
          fmap (AnyReview . FailedReview stored) <$> storedJson (folder </> "error.json") decodeFailure
        _ -> pure Nothing

restartRecovery :: DataDir -> EpochMillis -> IO ()
restartRecovery dataDir@(DataDir directory) now = do
  removePathForcibly (stagingFolder dataDir)
  listed <- try (listDirectory (directory </> "reviews"))
  let names = either (\(_ :: IOException) -> []) id listed
  found <- traverse (lookupFolder dataDir . ReviewId . Text.pack) names
  traverse_ (traverse_ (statusChange dataDir) . (>>= restartFailure now)) found

keyFilePath :: DataDir -> FilePath
keyFilePath (DataDir directory) = directory </> "keys.json"

encodeKeyFile :: Map.Map KeyId KeyRecord -> ByteString
encodeKeyFile keys = Lazy.toStrict (encode (Map.fromList (map stored (Map.elems keys))))
  where
    stored record =
      let KeyId part = record.keyId
       in (tokenText part, StoredKey record.owner record.revoked (digestHex record.sha256OfSecret))

decodeKeyFile :: ByteString -> Maybe (Map.Map KeyId KeyRecord)
decodeKeyFile bytes = decodeStrict bytes >>= fmap Map.fromList . traverse keyRecord . Map.toList
  where
    keyRecord :: (Text, StoredKey) -> Maybe (KeyId, KeyRecord)
    keyRecord (name, stored) = do
      keyId <- KeyId <$> either (const Nothing) Just (tokenPart name)
      digest <- either (const Nothing) Just (digestFromHex stored.sha256OfSecret)
      pure (keyId, KeyRecord keyId stored.owner digest stored.revoked)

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

updateKeyFile
  :: DataDir -> (Map.Map KeyId KeyRecord -> Either KeyRefusal (Map.Map KeyId KeyRecord)) -> IO (Either KeyRefusal ())
updateKeyFile dataDir@(DataDir directory) change = do
  createDirectoryIfMissing True directory
  withFile (directory </> "keys.lock") AppendMode $ \lock -> do
    hLock lock ExclusiveLock
    stored <- storedKeys dataDir
    case change <$> stored of
      Nothing -> pure (Left MalformedKeyFile)
      Just (Left refusal) -> pure (Left refusal)
      Just (Right updated) -> Right () <$ durableWrite (keyFilePath dataDir) (encodeKeyFile updated)

newQueue :: IO ReviewQueue
newQueue = ReviewQueue <$> newMVar () <*> newTVarIO Seq.empty

enqueue :: RuntimeConfig -> ReviewQueue -> UserId -> IO (Review 'Queued) -> IO (Maybe (Review 'Queued))
enqueue config (ReviewQueue admission waiting) owner create = withMVar admission $ \() -> do
  queued <- readTVarIO waiting
  let ownWaiting = Seq.filter (\review -> (metadataOf review).owner == owner) queued
      count = ReviewCount . fromIntegral . Seq.length
  if queueHasRoom config (count queued) (count ownWaiting)
    then do
      review <- create
      Just review <$ atomically (modifyTVar' waiting (Seq.|> review))
    else pure Nothing

dequeue :: ReviewQueue -> IO (Review 'Queued)
dequeue (ReviewQueue _ waiting) = atomically $ do
  queued <- readTVar waiting
  case Seq.viewl queued of
    Seq.EmptyL -> retry
    review Seq.:< rest -> review <$ writeTVar waiting rest
