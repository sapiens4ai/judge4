module Api
  ( OperatorCommand (..)
  , operatorCommand, serve
  ) where

import Config
  ( Bytes (..), Config (..), DataDir, Host (..), InputConfig (..), ReviewCount (..), RuntimeConfig (..), nonblankValue
  , portNumber, positiveValue
  )
import Control.Concurrent.Async (concurrently_, race_, replicateConcurrently_)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forever, mfilter, void)
import Data.Aeson (encode, object, (.=))
import Data.Foldable (traverse_)
import qualified Data.Aeson.Key as Key
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (uncons)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Input (InputRefusal (..), Submission (..), admissible, decodeSubmission)
import Keys (AuthorizationHeader (..), KeyId (..), Secret, UserId (..), requestIdentity, tokenPart)
import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Method, Status, hAuthorization, hContentType, methodGet, methodPost)
import qualified Network.HTTP.Types as Http
import Network.Wai
  ( Application, Request, getRequestBodyChunk, pathInfo, requestHeaders, requestMethod, responseLBS
  , setRequestBodyChunks
  )
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setOnException, setPort)
import Network.Wai.Parse
  ( FileInfo (..), RequestParseException, defaultParseRequestBodyOptions, lbsBackEnd, parseRequestBodyEx
  )
import Report (Report)
import Runtime (FailureCode (..), Prompt)
import Storage
  ( AnyReview (..), ClientErrorCode (..), EpochMillis (..), Metadata (..), Review (..), ReviewId (..), ReviewQueue
  )
import qualified Storage
import System.Posix.Signals (Handler (..), installHandler, sigTERM)
import Worker (reviewUpload)

data OperatorCommand = Serve | CreateKey UserId | RevokeKey KeyId | Evaluate deriving (Eq, Show)

data Endpoint = PostReviews | GetStatus ReviewId | GetResult ReviewId deriving (Eq, Show)

data Response
  = Accepted ReviewId
  | StatusReply Storage.Status
  | ReportReply Report
  | FailedReply FailureCode
  | ErrorReply ClientErrorCode
  deriving (Eq, Show)

data Server = Server
  { config :: Config
  , providerKey :: Secret
  , reviewerPrompt :: Prompt
  , manager :: Manager
  , queue :: ReviewQueue
  }

operatorCommand :: [String] -> Maybe (FilePath, OperatorCommand)
operatorCommand ["--config", path, "serve"] = Just (path, Serve)
operatorCommand ["--config", path, "eval"] = Just (path, Evaluate)
operatorCommand ["--config", path, "keys", "create", user]
  | not (null user) = Just (path, CreateKey (UserId (Text.pack user)))
operatorCommand ["--config", path, "keys", "revoke", keyId] =
  either (const Nothing) (\part -> Just (path, RevokeKey (KeyId part))) (tokenPart (Text.pack keyId))
operatorCommand _ = Nothing

route :: Method -> [Text] -> Maybe Endpoint
route method segments = case map Text.unpack segments of
  ["v1", "reviews"] | method == methodPost -> Just PostReviews
  ["v1", "reviews", review] | method == methodGet -> GetStatus <$> reviewId review
  ["v1", "reviews", review, "result"] | method == methodGet -> GetResult <$> reviewId review
  _ -> Nothing
  where
    reviewId text
      | not (null text) && '/' `notElem` text = Just (ReviewId (Text.pack text))
      | otherwise = Nothing

clientErrorStatus :: ClientErrorCode -> Status
clientErrorStatus code = case code of
  Unauthorized -> Http.status401
  NotFound -> Http.status404
  Conflict -> Http.status409
  QueueFull -> Http.status429
  InvalidInput -> Http.status400
  InputOverLimit -> Http.status413

clientErrorMessage :: ClientErrorCode -> String
clientErrorMessage code = case code of
  Unauthorized -> "a valid API key is required"
  NotFound -> "no such review or route"
  Conflict -> "the review has not finished"
  QueueFull -> "the review queue is full; try again later"
  InvalidInput -> "the upload is not a valid source archive and git patch"
  InputOverLimit -> "the upload is over a size limit"

responseStatus :: Response -> Status
responseStatus response = case response of
  Accepted _ -> Http.status202
  ErrorReply code -> clientErrorStatus code
  _ -> Http.status200

encodeResponse :: Response -> ByteString
encodeResponse response = case response of
  Accepted (ReviewId review) -> json [field "id" .= review]
  StatusReply status -> json [field "status" .= status]
  ReportReply report -> Storage.encodeReport report
  FailedReply code -> Storage.encodeFailure code
  ErrorReply code -> json [field "code" .= code, field "message" .= clientErrorMessage code]
  where
    field = Key.fromString
    json = Lazy.toStrict . encode . object

readSubmission :: InputConfig -> Request -> IO Submission
readSubmission config request = do
  (size, chunks) <- cappedBody 0 []
  parts <- if size > limit then pure [] else multipartFiles chunks
  let part name = lookup (Char8.pack name) parts
  pure (decodeSubmission config (Bytes size) (part "source") (part "patch"))
  where
    Bytes limit = positiveValue config.requestBytes
    cappedBody size chunks = do
      chunk <- getRequestBodyChunk request
      let total = size + fromIntegral (ByteString.length chunk)
      if ByteString.null chunk || total > limit then pure (total, reverse chunks) else cappedBody total (chunk : chunks)
    multipartFiles chunks = do
      remaining <- newIORef chunks
      let next rest = maybe ([], ByteString.empty) (\(chunk, later) -> (later, chunk)) (uncons rest)
          replay = atomicModifyIORef' remaining next
      parsed <- try (parseRequestBodyEx defaultParseRequestBodyOptions lbsBackEnd (setRequestBodyChunks replay request))
      let contents (_, files) = [(name, Lazy.toStrict info.fileContent) | (name, info) <- files]
      pure (either (\(_ :: RequestParseException) -> []) contents parsed)

epochNow :: IO EpochMillis
epochNow = EpochMillis . floor . (* 1000) <$> getPOSIXTime

dataDirectory :: Server -> DataDir
dataDirectory server = nonblankValue server.config.dataDir

submit :: Server -> UserId -> Submission -> IO Response
submit server owner submission = case (admissible server.config.input submission, submission.upload) of
  (Left OverLimit, _) -> pure (ErrorReply InputOverLimit)
  (Right (), Just upload) -> do
    created <- try $ do
      review <- Storage.newReviewId
      now <- epochNow
      let create = Storage.createReview (dataDirectory server) (Metadata review owner now Nothing Nothing) upload
      (review <$) <$> Storage.enqueue server.config.runtime server.queue owner create
    pure $ case created of
      Right (Just review) -> Accepted review
      Right Nothing -> ErrorReply QueueFull
      Left (_ :: IOException) -> ErrorReply QueueFull
  _ -> pure (ErrorReply InvalidInput)

ownedStatus :: AnyReview -> Response
ownedStatus (AnyReview review) = StatusReply $ case review of
  QueuedReview _ -> Storage.Queued
  RunningReview _ -> Storage.Running
  CompletedReview _ _ -> Storage.Completed
  FailedReview _ _ -> Storage.Failed

ownedResult :: AnyReview -> Response
ownedResult (AnyReview review) = case review of
  CompletedReview _ report -> ReportReply report
  FailedReview _ code -> FailedReply code
  _ -> ErrorReply Conflict

reviewOwner :: AnyReview -> UserId
reviewOwner (AnyReview review) = case review of
  QueuedReview metadata -> metadata.owner
  RunningReview metadata -> metadata.owner
  CompletedReview metadata _ -> metadata.owner
  FailedReview metadata _ -> metadata.owner

readReview :: Server -> UserId -> ReviewId -> (AnyReview -> Response) -> IO Response
readReview server requester review serveOwned = do
  found <- Storage.lookupFolder (dataDirectory server) review
  pure (maybe (ErrorReply NotFound) serveOwned (mfilter ((== requester) . reviewOwner) found))

authorizedRoute :: Server -> UserId -> Request -> IO Response
authorizedRoute server owner request = case route (requestMethod request) (pathInfo request) of
  Just PostReviews -> readSubmission server.config.input request >>= submit server owner
  Just (GetStatus review) -> readReview server owner review ownedStatus
  Just (GetResult review) -> readReview server owner review ownedResult
  Nothing -> pure (ErrorReply NotFound)

requestContract :: Server -> Application
requestContract server request respond = do
  keys <- Storage.readKeyFile (dataDirectory server)
  let header = AuthorizationHeader <$> lookup hAuthorization (requestHeaders request)
  response <- case requestIdentity keys header of
    Left _ -> pure (ErrorReply Unauthorized)
    Right owner -> authorizedRoute server owner request
  let json = [(hContentType, Char8.pack "application/json")]
  respond (responseLBS (responseStatus response) json (Lazy.fromStrict (encodeResponse response)))

queuedId :: Review 'Storage.Queued -> ReviewId
queuedId (QueuedReview metadata) = metadata.reviewId

runWorker :: Server -> IO ()
runWorker server = forever $ do
  queued <- Storage.dequeue server.queue
  started <- epochNow
  let running = Storage.startWorker started queued
      dataDir = dataDirectory server
  outcome <- try $ do
    Storage.statusChange dataDir running
    upload <- Storage.readUpload dataDir running
    let reviewId = Just (queuedId queued)
    result <- snd <$> reviewUpload server.manager server.providerKey server.config server.reviewerPrompt reviewId upload
    ended <- epochNow
    either (Storage.statusChange dataDir . (\code -> Storage.failReview ended code running))
      (Storage.statusChange dataDir . (\report -> Storage.completeReview ended report running)) result
  either (traverse_ throwIO . (fromException :: SomeException -> Maybe SomeAsyncException)) pure outcome

serve :: Config -> Secret -> Prompt -> IO ()
serve config key prompt = do
  epochNow >>= Storage.restartRecovery (nonblankValue config.dataDir)
  manager <- newTlsManager
  queue <- Storage.newQueue
  stop <- newEmptyMVar
  void (installHandler sigTERM (CatchOnce (void (tryPutMVar stop ()))) Nothing)
  let server = Server {config, providerKey = key, reviewerPrompt = prompt, manager, queue}
      Host host = nonblankValue config.host
      ReviewCount workers = positiveValue config.runtime.concurrentReviews
      settings =
        setHost (fromString (Text.unpack host)) . setPort (fromIntegral (portNumber config.port)) $
          setOnException (\_ _ -> pure ()) defaultSettings
  race_ (takeMVar stop) $
    concurrently_
      (runSettings settings (requestContract server))
      (replicateConcurrently_ (fromIntegral workers) (runWorker server))
