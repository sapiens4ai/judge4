module Api
  ( OperatorCommand (..)
  , operatorCommand, serve
  ) where

import Config (Config, InputConfig)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import Input (Submission)
import Keys (KeyId (..), Secret, UserId (..), tokenPart)
import Network.HTTP.Client (Manager)
import Network.HTTP.Types (Method, Status)
import Network.Wai (Application, Request)
import Report (Report)
import Runtime (FailureCode, Prompt)
import Storage (AnyReview, ClientErrorCode, ReviewId, ReviewQueue)
import qualified Storage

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
route = undefined

clientErrorStatus :: ClientErrorCode -> Status
clientErrorStatus = undefined

responseStatus :: Response -> Status
responseStatus = undefined

encodeResponse :: Response -> ByteString
encodeResponse = undefined

readSubmission :: InputConfig -> Request -> IO Submission
readSubmission = undefined

submit :: Server -> UserId -> Submission -> IO Response
submit = undefined

ownedStatus :: AnyReview -> Response
ownedStatus = undefined

ownedResult :: AnyReview -> Response
ownedResult = undefined

readReview :: Server -> UserId -> ReviewId -> (AnyReview -> Response) -> IO Response
readReview = undefined

authorizedRoute :: Server -> UserId -> Request -> IO Response
authorizedRoute = undefined

requestContract :: Server -> Application
requestContract = undefined

runWorker :: Server -> IO ()
runWorker = undefined

serve :: Config -> Secret -> Prompt -> IO ()
serve = undefined
