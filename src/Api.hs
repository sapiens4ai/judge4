module Api
  ( OperatorCommand (..)
  , operatorCommand, serve
  ) where

import Config (Config, InputConfig)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Input (Submission)
import Keys (KeyId, Secret, UserId)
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

route :: Method -> [Text] -> Maybe Endpoint

clientErrorStatus :: ClientErrorCode -> Status

responseStatus :: Response -> Status

encodeResponse :: Response -> ByteString

readSubmission :: InputConfig -> Request -> IO Submission

submit :: Server -> UserId -> Submission -> IO Response

ownedStatus :: AnyReview -> Response

ownedResult :: AnyReview -> Response

readReview :: Server -> UserId -> ReviewId -> (AnyReview -> Response) -> IO Response

authorizedRoute :: Server -> UserId -> Request -> IO Response

requestContract :: Server -> Application

runWorker :: Server -> IO ()

serve :: Config -> Secret -> Prompt -> IO ()
