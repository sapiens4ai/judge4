module Worker (WorkerProgress (..), workerStopped, reviewUpload) where

import Config (Config, RuntimeConfig)
import Data.ByteString (ByteString)
import Input (SourceIndex)
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Report (Finding, Report)
import Runtime (FailureCode, Prompt, Usage)

data WorkerProgress = AnswerReady [Finding] | NeedsAnotherCall | WaitingForReply deriving (Eq, Show)

workerStopped :: RuntimeConfig -> SourceIndex -> Usage -> WorkerProgress -> Either FailureCode Report

reviewUpload :: Manager -> Secret -> Config -> Prompt -> ByteString -> ByteString -> IO (Usage, Either FailureCode Report)
