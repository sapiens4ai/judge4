module Worker (WorkerProgress (..), workerStopped, reviewUpload) where

import Config (Config, RuntimeConfig)
import Input (SourceIndex, Upload)
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Report (Finding, Report)
import Runtime (FailureCode, Prompt, Usage)

data WorkerProgress = AnswerReady [Finding] | NeedsAnotherCall | WaitingForReply deriving (Eq, Show)

workerStopped :: RuntimeConfig -> SourceIndex -> Usage -> WorkerProgress -> Maybe (Either FailureCode Report)
workerStopped = undefined

reviewUpload :: Manager -> Secret -> Config -> Prompt -> Upload -> IO (Usage, Either FailureCode Report)
reviewUpload = undefined
