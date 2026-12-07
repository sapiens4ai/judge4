module Worker (WorkerProgress (..), workerStopped, reviewUpload) where

import Config (Config (..), RuntimeConfig (..), Seconds (..), positiveValue)
import Control.Concurrent (threadDelay)
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTimeNSec)
import Input (SourceIndex, Upload, uploadIndex)
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Report (Finding, Report, completedOutcome, nothingToReview)
import Runtime
  ( CallResult (..), FailureCode (..), ModelMessage (..), ModelReply (..), Prompt, ToolCall (..), Usage (..), callModel
  , initialContext, toolAccess, workerFailure
  )
import System.Timeout (timeout)

data WorkerProgress = AnswerReady [Finding] | NeedsAnotherCall | WaitingForReply deriving (Eq, Show)

workerStopped :: RuntimeConfig -> SourceIndex -> Usage -> WorkerProgress -> Maybe (Either FailureCode Report)
workerStopped config index usage progress =
  case (workerFailure config usage (progress == NeedsAnotherCall), progress) of
    (Just failure, _) -> Just (Left failure)
    (Nothing, AnswerReady candidates) -> Just (Right (completedOutcome index candidates))
    (Nothing, _) -> Nothing

progressAfter :: [CallResult] -> WorkerProgress
progressAfter calls = case reverse calls of
  Returned _ (Answer candidates) : _ -> AnswerReady candidates
  InterruptedAtDeadline : _ -> WaitingForReply
  _ -> NeedsAnotherCall

reviewUpload :: Manager -> Secret -> Config -> Prompt -> Upload -> IO (Usage, Either FailureCode Report)
reviewUpload manager key config prompt upload = do
  started <- getMonotonicTimeNSec
  case uploadIndex config.input upload of
    Left _ -> pure (Usage [] (Seconds 0), Left UploadUnreadable)
    Right index -> review started index [Instructions, ReviewInput (initialContext runtime index)] []
  where
    runtime = config.runtime
    Seconds limit = positiveValue runtime.runningSeconds
    deadline = fromIntegral limit * 1000000000
    review started index messages calls = do
      elapsed <- subtract started <$> getMonotonicTimeNSec
      let usage = Usage calls (Seconds (fromIntegral (elapsed `div` 1000000000)))
          progress = if null calls && nothingToReview index then AnswerReady [] else progressAfter calls
      case workerStopped runtime index usage progress of
        Just result -> pure (usage, result)
        Nothing -> do
          let call = callModel manager key runtime prompt messages
          result <- fromMaybe InterruptedAtDeadline <$> timeout (remaining elapsed) call
          answered <- subtract started <$> getMonotonicTimeNSec
          threadDelay (min (remaining answered) (retryDelay (calls ++ [result])))
          review started index (messages ++ followUp index result) (calls ++ [result])
    remaining elapsed = fromIntegral ((deadline - min deadline elapsed + 999) `div` 1000)
    followUp index result = case result of
      Returned _ (ToolCalls toolCalls) ->
        let answerTo toolCall@(ToolCall callId _ _) = ToolResult callId (toolAccess runtime index toolCall)
         in ModelTurn toolCalls : map answerTo toolCalls
      _ -> []

retryDelay :: [CallResult] -> Int
retryDelay calls = case length (takeWhile failed (reverse calls)) of
  0 -> 0
  failures -> min 30 (2 ^ (failures - 1)) * 1000000
  where
    failed result = case result of
      FailedAttempt _ _ -> True
      _ -> False
