module Worker (WorkerProgress (..), workerStopped, reviewUpload) where

import Config (Config (..), Microdollars (..), RuntimeConfig (..), Seconds (..), positiveValue)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as Lazy
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import GHC.Clock (getMonotonicTimeNSec)
import Input (SourceIndex, Upload, uploadIndex)
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Network.HTTP.Types (statusCode)
import Report (Finding, Report (..), completedOutcome, nothingToReview)
import Runtime
  ( CallResult (..), FailureCode (..), ModelMessage (..), ModelReply (..), Prompt, ToolCall (..)
  , Usage (..), callModel, initialContext, reportedCharges, toolAccess, workerFailure
  )
import Storage (ReviewId (..))
import System.IO (stderr)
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

reviewUpload
  :: Manager -> Secret -> Config -> Prompt -> Maybe ReviewId -> Maybe Upload -> IO (Usage, Either FailureCode Report)
reviewUpload manager key config prompt reviewId upload = do
  started <- getMonotonicTimeNSec
  logEvent reviewId ["review_started"]
  ended <- case traverse (uploadIndex config.input) upload of
    Right (Just index) -> review started index False [Instructions, ReviewInput (initialContext runtime index)] []
    _ -> pure (Usage [] (Seconds 0), Left UploadUnreadable)
  ended <$ logEvent reviewId (endedFields ended)
  where
    runtime = config.runtime
    deadline = let Seconds limit = positiveValue runtime.runningSeconds in fromIntegral limit * 1000000000
    review started index waited messages calls = do
      elapsed <- subtract started <$> getMonotonicTimeNSec
      let usage = Usage calls (Seconds (fromIntegral (elapsed `div` 1000000000)))
          progress = if null calls && nothingToReview index then AnswerReady [] else progressAfter calls
          delay = if waited then 0 else retryDelay calls
      case workerStopped runtime index usage progress of
        Just result -> pure (usage, result)
        Nothing | delay > 0 -> do
          when (delay < remaining elapsed) $ logEvent reviewId ["retry", "wait_seconds=" ++ show (delay `div` 1000000)]
          threadDelay (min (remaining elapsed) delay)
          review started index True messages calls
        Nothing -> do
          let call = callModel manager key runtime prompt messages
          (status, result) <- fromMaybe (Nothing, InterruptedAtDeadline) <$> timeout (remaining elapsed) call
          let cost = case reportedCharges [result] of [Microdollars amount] -> show amount; _ -> "none"
              http = "http=" ++ maybe "none" (show . statusCode) status
          logEvent reviewId ["call_ended", "call=" ++ show (length calls + 1), http, "cost_microdollars=" ++ cost]
          review started index False (messages ++ followUp index result) (calls ++ [result])
    remaining elapsed = fromIntegral ((deadline - min deadline elapsed + 999) `div` 1000)
    followUp index result = case result of
      Returned _ (ToolCalls toolCalls) ->
        let answerTo toolCall@(ToolCall callId _ _) = ToolResult callId (toolAccess runtime index toolCall)
         in ModelTurn toolCalls : map answerTo toolCalls
      _ -> []

endedFields :: (Usage, Either FailureCode Report) -> [String]
endedFields (usage, result) =
  "review_ended" : either (\code -> ["status=failed", "error=" ++ wire code])
    (\report -> ["status=completed", "outcome=" ++ wire report.outcome]) result
    ++ ["calls=" ++ show (length calls), "cost_microdollars=" ++ show spent, "running_seconds=" ++ show elapsed]
  where
    calls = usage.callsIncludingRetries
    spent = sum [amount | Microdollars amount <- reportedCharges calls]
    Seconds elapsed = usage.elapsedRunningSeconds
    wire value = filter (/= '"') (Lazy.unpack (encode value))

logEvent :: Maybe ReviewId -> [String] -> IO ()
logEvent Nothing _ = pure ()
logEvent (Just (ReviewId review)) fields = do
  now <- formatTime defaultTimeLocale "%FT%TZ" <$> getCurrentTime
  void (try @IOException (Lazy.hPut stderr (Lazy.pack (unwords (now : Text.unpack review : fields) ++ "\n"))))

retryDelay :: [CallResult] -> Int
retryDelay calls = case length (takeWhile failed (reverse calls)) of
  0 -> 0
  failures -> min 30 (2 ^ (failures - 1)) * 1000000
  where
    failed result = case result of FailedAttempt _ _ -> True; _ -> False
