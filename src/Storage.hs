module Storage
  ( ReviewId (..), EpochMillis (..), ClientErrorCode (..), Status (..), Metadata (..), Review (..), AnyReview (..)
  , ReviewQueue
  , newReviewId, startWorker, completeReview, failReview, encodeReport, encodeFailure, createReview, readUpload
  , statusChange, lookupFolder, restartRecovery, readKeyFile, updateKeyFile, newQueue, enqueue, dequeue
  ) where

import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (TVar)
import Config (DataDir, RuntimeConfig)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import Keys (KeyId, KeyRecord, KeyRefusal, UserId)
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

startWorker :: EpochMillis -> Review 'Queued -> Review 'Running

completeReview :: EpochMillis -> Report -> Review 'Running -> Review 'Completed

failReview :: EpochMillis -> FailureCode -> Review 'Running -> Review 'Failed

restartFailure :: EpochMillis -> AnyReview -> Maybe (Review 'Failed)

failureMessage :: FailureCode -> PublicMessage

encodeReport :: Report -> ByteString

decodeReport :: ByteString -> Maybe Report

encodeFailure :: FailureCode -> ByteString

decodeFailure :: ByteString -> Maybe FailureCode

durableWrite :: FilePath -> ByteString -> IO ()

createReview :: DataDir -> Metadata -> ByteString -> ByteString -> IO (Review 'Queued)

readUpload :: DataDir -> Review 'Running -> IO (Maybe (ByteString, ByteString))

statusChange :: DataDir -> Review status -> IO ()

lookupFolder :: DataDir -> ReviewId -> IO (Maybe AnyReview)

restartRecovery :: DataDir -> EpochMillis -> IO ()

readKeyFile :: DataDir -> IO (Map.Map KeyId KeyRecord)

updateKeyFile :: DataDir -> (Map.Map KeyId KeyRecord -> Either KeyRefusal (Map.Map KeyId KeyRecord)) -> IO (Either KeyRefusal ())

newQueue :: IO ReviewQueue

enqueue :: RuntimeConfig -> ReviewQueue -> UserId -> IO (Review 'Queued) -> IO (Maybe (Review 'Queued))

dequeue :: ReviewQueue -> IO (Review 'Queued)
