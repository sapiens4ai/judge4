module Eval (EvalRefusal (..), evaluate) where

import Config
  ( AlarmCount, BugCount, CasesPath, Config, DataDir, EvalConfig, LineCount, Microdollars, ReviewCount, RuntimeConfig
  , Seconds
  )
import Data.ByteString (ByteString)
import Data.Text (Text)
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Numeric.Natural (Natural)
import Report (Explanation, Finding, Report)
import Runtime (Prompt)
import Storage (EpochMillis)

newtype CommitId = CommitId Text deriving (Eq, Ord, Show)

newtype CleanCaseCount = CleanCaseCount Natural deriving (Eq, Ord, Show)

data Language = Haskell | PureScript | Lean deriving (Eq, Show)

data CaseKind = Bug Explanation | Clean deriving (Eq, Show)

data BenchmarkCase = BenchmarkCase
  { commit :: CommitId
  , language :: Language
  , kind :: CaseKind
  }
  deriving (Eq, Show)

data MatchDecision = SameMechanism | DifferentMechanism | Unsure deriving (Eq, Show)

data MatcherCall = MatcherCall
  { writtenMechanism :: Explanation
  , finding :: Finding
  , reply :: MatchDecision
  , costMicrodollars :: Microdollars
  }
  deriving (Eq, Show)

data CaseRun = CaseRun
  { benchmarkCase :: BenchmarkCase
  , runningSecondsExcludingQueue :: Seconds
  , reviewCostExcludingMatcher :: Microdollars
  , changedLines :: LineCount
  , providerWorkingNormally :: Bool
  , report :: Maybe Report
  , savedMatches :: [MatcherCall]
  }
  deriving (Eq, Show)

data EvalResult = EvalResult
  { bugCases :: BugCount
  , cleanCases :: CleanCaseCount
  , bugHits :: BugCount
  , falseAlarms :: AlarmCount
  , failedReviews :: ReviewCount
  , matcherCostMicrodollars :: Microdollars
  }
  deriving (Eq, Show)

data EvalRefusal = UnreadableCases | MalformedCases | DuplicateCommit | GitFailed CommitId deriving (Eq, Show)

benchmark :: CasesPath -> ByteString -> Either EvalRefusal (FilePath, [BenchmarkCase])

caseUpload :: FilePath -> CommitId -> IO (Either EvalRefusal (ByteString, ByteString))

matcherRecords :: Manager -> Secret -> Config -> Prompt -> Explanation -> Finding -> IO MatcherCall

runCase :: Manager -> Secret -> Config -> Prompt -> Prompt -> FilePath -> BenchmarkCase -> IO (Either EvalRefusal CaseRun)

bugMechanismFound :: CaseRun -> Bool

benchmarkTotals :: [CaseRun] -> EvalResult

qualityGoal :: EvalConfig -> EvalResult -> Bool

performanceGoal :: EvalConfig -> [CaseRun] -> Bool

saveEvalResult :: DataDir -> EpochMillis -> EvalResult -> [CaseRun] -> IO ()

encodeEvalOutput :: RuntimeConfig -> EvalResult -> [CaseRun] -> ByteString

evaluate :: Manager -> Secret -> Config -> Prompt -> Prompt -> IO (Either EvalRefusal (ByteString, Bool))
