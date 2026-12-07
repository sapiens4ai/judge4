module Eval (EvalRefusal (..), evaluate) where

import Config
  ( AlarmCount (..), BugCount (..), CasesPath (..), Config (..), DataDir (..), EvalConfig (..), LineCount (..)
  , Microdollars (..), ReviewCount (..), RuntimeConfig (..), Seconds (..), nonblankValue, positiveValue
  )
import Control.Exception (IOException, try)
import Control.Monad (unless, (<$!>))
import Data.Aeson
  ( FromJSON (..), Options (..), ToJSON (..), Value (..), camelTo2, decodeStrict, defaultOptions, encode
  , genericParseJSON, genericToJSON, object, withObject, (.:), (.=)
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as Lazy
import Data.Char (isHexDigit, toLower)
import Data.List (genericLength, sort)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Generics (Generic)
import qualified Data.Yaml as Yaml
import Input (ArchiveBytes (..), PatchText (..), Upload (..))
import Keys (Secret)
import Network.HTTP.Client (Manager)
import Numeric.Natural (Natural)
import Patch (decodePatch, patchFileChangedLines)
import Report (Explanation (..), Finding, Report (..))
import Runtime (AttemptError (..), CallResult (..), Prompt, Usage (..), chatCompletion, reportedCharges)
import Storage (EpochMillis (..))
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Worker (reviewUpload)

newtype CommitId = CommitId Text deriving (Eq, Ord, Show) deriving newtype (FromJSON, ToJSON)

newtype CleanCaseCount = CleanCaseCount Natural deriving (Eq, Ord, Show) deriving newtype (ToJSON)

data Language = Haskell | PureScript | Lean deriving (Eq, Show, Generic)

newtype WrittenMechanism = WrittenMechanism Explanation deriving (Eq, Show) deriving newtype (FromJSON, ToJSON)

data CaseKind = Bug WrittenMechanism | Clean deriving (Eq, Show)

data BenchmarkCase = BenchmarkCase
  { commit :: CommitId
  , language :: Language
  , kind :: CaseKind
  }
  deriving (Eq, Show)

data MatchDecision = SameMechanism | DifferentMechanism | Unsure deriving (Eq, Show, Generic)

data MatcherCall = MatcherCall
  { writtenMechanism :: WrittenMechanism
  , finding :: Finding
  , reply :: MatchDecision
  , costMicrodollars :: Microdollars
  }
  deriving (Eq, Show, Generic)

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
  deriving (Eq, Show, Generic)

data EvalRefusal = UnreadableCases | MalformedCases | DuplicateCommit | GitFailed CommitId deriving (Eq, Show)

field :: String -> Key.Key
field = Key.fromString

snakeTags :: Options
snakeTags = defaultOptions {constructorTagModifier = camelTo2 '_'}

instance FromJSON Language where parseJSON = genericParseJSON defaultOptions {constructorTagModifier = map toLower}
instance FromJSON MatchDecision where parseJSON = genericParseJSON snakeTags
instance ToJSON MatchDecision where toJSON = genericToJSON snakeTags
instance ToJSON EvalResult
instance ToJSON MatcherCall

benchmark :: CasesPath -> ByteString -> Either EvalRefusal (FilePath, [BenchmarkCase])
benchmark (CasesPath casesFile) bytes = do
  value <- first (const MalformedCases) (Yaml.decodeEither' bytes)
  (repository, cases) <- maybe (Left MalformedCases) Right (parseMaybe manifest value)
  let commits = map (.commit) cases
  unless (Set.size (Set.fromList commits) == length commits) (Left DuplicateCommit)
  pure (takeDirectory casesFile </> repository, cases)
  where
    manifest = withObject "cases" $ \fields ->
      (,) <$> fields .: field "repository" <*> (fields .: field "cases" >>= traverse item)
    item = withObject "case" $ \fields -> do
      CommitId commit <- fields .: field "commit"
      unless (not (Text.null commit) && Text.all isHexDigit commit) (fail "a commit is a hexadecimal id")
      kind <- fields .: field "kind"
      caseKind <- case kind :: String of
        "clean" -> pure Clean
        "bug" -> Bug . WrittenMechanism . Explanation <$> (fields .: field "writtenMechanism" >>= nonblank)
        _ -> fail "a kind is bug or clean"
      BenchmarkCase (CommitId commit) <$> fields .: field "language" <*> pure caseKind
    nonblank text = if Text.null (Text.strip text) then fail "blank mechanism" else pure text

gitOutput :: FilePath -> [String] -> IO (Maybe ByteString)
gitOutput repository arguments = do
  let command = (proc "git" ("-C" : repository : arguments)) {std_out = CreatePipe, std_err = NoStream}
  ran <- try $ withCreateProcess command $ \_ output _ process -> do
    bytes <- maybe (pure ByteString.empty) ByteString.hGetContents output
    (,) bytes <$> waitForProcess process
  pure $ case ran of
    Right (bytes, ExitSuccess) -> Just bytes
    Right _ -> Nothing
    Left (_ :: IOException) -> Nothing

caseUpload :: FilePath -> CommitId -> IO (Either EvalRefusal Upload)
caseUpload repository commitId@(CommitId commit) = do
  let revision = Text.unpack commit
      diff = ["diff", "--no-color", "--no-ext-diff", "--no-textconv", "-M", "--src-prefix=a/", "--dst-prefix=b/"]
  archive <- gitOutput repository ["archive", "--format=tar.gz", revision]
  patch <- gitOutput repository (diff ++ [revision ++ "^", revision])
  pure (maybe (Left (GitFailed commitId)) Right (Upload <$> fmap ArchiveBytes archive <*> fmap PatchText patch))

matcherRecords :: Manager -> Secret -> Config -> Prompt -> WrittenMechanism -> Finding -> IO MatcherCall
matcherRecords manager key config prompt mechanism finding = do
  let comparison = object [field "writtenMechanism" .= mechanism, field "finding" .= finding]
      model = nonblankValue config.eval.matcherModel
      text = Encoding.decodeUtf8 (Lazy.toStrict (encode comparison))
  (cost, reply) <- chatCompletion manager key config.runtime model prompt text
  let decision = either (const Nothing) (decodeStrict . Encoding.encodeUtf8) reply >>= parseMaybe (.: field "decision")
  pure (MatcherCall mechanism finding (fromMaybe Unsure decision) (fromMaybe (Microdollars 0) cost))

runCase
  :: Manager -> Secret -> Config -> Prompt -> Prompt -> FilePath -> BenchmarkCase -> IO (Either EvalRefusal CaseRun)
runCase manager key config reviewer matcher repository benchmarkCase = do
  uploaded <- caseUpload repository benchmarkCase.commit
  case uploaded of
    Left refusal -> pure (Left refusal)
    Right upload@(Upload _ (PatchText patch)) -> do
      (usage, result) <- reviewUpload manager key config reviewer Nothing (Just upload)
      let report = either (const Nothing) Just result
          calls = usage.callsIncludingRetries
          cost = Microdollars (sum [amount | Microdollars amount <- reportedCharges calls])
          changedFiles = either (const []) id (decodePatch patch)
          changed = LineCount (sum [count | LineCount count <- map patchFileChangedLines changedFiles])
          normal = null [() | FailedAttempt failure _ <- calls, failure `elem` [ProviderError, RejectedByProvider]]
      savedMatches <- case (benchmarkCase.kind, report) of
        (Bug mechanism, Just saved) -> traverse (matcherRecords manager key config matcher mechanism) saved.findings
        _ -> pure []
      pure (Right (CaseRun benchmarkCase usage.elapsedRunningSeconds cost changed normal report savedMatches))

bugMechanismFound :: CaseRun -> Bool
bugMechanismFound run = isBug run && isJust run.report && any ((== SameMechanism) . (.reply)) run.savedMatches

isBug :: CaseRun -> Bool
isBug run = run.benchmarkCase.kind /= Clean

benchmarkTotals :: [CaseRun] -> EvalResult
benchmarkTotals runs =
  EvalResult
    { bugCases = BugCount (count isBug)
    , cleanCases = CleanCaseCount (count (not . isBug))
    , bugHits = BugCount (count bugMechanismFound)
    , falseAlarms = AlarmCount (sum [genericLength saved.findings | Just saved <- map (.report) cleanRuns])
    , failedReviews = ReviewCount (count (isNothing . (.report)))
    , matcherCostMicrodollars = Microdollars (sum [amount | Microdollars amount <- matcherCharges])
    }
  where
    matcherCharges = [call.costMicrodollars | run <- runs, call <- run.savedMatches]
    cleanRuns = filter (not . isBug) runs
    count :: (CaseRun -> Bool) -> Natural
    count chosen = genericLength (filter chosen runs)

qualityGoal :: EvalConfig -> EvalResult -> Bool
qualityGoal config result =
  positiveValue config.minimumHits <= result.bugHits && result.falseAlarms <= config.maximumFalseAlarms

performanceGoal :: EvalConfig -> [CaseRun] -> Bool
performanceGoal config runs =
  case (drop ((length times - 1) `div` 2) times, drop (length times `div` 2) times) of
    (lower : _, upper : _) -> lower + upper <= 2 * target
    _ -> False
  where
    Seconds target = positiveValue config.targetMedianSeconds
    eligible run = run.providerWorkingNormally && run.changedLines <= positiveValue config.timedChangeLines
    times = sort [seconds | run <- runs, eligible run, let Seconds seconds = run.runningSecondsExcludingQueue]

outputValue :: RuntimeConfig -> EvalResult -> [CaseRun] -> Value
outputValue config result runs = case toJSON result of
  Object totals -> Object (KeyMap.insert (field "runs") (toJSON (map runValue runs)) totals)
  totals -> totals
  where
    runValue run =
      object
        [ field "commit" .= run.benchmarkCase.commit, field "kind" .= (if isBug run then "bug" else "clean" :: String)
        , field "found" .= bugMechanismFound run, field "failed" .= isNothing run.report
        , field "runningSeconds" .= run.runningSecondsExcludingQueue
        , field "costMicrodollars" .= run.reviewCostExcludingMatcher
        , field "model" .= nonblankValue config.model, field "provider" .= nonblankValue config.provider
        , field "promptVersion" .= nonblankValue config.reviewerPromptVersion
        ]

saveEvalResult :: Config -> EpochMillis -> EvalResult -> [CaseRun] -> IO ()
saveEvalResult config (EpochMillis startMs) result runs = do
  let DataDir directory = nonblankValue config.dataDir
      target = directory </> "eval" </> (show startMs ++ ".json")
      record run = object [field "commit" .= run.benchmarkCase.commit, field "calls" .= run.savedMatches]
      saved =
        object
          [ field "result" .= outputValue config.runtime result runs
          , field "matcherModel" .= nonblankValue config.eval.matcherModel
          , field "matcherPromptVersion" .= nonblankValue config.eval.matcherPromptVersion
          , field "matcherCalls" .= map record runs
          ]
  createDirectoryIfMissing True (takeDirectory target)
  ByteString.writeFile (target ++ ".tmp") (Lazy.toStrict (encode saved))
  renameFile (target ++ ".tmp") target

encodeEvalOutput :: RuntimeConfig -> EvalResult -> [CaseRun] -> ByteString
encodeEvalOutput config result runs = Lazy.toStrict (encode (outputValue config result runs))

evaluate :: Manager -> Secret -> Config -> Prompt -> Prompt -> IO (Either EvalRefusal (ByteString, Bool))
evaluate manager key config reviewer matcher = do
  started <- EpochMillis . floor . (* 1000) <$> getPOSIXTime
  let casesPath@(CasesPath casesFile) = nonblankValue config.eval.casesPath
  stored <- try (ByteString.readFile casesFile)
  case first (\(_ :: IOException) -> UnreadableCases) stored >>= benchmark casesPath of
    Left refusal -> pure (Left refusal)
    Right (repository, cases) -> do
      failures <- traverse (\item -> either Just (const Nothing) <$!> caseUpload repository item.commit) cases
      case catMaybes failures of
        refusal : _ -> pure (Left refusal)
        [] -> runAll repository cases >>= traverse (finish started)
  where
    runAll _ [] = pure (Right [])
    runAll repository (benchmarkCase : rest) = do
      ran <- runCase manager key config reviewer matcher repository benchmarkCase
      either (pure . Left) (\run -> fmap (run :) <$> runAll repository rest) ran
    finish started runs = do
      let result = benchmarkTotals runs
      saveEvalResult config started result runs
      let goals = qualityGoal config.eval result && performanceGoal config.eval runs
      pure (encodeEvalOutput config.runtime result runs, goals)
