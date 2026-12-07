/-
<?why> detect review regressions on known cases
<?what> benchmark cases matcher records and regression goals
<?how> score mechanisms per commit and compare observed running times
-/
import «Runtime.hs.spec»

namespace Eval

open Patch Input Report Runtime

abbrev CommitId := String

abbrev BugCount := Nat

abbrev CleanCaseCount := Nat

abbrev AlarmCount := Nat

structure Config where
  casesPath : {path : Path // path ≠ ""}
  matcherModel : {name : Model // name ≠ ""}
  matcherPromptVersion : {version : PromptVersion // version ≠ ""}
  minimumHits : {n : BugCount // 0 < n}
  maximumFalseAlarms : AlarmCount
  timedChangeLines : {n : LineCount // 0 < n}
  targetMedianSeconds : {n : Seconds // 0 < n}

inductive Language where
  | haskell | pureScript | lean
  deriving DecidableEq

inductive CaseKind where
  | bug (writtenMechanism : {text : Explanation // text ≠ ""})
  | clean
  deriving DecidableEq

structure BenchmarkCase where
  commit : CommitId
  language : Language
  kind : CaseKind
  deriving DecidableEq

inductive MatchDecision where
  | sameMechanism | differentMechanism | unsure
  deriving DecidableEq

structure MatcherCall where
  model : Model
  providerUrl : ProviderUrl
  promptVersion : PromptVersion
  writtenMechanism : Explanation
  finding : Finding
  reply : MatchDecision
  costMicrodollars : Microdollars
  deriving DecidableEq

structure HumanReferral where
  comparison : MatcherCall
  confirmed : Option Bool

structure CaseRun where
  benchmarkCase : BenchmarkCase
  reviewModel : Model
  reviewProvider : Provider
  reviewPromptVersion : PromptVersion
  runningSecondsExcludingQueue : Seconds
  reviewCostExcludingMatcher : Microdollars
  changedLines : LineCount
  providerWorkingNormally : Bool
  report : Option Report
  savedMatches : List MatcherCall
  humanReferrals : List HumanReferral

structure EvalResult where
  bugCases : BugCount
  cleanCases : CleanCaseCount
  bugHits : BugCount
  falseAlarms : AlarmCount
  failedReviews : ReviewCount
  matcherCostMicrodollars : Microdollars

/-<proposition>judge eval reviews every configured manifest case exactly once-/
def Benchmark (config : Config) (manifestPath : Path) (cases : List BenchmarkCase) (runs : List CaseRun) (result : EvalResult) : Prop :=
  let bugs : BugCount := cases.countP fun item => item.kind matches .bug _
  let clean : CleanCaseCount := cases.countP fun item => item.kind matches .clean
  let manifest : Prop := manifestPath = config.casesPath.val ∧ (cases.map BenchmarkCase.commit).Nodup
  let size : Prop := result.bugCases = bugs ∧ result.cleanCases = clean
  let coverage : Prop := (runs.map CaseRun.benchmarkCase).Perm cases
  manifest ∧ size ∧ coverage

/-<proposition>pin matcher requests to the configured url save replies and refer exactly the unsure replies-/
def MatcherRecords (config : Config) (runtime : Runtime.Config) (run : CaseRun) (observedCalls : List MatcherCall) : Prop :=
  let settings : Prop := ∀ call ∈ observedCalls,
    call.model = config.matcherModel.val ∧ call.promptVersion = config.matcherPromptVersion.val ∧
    call.providerUrl = runtime.providerUrl.val
  let comparisons : Prop := match run.benchmarkCase.kind, run.report with
    | .bug mechanism, some report => (observedCalls.map MatcherCall.finding).Perm report.findings ∧
      ∀ call ∈ observedCalls, call.writtenMechanism = mechanism.val
    | _, _ => observedCalls = []
  let unsure : List MatcherCall := observedCalls.filter fun call => call.reply == .unsure
  let referrals : Prop := (run.humanReferrals.map HumanReferral.comparison).Perm unsure
  let saved : Prop := run.savedMatches = observedCalls
  settings ∧ comparisons ∧ referrals ∧ saved

/-<proposition>each completed bug case contributes at most one confirmed mechanism match-/
def BugMechanismFound (run : CaseRun) : Prop :=
  let bug : Prop := run.benchmarkCase.kind matches .bug _
  let direct : Prop := ∃ call ∈ run.savedMatches, call.reply = .sameMechanism
  let human : Prop := ∃ referral ∈ run.humanReferrals, referral.comparison ∈ run.savedMatches ∧
    referral.comparison.reply = .unsure ∧ referral.confirmed = some true
  let hit : Prop := direct ∨ human
  bug ∧ run.report.isSome ∧ hit

/-<proposition>count hits clean findings failed reviews and matcher charges separately-/
def BenchmarkTotals (runs hits : List CaseRun) (result : EvalResult) : Prop :=
  let missesCorrect : Prop := ∃ misses, runs.Perm (hits ++ misses) ∧ ∀ run ∈ misses, ¬ BugMechanismFound run
  let hitsCorrect : Prop := (∀ run ∈ hits, BugMechanismFound run) ∧ hits.length = result.bugHits
  let clean : List CaseRun := runs.filter fun run => run.benchmarkCase.kind matches .clean
  let reports : List Report := clean.filterMap CaseRun.report
  let alarms : Prop := result.falseAlarms = (reports.map fun report => report.findings.length).sum
  let failures : Prop := result.failedReviews = runs.countP fun run => run.report.isNone
  let charges : List Microdollars := (runs.flatMap CaseRun.savedMatches).map MatcherCall.costMicrodollars
  let matcherCost : Prop := result.matcherCostMicrodollars = charges.sum
  missesCorrect ∧ hitsCorrect ∧ alarms ∧ failures ∧ matcherCost

/-<proposition>benchmark quality meets both configured regression targets-/
def QualityGoal (config : Config) (result : EvalResult) : Prop :=
  config.minimumHits.val ≤ result.bugHits ∧ result.falseAlarms ≤ config.maximumFalseAlarms

/-<proposition>the arithmetic median of eligible running times meets the configured target-/
def PerformanceGoal (config : Config) (runs : List CaseRun) : Prop :=
  let eligible : List CaseRun := runs.filter fun run => run.providerWorkingNormally && run.changedLines ≤ config.timedChangeLines.val
  let times : List Seconds := (eligible.map CaseRun.runningSecondsExcludingQueue).mergeSort
  let lower : Option Seconds := times[(times.length - 1) / 2]?
  let upper : Option Seconds := times[times.length / 2]?
  let withinTarget : Seconds → Seconds → Prop := fun lowerSeconds upperSeconds =>
    lowerSeconds + upperSeconds ≤ 2 * config.targetMedianSeconds.val
  match lower, upper with
  | some lowerSeconds, some upperSeconds => withinTarget lowerSeconds upperSeconds
  | _, _ => False

end Eval
