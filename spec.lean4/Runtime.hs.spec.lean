/-
<?why> bound review cost and isolate uploaded code
<?what> scheduling model access and accounting
<?how> constrain workers provider requests and tool observations
-/
import «Report.hs.spec»

namespace Runtime

open Patch Input Report

abbrev ReviewCount := Nat

abbrev Microdollars := Nat

abbrev Seconds := Nat

abbrev Tokens := Nat

abbrev CallCount := Nat

abbrev Model := String

abbrev Provider := String

abbrev ProviderUrl := String

abbrev SearchPattern := String

abbrev PromptVersion := String

abbrev MessageText := String

structure Config where
  concurrentReviews : {n : ReviewCount // 0 < n}
  waitingReviews : {n : ReviewCount // 0 < n}
  waitingReviewsPerUser : {n : ReviewCount // 0 < n}
  reviewCostMicrodollars : {n : Microdollars // 0 < n}
  startTokens : {n : Tokens // 0 < n}
  toolOutputBytes : {n : Bytes // 0 < n}
  modelCalls : {n : CallCount // 0 < n}
  runningSeconds : {n : Seconds // 0 < n}
  model : {name : Model // name ≠ ""}
  provider : {name : Provider // name ≠ ""}
  providerUrl : {url : ProviderUrl // url ≠ ""}
  reviewerPromptVersion : {version : PromptVersion // version ≠ ""}

inductive MessageOrigin where
  | serverPolicy | uploadedPatch | uploadedFile | toolResult
  deriving DecidableEq

structure StartContext where
  patch : List PatchFile
  listedOnly : List Change
  fullTexts : List TextFile
  omittedPaths : List Path
  tokenCount : Tokens
  additionalTokensToInclude : TextFile → Tokens

inductive ModelMessage where
  | instructions (origin : MessageOrigin) (content : MessageText)
  | data (origin : MessageOrigin) (content : MessageText)
  | reviewInput (context : StartContext)

inductive Tool where
  | readLines (path : Path) (startLine endLine : LineNumber)
  | grep (pattern : SearchPattern)
  | listFiles (directory : Path)

inductive ToolEffect where
  | readLine (path : Path) (lineNumber : LineNumber)
  | listDirectory (path : Path)
  | write | shell | network

structure ToolObservation where
  tool : Tool
  effects : List ToolEffect
  outputBytes : Bytes

inductive AttemptError where
  | providerError | unparseableReply | providerRejected
  deriving DecidableEq

inductive CallResult where
  | returned (usageCost : Option Microdollars)
  | failedAttempt (reason : AttemptError) (reportedCost : Option Microdollars)
  | interruptedAtDeadline
  deriving DecidableEq

structure ModelCall where
  isRetry : Bool
  messages : List ModelMessage
  tools : List ToolObservation
  startedAtRunningSeconds : Seconds
  endedAtRunningSeconds : Seconds
  model : Model
  provider : Provider
  providerUrl : ProviderUrl
  reviewerPromptVersion : PromptVersion
  trainingDisabled : Bool
  agreedRetention : Bool
  result : CallResult

structure Usage where
  callsIncludingRetries : List ModelCall
  elapsedRunningSeconds : Seconds

inductive FailureCode where
  | server_restarted | upload_unreadable | missing_usage | cost_limit | call_limit | time_limit | provider_rejected
  deriving DecidableEq

/-<proposition>admit only when both waiting limits have room-/
def QueueHasRoom (config : Config) (waitingTotal waitingForOwner : ReviewCount) : Prop :=
  waitingTotal < config.waitingReviews.val ∧ waitingForOwner < config.waitingReviewsPerUser.val

/-<proposition>background workers respect the running review limit-/
def WorkerCapacity (config : Config) (runningReviews : ReviewCount) : Prop :=
  runningReviews ≤ config.concurrentReviews.val

/-<proposition>the start context contains the patch and names all omitted surviving changed texts-/
def InitialContext (config : Config) (index : SourceIndex) (context : StartContext) : Prop :=
  let reviewedPath : Path → Prop := fun path => ∃ file ∈ index.changedFiles,
    ReviewsFile index file ∧ file.change.newPath = some path
  let eligible : TextFile → Prop := fun text => text ∈ index.textFiles ∧ reviewedPath text.path
  let contents : Prop := ∀ text ∈ context.fullTexts, eligible text
  let omitted : Prop := ∀ path, path ∈ context.omittedPaths ↔
    ∃ text, eligible text ∧ text.path = path ∧ text ∉ context.fullTexts
  let fits : Prop := ∀ text, eligible text → text ∉ context.fullTexts →
    config.startTokens.val < context.tokenCount + context.additionalTokensToInclude text
  let unique : Prop := (context.fullTexts.map TextFile.path).Nodup ∧ context.omittedPaths.Nodup
  let inventory : Prop := ∀ change, change ∈ context.listedOnly ↔
    ∃ file ∈ index.changedFiles, file.change = change ∧ ¬ ReviewsFile index file
  let patch : Prop := context.patch = index.changedFiles
  let budget : Prop := context.tokenCount ≤ config.startTokens.val
  patch ∧ inventory ∧ contents ∧ omitted ∧ fits ∧ unique ∧ budget

/-<proposition>tool effects stay inside uploaded regular files and directories and obey the requested range-/
def AllowedEffect (index : SourceIndex) (tool : Tool) (effect : ToolEffect) : Prop :=
  let readable : Path → LineNumber → Prop := fun path number =>
    ∃ file ∈ index.textFiles, file.path = path ∧ 0 < number ∧ number ≤ file.lines.length
  let directory : Path → Prop := fun path => path = "." ∨
    ∃ entry ∈ index.entries, (entry.path = path ∧ entry.kind = .directory) ∨ entry.path.startsWith (path ++ "/")
  let requestedLine : Path → LineNumber → LineNumber → Path → LineNumber → Prop := fun path startLine endLine file number =>
    path = file ∧ startLine ≤ number ∧ number ≤ endLine ∧ readable file number
  match tool, effect with
  | .readLines path startLine endLine, .readLine file number => requestedLine path startLine endLine file number
  | .grep _, .readLine file number => readable file number
  | .grep _, .listDirectory path => directory path
  | .listFiles path, .listDirectory actual => actual = path ∧ directory actual
  | _, _ => False

/-<proposition>tool output stays bounded and every observed effect is allowed-/
def ToolAccess (config : Config) (index : SourceIndex) (observation : ToolObservation) : Prop :=
  let bounded : Prop := observation.outputBytes ≤ config.toolOutputBytes.val
  let allowed : Prop := ∀ effect ∈ observation.effects, AllowedEffect index observation.tool effect
  bounded ∧ allowed

/-<proposition>uploaded files patches and tool results reach the model only as data-/
def RepositoryContentAsData (messages : List ModelMessage) : Prop :=
  ∀ origin content, .instructions origin content ∈ messages → origin = .serverPolicy

/-<proposition>every request including retries uses the configured model provider url and data terms-/
def ProviderRequest (config : Config) (call : ModelCall) : Prop :=
  let pinned : Prop := call.model = config.model.val ∧ call.provider = config.provider.val ∧
    call.providerUrl = config.providerUrl.val ∧
    call.reviewerPromptVersion = config.reviewerPromptVersion.val
  let handling : Prop := call.trainingDisabled ∧ call.agreedRetention
  pinned ∧ handling ∧ RepositoryContentAsData call.messages

/-<proposition>charges include every reported cost across calls and retries-/
def ReportedCharges (calls : List ModelCall) (charges : List Microdollars) : Prop :=
  charges = calls.filterMap fun call => match call.result with
    | .returned cost | .failedAttempt _ cost => cost
    | .interruptedAtDeadline => none

/-<proposition>another attempt requires remaining budget and no previous hard stop-/
def CallBudgetAllows (config : Config) (priorCalls : List ModelCall) : Prop :=
  let canFollow : ModelCall → Prop := fun call => call.result ≠ .returned none ∧ call.result ≠ .interruptedAtDeadline ∧
    ¬ (call.result matches .failedAttempt .providerRejected _)
  let priorResults : Prop := ∀ call ∈ priorCalls, canFollow call
  let withinCost : Prop := ∃ charges, ReportedCharges priorCalls charges ∧ charges.sum < config.reviewCostMicrodollars.val
  let withinCount : Prop := priorCalls.length < config.modelCalls.val
  priorResults ∧ withinCost ∧ withinCount

/-<proposition>each call including retries starts within budget and stops by the running deadline-/
def CallHistory (config : Config) (index : SourceIndex) (usage : Usage) : Prop :=
  let calls : List ModelCall := usage.callsIncludingRetries
  let deadline : Seconds := config.runningSeconds.val
  let ordered : Prop := calls.Pairwise fun earlier later => earlier.endedAtRunningSeconds ≤ later.startedAtRunningSeconds
  let admitted : Prop := ∀ position call, calls[position]? = some call → CallBudgetAllows config (calls.take position)
  let timing : ModelCall → Prop := fun call =>
    call.startedAtRunningSeconds < deadline ∧ call.startedAtRunningSeconds ≤ call.endedAtRunningSeconds ∧
    call.endedAtRunningSeconds ≤ usage.elapsedRunningSeconds
  let ended : ModelCall → Prop := fun call => match call.result with
    | .returned _ | .failedAttempt _ _ => call.endedAtRunningSeconds < deadline
    | .interruptedAtDeadline => call.endedAtRunningSeconds = deadline
  let valid : Prop := ∀ call ∈ calls, timing call ∧ ended call ∧ ProviderRequest config call ∧
    ∀ observation ∈ call.tools, ToolAccess config index observation
  let firstInput : ModelCall → Prop := fun firstCall =>
    let contexts : List StartContext := firstCall.messages.filterMap fun message => match message with
      | .reviewInput context => some context
      | _ => none
    ∃ context, contexts = [context] ∧ InitialContext config index context
  let startsReview : Prop := match calls with
    | [] => True
    | firstCall :: _ => ¬ NothingToReview index ∧ firstCall.isRetry = false ∧ firstInput firstCall
  let retries : Prop := ∀ pair ∈ calls.zip calls.tail,
    pair.2.isRetry = (pair.1.result matches .failedAttempt _ _)
  let withinTime : Prop := usage.elapsedRunningSeconds ≤ deadline
  ordered ∧ admitted ∧ valid ∧ startsReview ∧ retries ∧ withinTime

/-<proposition>time missing usage and a provider rejection stop the worker; other limits apply only to a needed call-/
def WorkerFailure (config : Config) (usage : Usage) (needsAnotherCall : Bool) (failure : Option FailureCode) : Prop :=
  let calls : List ModelCall := usage.callsIncludingRetries
  let atCostLimit : Prop := ∃ charges, ReportedCharges calls charges ∧ config.reviewCostMicrodollars.val ≤ charges.sum
  let atCallLimit : Prop := config.modelCalls.val ≤ calls.length
  let costFailure : Prop := atCostLimit ∧ failure = some .cost_limit
  let countFailure : Prop := atCallLimit ∧ failure = some .call_limit
  let canContinue : Prop := ¬ atCostLimit ∧ ¬ atCallLimit ∧ failure = none
  let budgetDecision : Prop := costFailure ∨ countFailure ∨ canContinue
  if config.runningSeconds.val ≤ usage.elapsedRunningSeconds then failure = some .time_limit
  else if calls.any (fun call => call.result == .returned none) then failure = some .missing_usage
  else if calls.any (fun call => call.result matches .failedAttempt .providerRejected _) then
    failure = some .provider_rejected
  else if needsAnotherCall then budgetDecision
  else failure = none

end Runtime
