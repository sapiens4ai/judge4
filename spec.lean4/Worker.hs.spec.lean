/-
<?why> resolve each running review with its own upload
<?what> worker progress retries and terminal results
<?how> check the call history and the final decision
-/
import «Runtime.hs.spec»

namespace Worker

open Input Report Runtime

inductive WorkerProgress where
  | answerReady (candidates : List Finding)
  | needsAnotherCall
  | waitingForReply

/-<proposition>the worker finishes or fails using the queued upload and observed call history-/
def WorkerStopped (config : Runtime.Config) (index : SourceIndex) (usage : Usage)
    (progress : WorkerProgress) (result : Except FailureCode Report) : Prop :=
  let history : Prop := CallHistory config index usage
  let emptyPatch : Prop := NothingToReview index → progress = .answerReady [] ∧ usage.elapsedRunningSeconds < config.runningSeconds.val
  let retryDue : Prop := ∃ call, usage.callsIncludingRetries.getLast? = some call ∧
    (call.result matches .failedAttempt _ _)
  let retry : Prop := retryDue → progress = .needsAnotherCall
  let answered : List Finding → Prop := fun candidates =>
    usage.callsIncludingRetries = [] → candidates = [] ∧ NothingToReview index
  let interrupted : Prop := (progress = .waitingForReply) ↔ ∃ call ∈ usage.callsIncludingRetries, call.result = .interruptedAtDeadline
  let resolved : Prop := match result with
    | .ok report => ∃ candidates, progress = .answerReady candidates ∧ answered candidates ∧ WorkerFailure config usage false none ∧
      ServerPartition index candidates report ∧ CompletedOutcome index report
    | .error reason =>
      let unreadableUpload : Prop := reason = .upload_unreadable ∧ usage.callsIncludingRetries = []
      unreadableUpload ∨ WorkerFailure config usage (progress matches .needsAnotherCall) (some reason)
  history ∧ emptyPatch ∧ interrupted ∧ retry ∧ resolved

end Worker
