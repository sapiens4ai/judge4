/-
<?why> retain only finished review records
<?what> durable state and restart recovery
<?how> constrain state changes stored items and publication order
-/
import «Keys.hs.spec»
import «Worker.hs.spec»

namespace Storage

open Input Report Runtime Keys Worker

abbrev ReviewId := String

abbrev PublicMessage := String

abbrev EpochMillis := Nat

abbrev WriteOrder := Nat

inductive ClientErrorCode where
  | unauthorized | not_found | conflict | queue_full | invalid_input | input_over_limit
  deriving DecidableEq

structure ErrorBody (Code : Type) where
  code : Code
  message : PublicMessage

inductive Status where
  | queued | running | completed | failed

inductive ReviewState where
  | queued (index : SourceIndex)
  | running (index : SourceIndex)
  | completed (report : Report)
  | failed (error : ErrorBody FailureCode)

structure Metadata where
  id : ReviewId
  owner : UserId
  createdAtMs : EpochMillis
  startedAtMs : Option EpochMillis
  endedAtMs : Option EpochMillis

inductive StoredItem where
  | metadata | status | report | error
  | archive | patch | unpackedFiles | modelOutput | toolOutput | other
  deriving DecidableEq

inductive WriteTarget where
  | keyFile
  | report (id : ReviewId) (value : Report)
  | error (id : ReviewId) (value : ErrorBody FailureCode)
  | status (id : ReviewId) (value : Status)
  | otherFile

inductive WriteMethod where
  | atomicReplace | inPlace

structure FileWrite where
  target : WriteTarget
  method : WriteMethod
  started : WriteOrder
  finished : WriteOrder

structure ReviewFolder where
  metadata : Metadata
  state : ReviewState
  stored : List StoredItem

inductive ReviewEvent where
  | startWorker (runningReviewsBeforeStart : ReviewCount)
  | workerStopped (usage : Usage) (progress : WorkerProgress)
  | restartServer

/-<proposition>terminal folders contain exactly the metadata status and saved report or error-/
def TerminalStorage (folder : ReviewFolder) : Prop :=
  match folder.state with
  | .completed _ => folder.stored.Perm [.metadata, .status, .report]
  | .failed _ => folder.stored.Perm [.metadata, .status, .error]
  | .queued _ | .running _ => True

/-<proposition>all file writes are atomic and key file writes never overlap-/
def DurableWrites (writesInStartOrder : List FileWrite) : Prop :=
  let atomic : Prop := ∀ write ∈ writesInStartOrder, write.method = .atomicReplace ∧ write.started < write.finished
  let keyWrites : List FileWrite := writesInStartOrder.filter fun write => write.target matches .keyFile
  let serialized : Prop := keyWrites.Pairwise fun earlier later => earlier.finished ≤ later.started
  atomic ∧ serialized

/-<proposition>every terminal status publication follows the saved payload of that same review-/
def TerminalWrites (folder : ReviewFolder) (writes : List FileWrite) : Prop :=
  let id : ReviewId := folder.metadata.id
  let published : WriteTarget → Status → Prop := fun payload status =>
    let statusWrite : FileWrite → Prop := fun write => write.target = .status id status
    let payloadSaved : FileWrite → Prop := fun publication =>
      ∃ save ∈ writes, save.target = payload ∧ save.finished < publication.finished
    let consistent : Prop := ∀ write ∈ writes, match write.target with
      | .report writtenReview _ | .error writtenReview _ => writtenReview = id → write.target = payload
      | .status writtenReview .completed | .status writtenReview .failed => writtenReview = id → statusWrite write
      | _ => True
    let publicationExists : Prop := ∃ write ∈ writes, statusWrite write
    let ordered : Prop := ∀ write ∈ writes, statusWrite write → payloadSaved write
    publicationExists ∧ ordered ∧ consistent
  match folder.state with
  | .completed report => published (.report id report) .completed
  | .failed error => published (.error id error) .failed
  | .queued _ | .running _ => True

/-<proposition>starting and ending a review timestamp its metadata and persist its terminal state-/
def StatusChange (config : Runtime.Config) (event : ReviewEvent) (nowMs : EpochMillis)
    (writes : List FileWrite) (folderBefore folderAfter : ReviewFolder) : Prop :=
  let metadata : Metadata := folderBefore.metadata
  let started : Prop := metadata.createdAtMs ≤ nowMs ∧
    folderAfter.metadata = { metadata with startedAtMs := some nowMs }
  let ended : Prop := metadata.createdAtMs ≤ nowMs ∧ (∀ start, metadata.startedAtMs = some start → start ≤ nowMs) ∧
    folderAfter.metadata = { metadata with endedAtMs := some nowMs }
  let clock : Usage → Prop := fun usage => ∃ start, metadata.startedAtMs = some start ∧
    usage.elapsedRunningSeconds = (nowMs - start) / 1000 ∧ nowMs ≤ start + config.runningSeconds.val * 1000
  let stop : SourceIndex → Usage → WorkerProgress → Except FailureCode Report → Prop := fun index usage progress result =>
    ended ∧ clock usage ∧ WorkerStopped config index usage progress result
  let step : Prop := match folderBefore.state, event, folderAfter.state with
    | .queued index, .startWorker runningReviewsBeforeStart, .running runningIndex =>
      let capacity : Prop := WorkerCapacity config (runningReviewsBeforeStart + 1)
      let sameUpload : Prop := runningIndex = index
      capacity ∧ started ∧ sameUpload
    | .running index, .workerStopped usage progress, .completed report => stop index usage progress (.ok report)
    | .running index, .workerStopped usage progress, .failed error => stop index usage progress (.error error.code)
    | .queued _, .restartServer, .failed error | .running _, .restartServer, .failed error => ended ∧ error.code = .server_restarted
    | _, _, _ => False
  step ∧ DurableWrites writes ∧ TerminalWrites folderAfter writes ∧ TerminalStorage folderAfter

/-<proposition>retain the saved report including evidence quotes until manual folder deletion-/
def RetainReport (saved : Report) (folderDeletedByOperator : Bool) (durableReport : Option Report) : Prop :=
  durableReport = if folderDeletedByOperator then none else some saved

/-<proposition>startup fails every unfinished review and preserves terminal folders-/
def RestartRecovery (config : Runtime.Config) (nowMs : EpochMillis) (writes : List FileWrite)
    (folderBefore folderAfter : ReviewFolder) : Prop :=
  match folderBefore.state with
  | .queued _ | .running _ => StatusChange config .restartServer nowMs writes folderBefore folderAfter
  | .completed _ | .failed _ => folderAfter = folderBefore

end Storage
