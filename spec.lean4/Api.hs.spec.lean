/-
<?why> let each team member review an uploaded change
<?what> authenticated review submission status result and operator commands
<?how> enforce admission ownership and protocol requirements
-/
import «Storage.hs.spec»
import «Eval.hs.spec»

namespace Api

open Patch Input Report Runtime Storage Keys

abbrev HttpStatus := Nat

abbrev HttpPath := String

structure Config where
  input : Input.Config
  runtime : Runtime.Config
  eval : Eval.Config

inductive OperatorCommand where
  | createKey (owner : UserId)
  | revokeKey (id : KeyId)
  | eval

inductive CommandResult where
  | issued (key : KeyRecord) (secret : Secret) (events : List KeyEvent)
  | revoked (keyBeforeRevocation keyAfterRevocation : KeyRecord)
  | evaluated (manifestPath : Path) (cases : List Eval.BenchmarkCase) (runs : List Eval.CaseRun)
      (matcherCallsForCommit : Eval.CommitId → List Eval.MatcherCall) (result : Eval.EvalResult)

inductive HttpMethod where
  | POST | GET | other

inductive Endpoint where
  | postReviews
  | getStatus (id : ReviewId)
  | getResult (id : ReviewId)

inductive Response where
  | accepted (id : ReviewId)
  | status (value : Status)
  | report (value : Report)
  | failedReview (value : ErrorBody FailureCode)
  | httpError (body : ErrorBody ClientErrorCode)

structure HttpReply where
  response : Response
  status : HttpStatus

structure RequestResult where
  reply : HttpReply
  created : Option ReviewFolder
  modelCallsDuringValidation : CallCount
  modelCallsForSubmission : CallCount

structure HttpRequest where
  authorization : Option AuthorizationHeader
  method : HttpMethod
  path : HttpPath
  upload : Option Submission

structure RequestState where
  lookupKey : KeyId → Option KeyRecord
  lookupFolder : ReviewId → Option ReviewFolder
  waitingTotal : ReviewCount
  waitingForOwner : UserId → ReviewCount

/-<proposition>operator commands issue keys revoke the named key or evaluate the configured manifest-/
def OperatorResult (config : Config) (command : OperatorCommand) (result : CommandResult)
    (keysBeforeCommand : KeyId → Option KeyRecord) (sha256 : Secret → SHA256Digest) : Prop :=
  match command, result with
  | .createKey owner, .issued key secret events => OperatorKeyCreation keysBeforeCommand key owner secret sha256 events
  | .revokeKey id, .revoked keyBeforeRevocation keyAfterRevocation => OperatorKeyRevocation id keyBeforeRevocation keyAfterRevocation
  | .eval, .evaluated path cases runs calls score =>
    let benchmark : Prop := Eval.Benchmark config.eval path cases runs score
    let records : Prop := ∀ run ∈ runs, Eval.MatcherRecords config.eval config.runtime run (calls run.benchmarkCase.commit)
    let settings : Prop := ∀ run ∈ runs,
      run.reviewModel = config.runtime.model.val ∧ run.reviewProvider = config.runtime.provider.val ∧
      run.reviewPromptVersion = config.runtime.reviewerPromptVersion.val
    let scored : Prop := ∃ hits, Eval.BenchmarkTotals runs hits score
    benchmark ∧ records ∧ settings ∧ scored
  | _, _ => False

/-<proposition>the api exposes submission status and result routes-/
def Route (method : HttpMethod) (path : HttpPath) (endpoint : Endpoint) : Prop :=
  let collection : HttpPath := "/v1/reviews"
  let item : ReviewId → HttpPath := fun id => collection ++ "/" ++ id
  let idSegment : ReviewId → Prop := fun id => id ≠ "" ∧ '/' ∉ id.toList
  let submission : Prop := method = .POST ∧ path = collection
  let readAt : ReviewId → HttpPath → Prop := fun id expected => method = .GET ∧ idSegment id ∧ path = expected
  match endpoint with
  | .postReviews => submission
  | .getStatus id => readAt id (item id)
  | .getResult id => readAt id (item id ++ "/result")

/-<proposition>the error response carries the specified public code-/
def ClientError (response : Response) (code : ClientErrorCode) : Prop :=
  match response with
  | .httpError body => body.code = code
  | _ => False

/-<proposition>authenticated submissions are either queued or rejected without a review or model call-/
def Submit (config : Config) (owner : UserId) (upload : Submission)
    (waitingTotal waitingForOwner : ReviewCount) (result : RequestResult) : Prop :=
  let valid : Prop := Admissible config.input upload
  let room : Prop := QueueHasRoom config.runtime waitingTotal waitingForOwner
  let accepted : Prop := ∃ folder index, result.created = some folder ∧ folder.metadata.owner = owner ∧
    folder.metadata.startedAtMs = none ∧ folder.metadata.endedAtMs = none ∧ UploadIndex upload index ∧
    folder.state = .queued index ∧ result.reply.response = .accepted folder.metadata.id
  let rejected : Prop := result.created = none ∧ result.modelCallsForSubmission = 0
  let withinLimits : Prop := WithinLimits config.input upload
  let malformed : Prop := ¬ valid ∧ withinLimits → rejected ∧ ClientError result.reply.response .invalid_input
  let tooLarge : Prop := ¬ withinLimits → rejected ∧ ClientError result.reply.response .input_over_limit
  let capacity : Prop := valid ∧ ¬ room → rejected ∧ ClientError result.reply.response .queue_full
  let queued : Prop := valid ∧ room → accepted
  let beforeModel : Prop := result.modelCallsDuringValidation = 0
  malformed ∧ tooLarge ∧ capacity ∧ queued ∧ beforeModel

/-<proposition>owned status requests report only the lifecycle stage-/
def OwnedStatus (state : ReviewState) (response : Response) : Prop :=
  match state with
  | .queued _ => response = .status .queued
  | .running _ => response = .status .running
  | .completed _ => response = .status .completed
  | .failed _ => response = .status .failed

/-<proposition>owned result requests return the saved payload only after termination-/
def OwnedResult (state : ReviewState) (response : Response) : Prop :=
  match state with
  | .queued _ | .running _ => ClientError response .conflict
  | .completed report => response = .report report
  | .failed error => response = .failedReview error

/-<proposition>both read endpoints hide missing deleted and foreign reviews-/
def ReadReview (requester : UserId) (lookupFolder : ReviewId → Option ReviewFolder)
    (endpoint : Endpoint) (response : Response) : Prop :=
  let readOwned : ReviewId → (ReviewState → Response → Prop) → Prop := fun id serve =>
    match lookupFolder id with
    | none => ClientError response .not_found
    | some folder => if folder.metadata.owner = requester then serve folder.state response else ClientError response .not_found
  match endpoint with
  | .getStatus id => readOwned id OwnedStatus
  | .getResult id => readOwned id OwnedResult
  | .postReviews => False

/-<proposition>reads and rejected requests have no submission effects-/
def NoSubmission (result : RequestResult) : Prop :=
  let noCalls : Prop := result.modelCallsDuringValidation = 0 ∧ result.modelCallsForSubmission = 0
  result.created = none ∧ noCalls

/-<proposition>authenticated requests dispatch only to an exact method and path-/
def AuthorizedRoute (config : Config) (state : RequestState) (request : HttpRequest) (owner : UserId)
    (result : RequestResult) : Prop :=
  let route : Endpoint → Prop := Route request.method request.path
  let serve : Endpoint → Prop := fun endpoint => match endpoint with
    | .postReviews => match request.upload with
      | some upload => Submit config owner upload state.waitingTotal (state.waitingForOwner owner) result
      | none => NoSubmission result ∧ ClientError result.reply.response .invalid_input
    | .getStatus _ | .getResult _ => NoSubmission result ∧ ReadReview owner state.lookupFolder endpoint result.reply.response
  let known : Prop := ∃ endpoint, route endpoint ∧ serve endpoint
  let unknown : Prop := (¬ ∃ endpoint, route endpoint) ∧ NoSubmission result ∧ ClientError result.reply.response .not_found
  known ∨ unknown

/-<proposition>client errors use their protocol status-/
def ClientErrorStatus (code : ClientErrorCode) (status : HttpStatus) : Prop :=
  match code with
  | .unauthorized => status = 401
  | .not_found => status = 404
  | .conflict => status = 409
  | .queue_full => status = 429
  | .invalid_input => status = 400
  | .input_over_limit => status = 413

/-<proposition>each reply carries the protocol status for its response-/
def ResponseStatus (reply : HttpReply) : Prop :=
  match reply.response with
  | .accepted _ => reply.status = 202
  | .httpError body => ClientErrorStatus body.code reply.status
  | .failedReview _ | .status _ | .report _ => reply.status = 200

/-<proposition>each request authenticates before routing and all replies use fixed public error messages-/
def RequestContract (config : Config) (sha256 : Secret → SHA256Digest)
    (handle : RequestState → HttpRequest → RequestResult) : Prop :=
  let handles : RequestState → HttpRequest → Prop := fun state request =>
    let result : RequestResult := handle state request
    let dispatch : Option UserId → Prop := fun identity => match identity with
      | none => NoSubmission result ∧ ClientError result.reply.response .unauthorized
      | some owner => AuthorizedRoute config state request owner result
    let identified : Option UserId → Prop := RequestIdentity request.authorization state.lookupKey sha256
    ∃ identity, identified identity ∧ dispatch identity
  let matchesCode : (ClientErrorCode → PublicMessage) → (FailureCode → PublicMessage) → Response → Prop :=
    fun clientText failureText response => match response with
      | .httpError body => body.message = clientText body.code
      | .failedReview body => body.message = failureText body.code
      | _ => True
  let fixedMessages : Prop := ∃ clientText failureText, ∀ state request,
    matchesCode clientText failureText (handle state request).reply.response
  let routing : Prop := ∀ state request, handles state request
  let statuses : Prop := ∀ state request, ResponseStatus (handle state request).reply
  routing ∧ statuses ∧ fixedMessages

end Api
