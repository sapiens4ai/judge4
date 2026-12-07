/-
<?why> some properties must hold whatever a test did
<?what> checks over the evidence that every single run leaves and one check across all runs
<?how> read the collected logs replies statuses folders and provider calls of each run
-/
import Harness
import «Api.hs.spec»

/-<invariant>no issued secret and no provider key appears in server logs replies or command output-/
def secretNeverLeaks : Invariant where
  name := "secretNeverLeaks"
  covers := [``Keys.SecretHandling]
  violation := fun evidence =>
    let places := [("server logs", evidence.serverLogs), ("replies", evidence.replies),
      ("command output", evidence.commandOutputs)]
    let secrets := ("the provider key", evidence.providerKey) :: evidence.issuedSecrets.map ("an issued secret", ·)
    places.findSome? fun (place, texts) => secrets.findSome? fun (secret, value) =>
      if texts.any (·.contains value) then some s!"{secret} appears in {place}" else none

/-<invariant>a completed review folder holds exactly metadata status and report and a failed one metadata status and error-/
def terminalFolderHoldsOnlyResult : Invariant where
  name := "terminalFolderHoldsOnlyResult"
  covers := [``Storage.TerminalStorage]
  violation := fun evidence => evidence.folders.findSome? fun (id, files) =>
    let expected := match evidence.finalStatus id with
      | some "completed" => some ["metadata.json", "report.json", "status.json"]
      | some "failed" => some ["error.json", "metadata.json", "status.json"]
      | _ => none
    if expected.any (· != files) then some s!"review {id} ended {(evidence.finalStatus id).getD ""} holding {files}" else none

/-<invariant>no review makes more model calls than modelCalls and eval matcher calls are not review calls-/
def modelCallsWithinLimit : Invariant where
  name := "modelCallsWithinLimit"
  covers := [``Runtime.CallHistory, ``Runtime.CallBudgetAllows, ``Eval.MatcherRecords]
  violation := fun evidence =>
    let reviewCalls := evidence.providerCalls.filter (·.model != matcherModel)
    let callsOf := fun (marker : String) =>
      (reviewCalls.filter fun call => (evidence.owners call).map (·.marker) == [marker]).length
    let overLimit := (evidence.uploads.filter (·.accepted)).find? (callsOf ·.marker > evidence.modelCalls)
    evidence.ambiguousCall <|> overLimit.map fun upload =>
      s!"the review of {upload.marker} made more than {evidence.modelCalls} model calls"

/-<invariant>no provider call starts after a review reaches completed or failed-/
def noCallAfterEnd : Invariant where
  name := "noCallAfterEnd"
  covers := [``Runtime.CallHistory, ``Worker.WorkerStopped]
  violation := fun evidence => evidence.ambiguousCall <|> evidence.providerCalls.zipIdx.findSome? fun (call, index) =>
    let endedAtMs := match evidence.owners call with
      | [upload] => upload.review.bind (evidence.endedAt.lookup ·)
      | _ => none
    if call.model != matcherModel && endedAtMs.any (· < call.atMs) then
      some s!"provider call {index + 1} arrived after its review ended in metadata.json" else none

/-<invariant>a review status never moves backwards and a terminal status never changes-/
def statusOnlyMovesForward : Invariant where
  name := "statusOnlyMovesForward"
  covers := [``Storage.StatusChange]
  violation := fun evidence =>
    let rank := fun (status : String) => match status with | "queued" => 0 | "running" => 1 | _ => 2
    evidence.statuses.zipIdx.findSome? fun ((id, status), index) =>
      ((evidence.statuses.take index).filter (·.1 == id)).findSome? fun (_, before) =>
        if rank status < rank before || (rank before == 2 && before != status) then
          some s!"review {id} went from {before} to {status}" else none

/-<invariant>a refused request creates no review folder and makes no model call-/
def refusedRequestLeavesNothing : Invariant where
  name := "refusedRequestLeavesNothing"
  covers := [``Api.Submit, ``Api.NoSubmission]
  violation := fun evidence =>
    let accepted := evidence.uploads.filterMap (·.review)
    let strayFolder := evidence.folders.find? fun (id, _) => !accepted.contains id
    let strayCall := evidence.providerCalls.find? fun call =>
      call.model != matcherModel && (evidence.owners call).map (·.accepted) != [true]
    evidence.ambiguousCall <|> match strayFolder, strayCall with
    | some (id, _), _ => some s!"review folder {id} belongs to no accepted request"
    | none, some call => some s!"a provider call to {call.model} belongs to no accepted request"
    | none, none => none

/-<invariant>text from an uploaded file or patch never appears in a provider message with the role system-/
def uploadNeverInSystemMessage : Invariant where
  name := "uploadNeverInSystemMessage"
  covers := [``Runtime.RepositoryContentAsData]
  violation := fun evidence =>
    let uploaded := evidence.uploads.flatMap (·.lines)
    evidence.providerCalls.findSome? fun call => call.messages.findSome? fun (role, text) =>
      if role != "system" then none else (uploaded.find? (text.contains ·)).map fun line =>
        s!"uploaded text {line} appears in a system message"

/-<invariant>every provider call uses the configured model or matcher model and the provider pin-/
def providerPinned : Invariant where
  name := "providerPinned"
  covers := [``Runtime.ProviderRequest, ``Eval.MatcherRecords]
  violation := fun evidence =>
    let pin := Lean.Json.mkObj [("only", Lean.Json.arr #[providerName]), ("allow_fallbacks", false),
      ("data_collection", "deny"), ("zdr", true)]
    evidence.providerCalls.zipIdx.findSome? fun (call, index) =>
      if ![reviewerModel, matcherModel].contains call.model then some s!"provider call {index + 1} uses model {call.model}"
      else if call.provider != pin then some s!"provider call {index + 1} has provider {call.provider.compress}" else none

/-<invariant>every issued key is judge_sk_ then an id and a secret of exactly 40 characters from a to z and 0 to 9-/
def issuedKeyWellFormed : Invariant where
  name := "issuedKeyWellFormed"
  covers := [``Keys.BearerHeader, ``Keys.TokenPart, ``Keys.OperatorKeyCreation]
  violation := fun evidence =>
    let tokenPart := fun (part : String) => part != "" && part.toList.all fun char => char.isLower || char.isDigit
    let wellFormed := fun (key : String) => match key.splitOn "_" with
      | ["judge", "sk", keyId, secret] => tokenPart keyId && tokenPart secret && secret.length == 40
      | _ => false
    (evidence.issuedKeys.find? (!wellFormed ·)).map fun _ =>
      "an issued key is not judge_sk_<id>_<secret> with a 40 character secret from a to z and 0 to 9"

/-<invariant>all invariants applied after every run-/
def invariants : List Invariant := [secretNeverLeaks, terminalFolderHoldsOnlyResult, modelCallsWithinLimit,
  noCallAfterEnd, statusOnlyMovesForward, refusedRequestLeavesNothing, uploadNeverInSystemMessage, providerPinned,
  issuedKeyWellFormed]

/-<invariant>across all runs the same error code always carries the same message-/
def sameCodeSameMessage : CrossRunCheck where
  name := "sameCodeSameMessage"
  covers := [``Api.RequestContract]
  violation := fun runs =>
    let bodies := runs.flatMap (·.errorBodies)
    bodies.findSome? fun (code, message) => (bodies.find? fun (other, text) => other == code && text != message).map
      fun (_, text) => s!"code {code} carries both {message} and {text}"
