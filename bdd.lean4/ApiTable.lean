/-
<?why> prove every request is authenticated routed and kept to its owner
<?what> one table over key owner endpoint and review state
<?how> generate rows covering every pair of meaningful axis values and compare each reply with a decision table
-/
import Flows

/-<table>the key a request carries-/
inductive Key where | missing | malformed | revoked | active deriving BEq, Inhabited

/-<table>whose review a read asks for-/
inductive Owner where | own | other deriving BEq, Inhabited

/-<table>what the request asks the api to do-/
inductive Endpoint where | submit | status | result | unknown | wrongMethod deriving BEq, Inhabited

/-<table>the state of the review a read asks for-/
inductive ReviewState where | absent | queued | running | completed | failed deriving BEq, Inhabited

/-<table>the name of a key value-/
def Key.name : Key → String | .missing => "missing" | .malformed => "malformed" | .revoked => "revoked" | .active => "active"

/-<table>the name of an owner value-/
def Owner.name : Owner → String | .own => "own" | .other => "other"

/-<table>the name of an endpoint value-/
def Endpoint.name : Endpoint → String | .submit => "submit" | .status => "status" | .result => "result" | .unknown => "unknown" | .wrongMethod => "wrong-method"

/-<table>the name of a review state value-/
def ReviewState.name : ReviewState → String | .absent => "absent" | .queued => "queued" | .running => "running" | .completed => "completed" | .failed => "failed"

/-<table>one combination of the axes with none where an axis does not apply-/
structure Row where mk :: (key : Key) (owner : Option Owner) (endpoint : Endpoint) (review : Option ReviewState)
  deriving BEq, Inhabited

/-<table>the reply the spec gives for a row-/
inductive Outcome where | accepted | reply (status : Nat) (body : Lean.Json) | error (status : Nat) (code : String)

/-<table>a decision table with the spec rules it takes its cases from-/
structure DecisionTable where mk :: (covers : List Lean.Name) (decide : Row → Outcome)

/-<table>an axis applies only where it changes the request so review needs a read and owner needs a key with a user and an existing review-/
def applies (key : Key) (owner : Owner) (endpoint : Endpoint) (review : ReviewState) : Row :=
  let reads := endpoint == .status || endpoint == .result
  let keyWithUser := key == .revoked || key == .active
  { key, endpoint, review := if reads then some review else none
    owner := if keyWithUser && reads && review != .absent then some owner else none }

/-<table>every meaningful combination of the axis values-/
def meaningfulRows : List Row :=
  ([Key.missing, .malformed, .revoked, .active].flatMap fun key => [Owner.own, .other].flatMap fun owner =>
    [Endpoint.submit, .status, .result, .unknown, .wrongMethod].flatMap fun endpoint =>
      [ReviewState.absent, .queued, .running, .completed, .failed].map (applies key owner endpoint ·)).eraseDups

/-<table>the values of a row that apply each tagged with its axis-/
def Row.values (row : Row) : List (String × String) :=
  [("key", row.key.name)] ++ (row.owner.map fun owner => ("owner", owner.name)).toList ++
    [("endpoint", row.endpoint.name)] ++ (row.review.map fun review => ("review", review.name)).toList

/-<table>the row name made of its axis values-/
def Row.name (row : Row) : String :=
  "-".intercalate (row.values.map (·.2))

/-<table>the pairs of axis values a row exercises-/
def Row.pairs (row : Row) : List ((String × String) × (String × String)) :=
  row.values.zipIdx.flatMap fun (first, index) => (row.values.drop (index + 1)).map (first, ·)

/-<table>rows chosen greedily until every pair of meaningful axis values appears at least once-/
def generatedRows : List Row := Id.run do
  let mut uncovered := (meaningfulRows.flatMap Row.pairs).eraseDups
  let mut chosen := []
  for _ in meaningfulRows do
    let gain := fun (row : Row) => (row.pairs.filter uncovered.contains).length
    let best := meaningfulRows.foldl (fun best row => if gain row > gain best then row else best) meaningfulRows.head!
    if gain best == 0 then break
    chosen := chosen ++ [best]
    uncovered := uncovered.filter (!best.pairs.contains ·)
  return chosen

/-<table>risky combinations of three or more axes written by hand-/
def handWrittenRows : List Row := [
  { key := .active, owner := some .other, endpoint := .result, review := some .completed },
  { key := .revoked, owner := some .own, endpoint := .result, review := some .completed },
  { key := .active, owner := some .other, endpoint := .status, review := some .queued },
  { key := .active, owner := some .own, endpoint := .result, review := some .running },
  { key := .active, owner := some .own, endpoint := .result, review := some .failed }]

/-<table>the replies the api and keys rules give for each kind of row-/
def expected : DecisionTable where
  covers := [``Keys.Authenticated, ``Keys.RequestIdentity, ``Api.RequestContract, ``Api.Route, ``Api.AuthorizedRoute,
    ``Api.Submit, ``Api.ReadReview, ``Api.OwnedStatus, ``Api.OwnedResult, ``Api.ClientErrorStatus, ``Api.ResponseStatus,
    ``Api.ClientError, ``Keys.OperatorKeyRevocation]
  decide := fun row => match row.key, row.owner, row.endpoint, row.review with
    | .missing, _, _, _ | .malformed, _, _, _ | .revoked, _, _, _ => .error 401 "unauthorized"
    | .active, _, .submit, _ => .accepted
    | .active, _, .unknown, _ | .active, _, .wrongMethod, _ => .error 404 "not_found"
    | .active, some .other, _, _ | .active, _, _, none | .active, _, _, some .absent => .error 404 "not_found"
    | .active, _, .status, some review => .reply 200 (json% {"status": $(review.name)})
    | .active, _, .result, some .queued | .active, _, .result, some .running => .error 409 "conflict"
    | .active, _, .result, some .completed => .reply 200 approveReport
    | .active, _, .result, some .failed => .error 200 "call_limit"

/-<table>provider replies that bring the owner's review to the row's state-/
def providerFor : Option ReviewState → List ProviderReply
  | some .queued => [{ answerWithFindings (json% []) with marker := "bdd-table-blocker", delayMs := 30000 }]
  | some .running => [{ answerWithFindings (json% []) with marker := "bdd-table-target", delayMs := 30000 }]
  | some .completed => [{ answerWithFindings (json% []) with marker := "bdd-table-target" }]
  | some .failed => [{ readLinesCall "Greeting.hs" 1 3 with marker := "bdd-table-target" }]
  | some .absent | none => []

/-<table>one fresh run with its own data folder config and keys that prepares the review sends the request and checks the reply-/
def Row.flow (row : Row) : Flow where
  kind := "table row"
  name := row.name
  covers := expected.covers
  «given» := {
    config := { modelCalls := 1, runningSeconds := 20, concurrentReviews := 1 }
    provider := providerFor row.review ++ [{ answerWithFindings (json% []) with marker := "bdd-table-submit" }]
    users := ["owner", "other"] }
  scenario := fun run => do
    let id ← match row.review with
      | none | some .absent => pure "bdd-absent-review"
      | some review => do
        if review == .queued then
          run.waitForStatus "owner" (← (← submitGreeting run "owner" "bdd-table-blocker").reviewId) "running" 10000
        let target ← (← submitGreeting run "owner" "bdd-table-target").reviewId
        run.waitForStatus "owner" target review.name 10000
        pure target
    let requester := match row.key, row.owner with
      | .missing, _ => "missing" | .malformed, _ => "malformed" | _, some .other => "other" | _, _ => "owner"
    if row.key == .malformed then run.keys.modify (· ++ [("malformed", "judge_sk_Not-A-Key")])
    if row.key == .revoked then run.revoke requester
    let reply ← match row.endpoint with
      | .submit => submitGreeting run requester "bdd-table-submit"
      | .status => run.get requester s!"/v1/reviews/{id}"
      | .result => run.get requester s!"/v1/reviews/{id}/result"
      | .unknown => run.request (← run.keyOf requester) "GET" "/v1/no-such-route" #[]
      | .wrongMethod => run.request (← run.keyOf requester) "DELETE" "/v1/reviews/bdd-absent-review" #[]
    match expected.decide row with
    | .accepted => expectReply row.name reply 202 (json% {"id": $((reply.field "id").getD "")})
    | .reply status body => expectReply row.name reply status body
    | .error status code => expectError row.name reply status code

/-<table>hand written rows that generation did not already choose-/
def extraRows : List Row := handWrittenRows.filter (!generatedRows.contains ·)

/-<table>every row of the table in run order-/
def tableRows : List Flow := (generatedRows ++ extraRows).map Row.flow
