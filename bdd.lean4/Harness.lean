/-
<?why> run each acceptance test against a real judge binary
<?what> the mock provider the judge server http requests commands and the evidence of one run
<?how> start both processes in a fresh folder and keep every log reply and command output
-/
import Lean.Data.Json

open Lean System IO.Process

structure Config where
  modelCalls : Nat := 3
  runningSeconds : Nat := 5
  concurrentReviews : Nat := 2
  waitingReviews : Nat := 4
  waitingReviewsPerUser : Nat := 2
  reviewCostMicrodollars : Nat := 1000000
  startTokens : Nat := 20000
  toolOutputBytes : Nat := 4096
  requestBytes : Nat := 65536
  compressedBytes : Nat := 32768
  unpackedBytes : Nat := 131072
  archiveFiles : Nat := 20
  perFileBytes : Nat := 16384
  patchBytes : Nat := 16384
  changedLines : Nat := 50
  changedFiles : Nat := 5
  minimumHits : Nat := 1
  maximumFalseAlarms : Nat := 1
  timedChangeLines : Nat := 300
  targetMedianSeconds : Nat := 120
  deriving ToJson

structure ProviderReply where
  marker : String := ""
  delayMs : Nat := 0
  status : Nat := 200
  body : Json

structure Given where
  config : Config := {}
  provider : List ProviderReply := []
  users : List String := []
  serve : Bool := true

structure Reply where
  status : Nat
  body : String

structure ProviderCall where
  model : String
  provider : Json
  atMs : Nat
  messages : List (String × String)

structure Upload where
  marker : String
  review : Option String
  user : String
  accepted : Bool
  lines : List String

structure Evidence where
  providerKey : String
  modelCalls : Nat
  issuedKeys : List String := []
  issuedSecrets : List String := []
  serverLogs : List String := []
  replies : List String := []
  commandOutputs : List String := []
  errorBodies : List (String × String) := []
  statuses : List (String × String) := []
  uploads : List Upload := []
  folders : List (String × List String) := []
  endedAt : List (String × Nat) := []
  providerCalls : List ProviderCall := []

structure Server where
  process : Child { stdin := .null, stdout := .piped, stderr := .piped }
  logs : List (Task (Except IO.Error String))

structure Run where
  dir : FilePath
  judge : FilePath
  judgePort : Nat
  providerKey : String
  evidence : IO.Ref Evidence
  keys : IO.Ref (List (String × String))
  server : IO.Ref (Option Server)

structure Flow where
  kind : String := "flow"
  name : String
  covers : List Name
  «given» : Given
  scenario : Run → IO Unit

structure Invariant where
  name : String
  covers : List Name
  violation : Evidence → Option String

structure CrossRunCheck where
  name : String
  covers : List Name
  violation : List Evidence → Option String

def reviewerModel : String := "bdd/reviewer"

def providerName : String := "bdd-provider"

def matcherModel : String := "bdd/matcher"

def fail (message : String) : IO α :=
  throw (IO.userError message)

def waitUntil (timeoutMs : Nat) (check : IO Bool) : IO Bool := do
  let deadline := (← IO.monoMsNow) + timeoutMs
  repeat
    if ← check then return true
    if (← IO.monoMsNow) ≥ deadline then return false
  return false

def stop (child : Child cfg) : IO Bool := do
  child.kill
  waitUntil 10000 do pure (← child.tryWait).isSome

def runWithin (limitMs : Nat) (cmd : String) (args : Array String) (env : Array (String × Option String) := #[])
    (cwd : Option FilePath := none) : IO Output := do
  let child ← IO.Process.spawn { cmd, args, env, cwd, stdin := .null, stdout := .piped, stderr := .piped }
  let stdout ← IO.asTask child.stdout.readToEnd .dedicated
  let stderr ← IO.asTask child.stderr.readToEnd .dedicated
  let exitCode ← IO.mkRef none
  let finished ← waitUntil limitMs do
    exitCode.set (← child.tryWait)
    pure (← exitCode.get).isSome
  unless finished do
    let _ ← stop child
    fail s!"{cmd} {" ".intercalate (args.toList.take 4)} did not finish within {limitMs} ms"
  let text := fun (task : Task (Except IO.Error String)) => do pure ((← IO.wait task).toOption.getD "")
  pure { exitCode := (← exitCode.get).getD 0, stdout := ← text stdout, stderr := ← text stderr }

def completion (message : Json) (finishReason : String) : ProviderReply where
  body := json% {"id": "gen-bdd", "object": "chat.completion", "model": "bdd/reviewer",
    "choices": [{"index": 0, "finish_reason": $(finishReason), "message": $(message)}],
    "usage": {"prompt_tokens": 100, "completion_tokens": 20, "total_tokens": 120, "cost": 0.001}}

def answerWithFindings (findings : Json) : ProviderReply :=
  completion (json% {"role": "assistant", "content": $((json% {"findings": $(findings)}).compress)}) "stop"

def readLinesCall (path : String) (startLine endLine : Nat) : ProviderReply :=
  let arguments := json% {"path": $(path), "start": $(startLine), "end": $(endLine)}
  completion (json% {"role": "assistant", "content": null, "tool_calls": [{"id": "call-bdd", "type": "function",
    "function": {"name": "read_lines", "arguments": $(arguments.compress)}}]}) "tool_calls"

def matcherDecision (decision : String) : ProviderReply :=
  completion (json% {"role": "assistant", "content": $((json% {"decision": $(decision)}).compress)}) "stop"

def providerError : ProviderReply where
  status := 500
  body := json% {"error": {"code": 500, "message": "provider unavailable"}}

def Config.yaml (config : Config) (judgePort mockPort : Nat) (dataDir casesPath : FilePath) : String :=
  let fixed := json% {"host": "127.0.0.1", "port": $(judgePort), "dataDir": $(dataDir.toString),
    "providerUrl": $(s!"http://127.0.0.1:{mockPort}"), "model": $(reviewerModel), "provider": $(providerName),
    "reviewerPromptVersion": "bdd-reviewer-1", "casesPath": $(casesPath.toString),
    "matcherModel": $(matcherModel), "matcherPromptVersion": "bdd-matcher-1"}
  match (toJson config).mergeObj fixed with
  | .obj fields => "".intercalate (fields.toList.map fun (key, value) => s!"{key}: {value.compress}\n")
  | _ => ""

def Run.record (run : Run) (update : Evidence → Evidence) : IO Unit :=
  run.evidence.modify update

def Run.judgeOutput (run : Run) (args : Array String) (limitMs : Nat) : IO Output :=
  runWithin limitMs run.judge.toString (#["--config", (run.dir / "config.yaml").toString] ++ args)
    #[("JUDGE_PROVIDER_KEY", run.providerKey)]

def Run.createKey (run : Run) (user : String) : IO Unit := do
  let output ← run.judgeOutput #["keys", "create", user] 10000
  let token := ((Json.parse output.stdout).toOption.bind (·.getObjValAs? String "key" |>.toOption)).getD ""
  let issued := (Json.parse output.stdout).toOption == some (json% {"key": $(token)})
  let shown := if issued then [output.stderr] else [output.stdout, output.stderr]
  run.record fun evidence => { evidence with commandOutputs := evidence.commandOutputs ++ shown }
  unless output.exitCode == 0 && issued do
    fail s!"keys create {user} exited {output.exitCode} without printing exactly one key"
  let secret := (token.splitOn "_").getLastD ""
  run.record fun evidence => { evidence with
    issuedKeys := evidence.issuedKeys ++ [token], issuedSecrets := evidence.issuedSecrets ++ [secret].filter (· != "") }
  run.keys.modify (· ++ [(user, token)])

def Run.command (run : Run) (args : Array String) (limitMs : Nat) : IO Reply := do
  let output ← run.judgeOutput args limitMs
  run.record fun evidence => { evidence with commandOutputs := evidence.commandOutputs ++ [output.stdout, output.stderr] }
  pure { status := output.exitCode.toNat, body := output.stdout }

def Reply.field (reply : Reply) (name : String) : Option String :=
  (Json.parse reply.body).toOption.bind (·.getObjValAs? String name |>.toOption)

def Run.request (run : Run) (token : Option String) (method path : String) (form : Array String) : IO Reply := do
  let headers := run.dir / "reply.headers"
  let body := run.dir / "reply.body"
  let auth := token.elim #[] fun token => #["-H", s!"Authorization: Bearer {token}"]
  let output ← runWithin 6000 "curl" (#["-sS", "-m", "5", "-X", method, "-D", headers.toString, "-o", body.toString,
    "-w", "%{http_code}", s!"http://127.0.0.1:{run.judgePort}{path}"] ++ auth ++ form)
  if output.exitCode != 0 then return { status := 0, body := output.stderr }
  let reply : Reply := { status := output.stdout.toNat!, body := ← IO.FS.readFile body }
  let headerText ← IO.FS.readFile headers
  let errorBody := (Json.parse reply.body).toOption.bind fun body =>
    match body.getObjValAs? String "code", body.getObjValAs? String "message" with
    | .ok code, .ok message => if body == json% {"code": $(code), "message": $(message)} then some (code, message) else none
    | _, _ => none
  run.record fun evidence => { evidence with
    replies := evidence.replies ++ [headerText ++ reply.body], errorBodies := evidence.errorBodies ++ errorBody.toList }
  pure reply

def Run.keyOf (run : Run) (user : String) : IO (Option String) := do
  pure ((← run.keys.get).lookup user)

def Run.get (run : Run) (user path : String) : IO Reply := do
  run.request (← run.keyOf user) "GET" path #[]

def Run.revoke (run : Run) (user : String) : IO Unit := do
  let keyId := (((← run.keyOf user).getD "").splitOn "_").getD 2 ""
  let revoked ← run.command #["keys", "revoke", keyId] 10000
  unless revoked.status == 0 do fail s!"keys revoke for {user} exited {revoked.status}"

def Run.writeFile (run : Run) (name text : String) : IO String := do
  IO.FS.writeFile (run.dir / name) text
  pure (run.dir / name).toString

def Run.submit (run : Run) (user marker : String) (source : List (String × String)) (patch : String)
    (tarArgs : Array String := #[]) : IO Reply := do
  let sourceDir := run.dir / "source"
  if ← sourceDir.pathExists then IO.FS.removeDirAll sourceDir
  for (path, text) in source do
    IO.FS.createDirAll ((sourceDir / path).parent.getD sourceDir)
    IO.FS.writeFile (sourceDir / path) text
  IO.FS.writeFile (run.dir / "change.patch") patch
  let tar ← runWithin 10000 "tar" (#["--no-xattrs", "-czf", (run.dir / "source.tar.gz").toString, "-C",
    sourceDir.toString] ++ tarArgs ++ (source.map (·.1)).toArray) #[("COPYFILE_DISABLE", "1")]
  if tar.exitCode != 0 then fail s!"tar failed: {tar.stderr}"
  let reply ← run.request (← run.keyOf user) "POST" "/v1/reviews" #[
    "-F", s!"source=@{run.dir / "source.tar.gz"};filename=source.tar.gz;type=application/gzip",
    "-F", s!"patch=@{run.dir / "change.patch"};filename=change.patch;type=text/plain"]
  let review := if reply.status == 202 then reply.field "id" else none
  let lines := (patch :: source.map (·.2)).flatMap (·.splitOn "\n") |>.map (·.trimAscii.toString) |>.filter (·.length ≥ 10)
  run.record fun evidence => { evidence with uploads := evidence.uploads ++ [{
    marker, review, user, accepted := review.isSome, lines }] }
  pure reply

def Reply.reviewId (reply : Reply) : IO String := do
  match reply.field "id" with
  | some id => pure id
  | none => fail s!"no review id in reply {reply.status} {reply.body}"

def ProviderCall.ofJson (call : Json) : ProviderCall :=
  let body := call.getObjValD "body"
  let text := fun (content : Json) => match content with
    | .str text => text
    | .arr parts => "".intercalate (parts.toList.map fun part => (part.getObjValAs? String "text").toOption.getD "")
    | _ => ""
  let messages := ((body.getObjValAs? (Array Json) "messages").toOption.getD #[]).toList.map fun message =>
    ((message.getObjValAs? String "role").toOption.getD "", text (message.getObjValD "content"))
  { model := (body.getObjValAs? String "model").toOption.getD "", provider := body.getObjValD "provider",
    atMs := (call.getObjValAs? Nat "atMs").toOption.getD 0, messages }

def ProviderCall.mentions (call : ProviderCall) (text : String) : Bool :=
  call.messages.any (·.2.contains text)

def Run.providerCalls (run : Run) : IO (List ProviderCall) := do
  let .ok (.arr calls) := Json.parse (← IO.FS.readFile (run.dir / "calls.json"))
    | fail "the mock provider calls file is not a json array"
  pure (calls.toList.map ProviderCall.ofJson)

def Run.providerCallsWith (run : Run) (texts : List String) : IO Nat := do
  pure ((← run.providerCalls).filter fun call => texts.all call.mentions).length

def Run.providerCallsByModel (run : Run) (model : String) : IO Nat := do
  pure ((← run.providerCalls).filter (·.model == model)).length

def Run.toolResults (run : Run) (marker : String) : IO (List Json) := do
  let last := ((← run.providerCalls).filter (·.mentions marker)).getLast?
  pure ((last.map (·.messages)).getD [] |>.filter (·.1 == "tool") |>.map fun (_, text) => (Json.parse text).toOption.getD text)

def Run.status (run : Run) (user id : String) : IO Reply := do
  let reply ← run.get user s!"/v1/reviews/{id}"
  let status := (reply.field "status").getD ""
  unless reply.status == 200 && (Json.parse reply.body).toOption == some (json% {"status": $(status)}) do
    fail s!"status of {id}: expected 200 with exactly a status, got {reply.status} {reply.body}"
  run.record fun evidence => { evidence with statuses := evidence.statuses ++ [(id, status)] }
  pure reply

def Run.waitForStatus (run : Run) (user id status : String) (timeoutMs : Nat) : IO Unit := do
  let last ← IO.mkRef ""
  let _ ← waitUntil timeoutMs do
    last.set (((← run.status user id).field "status").getD "")
    pure ([status, "completed", "failed"].contains (← last.get))
  unless (← last.get) == status do fail s!"review {id} is not {status} within {timeoutMs} ms but {← last.get}"

def Run.reviewIds (run : Run) : IO (List String) := do
  let reviews := run.dir / "data" / "reviews"
  unless ← reviews.pathExists do return []
  pure ((← reviews.readDir).map (·.fileName)).toList.mergeSort

def Run.reviewFiles (run : Run) (id : String) : IO (List String) := do
  let entries ← (run.dir / "data" / "reviews" / id).readDir
  pure (entries.map (·.fileName)).toList.mergeSort

def Run.reviewJson (run : Run) (id file : String) : IO (Option Json) := do
  let path := run.dir / "data" / "reviews" / id / file
  if !(← path.pathExists) then return none
  pure (Json.parse (← IO.FS.readFile path)).toOption

def Run.reviewTimes (run : Run) (id : String) : IO (Nat × Nat) := do
  let metadata ← run.reviewJson id "metadata.json"
  let time := fun field => metadata.bind (·.getObjValAs? Nat field |>.toOption)
  let (some started, some ended) := (time "startedAtMs", time "endedAtMs") | fail s!"no times in metadata.json of {id}"
  pure (started, ended)

def Run.unpackEvalFixture (run : Run) (markers : List String) : IO Unit := do
  let fixture := (← IO.currentDir) / "bdd.lean4" / "eval"
  IO.FS.writeFile (run.dir / "cases.yaml") (← IO.FS.readFile (fixture / "cases.yaml"))
  let tar ← runWithin 10000 "tar" #["-xzf", (fixture / "repository.tar.gz").toString, "-C", run.dir.toString]
  if tar.exitCode != 0 then fail s!"tar could not unpack the eval fixture: {tar.stderr}"
  run.record fun evidence => { evidence with uploads := evidence.uploads ++ markers.map fun marker =>
    { marker, review := none, user := "", accepted := true, lines := [marker] } }

def Evidence.owners (evidence : Evidence) (call : ProviderCall) : List Upload :=
  evidence.uploads.filter (call.mentions ·.marker)

def Evidence.ambiguousCall (evidence : Evidence) : Option String :=
  evidence.providerCalls.zipIdx.findSome? fun (call, index) =>
    if (evidence.owners call).length > 1 then some s!"provider call {index + 1} carries more than one upload marker" else none

def Evidence.finalStatus (evidence : Evidence) (id : String) : Option String :=
  (evidence.statuses.filter (·.1 == id)).getLast?.map (·.2)

def expectReply (what : String) (reply : Reply) (status : Nat) (body : Json) : IO Unit := do
  unless reply.status == status && (Json.parse reply.body).toOption == some body do
    fail s!"{what}: expected {status} {body.compress}, got {reply.status} {reply.body}"

def expectError (what : String) (reply : Reply) (status : Nat) (code : String) : IO Unit := do
  let body := (Json.parse reply.body).toOption
  let message := body.bind (·.getObjValAs? String "message" |>.toOption)
  unless reply.status == status && body == some (json% {"code": $(code), "message": $(message.getD "")}) do
    fail s!"{what}: expected {status} with code {code} and a message, got {reply.status} {reply.body}"

def expectToolError (what : String) (results : List Json) : IO Unit := do
  let code := results.head?.bind fun result => ((result.getObjValD "error").getObjValAs? String "code").toOption
  unless results.length == 1 && results.head? == code.map (fun code => json% {"error": {"code": $(code)}}) do
    fail s!"{what}: expected one tool result that is exactly an error with a code, got {results.map (·.compress)}"

def expectEqual [BEq α] [ToString α] (what : String) (actual expected : α) : IO Unit := do
  unless actual == expected do fail s!"{what}: expected {expected}, got {actual}"

def expectWithin (what : String) (actual low high : Nat) : IO Unit := do
  unless low ≤ actual && actual ≤ high do fail s!"{what}: expected between {low} and {high}, got {actual}"

def expectEvalResult (reply : Reply) (totals : Json) (runs : List Json) : IO Unit := do
  let timed := ["runningSeconds", "costMicrodollars"]
  let anyNumber := fun (run : Json) => timed.foldl (init := run) fun run field =>
    if run.getObjVal? field matches .ok (.num _) then run.setObjVal! field "a number" else run
  let sorted := fun (runs : List Json) => Json.arr (runs.mergeSort (·.compress ≤ ·.compress)).toArray
  let .ok (.obj output) := Json.parse reply.body | fail s!"eval: expected a json object, got {reply.body}"
  let actualRuns := ((Json.obj output).getObjValAs? (Array Json) "runs").toOption.getD #[]
  let actual := (Json.obj output).setObjVal! "runs" (sorted (actualRuns.toList.map anyNumber))
  let expected := totals.setObjVal! "runs" (sorted (runs.map fun run => timed.foldl (init := run) (·.setObjVal! · "a number")))
  unless reply.status == 0 && actual == expected do
    fail s!"eval: expected exit 0 and {expected.compress}, got {reply.status} {actual.compress}"

def buildMock (cache : IO.Ref (Option FilePath)) : IO FilePath := do
  if let some mock := ← cache.get then return mock
  let project := (← IO.currentDir) / "bdd.lean4" / "mock-provider"
  let builddir := ((← IO.currentDir) / ".lake" / "build" / "bdd-mock").toString
  let build ← runWithin 600000 "cabal" #["build", "-v0", "--builddir", builddir] (cwd := project)
  if build.exitCode != 0 then fail s!"cabal build of the mock provider failed: {build.stderr}"
  let bin ← runWithin 60000 "cabal" #["list-bin", "-v0", "--builddir", builddir, "judge-bdd-mock"] (cwd := project)
  let mock : FilePath := bin.stdout.trimAsciiEnd.toString
  cache.set (some mock)
  pure mock

def Run.startServer (run : Run) : IO Unit := do
  let process ← IO.Process.spawn {
    cmd := run.judge.toString, stdin := .null, stdout := .piped, stderr := .piped
    args := #["--config", (run.dir / "config.yaml").toString, "serve"]
    env := #[("JUDGE_PROVIDER_KEY", run.providerKey)] }
  let logs := [← IO.asTask process.stdout.readToEnd .dedicated, ← IO.asTask process.stderr.readToEnd .dedicated]
  run.server.set (some { process, logs })
  let answered ← waitUntil 10000 do pure ((← run.request none "GET" "/" #[]).status != 0)
  unless answered do fail "judge serve did not answer http within 10000 ms"

def Run.stopServer (run : Run) : IO Unit := do
  let some server := ← run.server.get | return
  run.server.set none
  unless ← stop server.process do fail "judge serve did not stop on SIGTERM within 10000 ms"
  let logs ← server.logs.mapM fun log => do pure ((← IO.wait log).toOption.getD "")
  run.record fun evidence => { evidence with serverLogs := evidence.serverLogs ++ logs }

def Run.restart (run : Run) : IO Unit := do run.stopServer; run.startServer

def startRun (judge mock dir : FilePath) (flow : Flow) (evidence : IO.Ref Evidence) : IO Unit := do
  let mockArgs := #["provider.json", "ports", "calls.json"].map fun (file : String) => (dir / file).toString
  let mockProcess ← IO.Process.spawn { cmd := mock.toString, args := mockArgs, stdout := .null, stderr := .null }
  try
    let portsWritten ← waitUntil 10000 do
      unless ← (dir / "ports").pathExists do return false
      pure ((← IO.FS.readFile (dir / "ports")).endsWith "\n")
    unless portsWritten do fail "the mock provider did not start within 10000 ms"
    let [mockPort, judgePort] := ((← IO.FS.readFile (dir / "ports")).trimAsciiEnd.toString.splitOn " ").map (·.toNat!)
      | fail "the mock provider did not write its ports"
    IO.FS.writeFile (dir / "config.yaml") (flow.«given».config.yaml judgePort mockPort (dir / "data") (dir / "cases.yaml"))
    let run : Run := {
      dir, judge, judgePort, evidence, providerKey := (← evidence.get).providerKey
      keys := ← IO.mkRef [], server := ← IO.mkRef none }
    try
      for user in flow.«given».users do run.createKey user
      if flow.«given».serve then run.startServer
      flow.scenario run
    finally
      if (← run.server.get).isSome then
        for upload in (← evidence.get).uploads do
          if let some id := upload.review then try discard <| run.status upload.user id catch _ => pure ()
      mockProcess.kill
      run.stopServer
      IO.FS.writeFile (dir / "server.log") ("".intercalate (← evidence.get).serverLogs)
      let folders ← (← run.reviewIds).mapM fun id => do pure (id, ← run.reviewFiles id)
      let endedAt ← (← run.reviewIds).filterMapM fun id => do
        pure (((← run.reviewJson id "metadata.json").bind (·.getObjValAs? Nat "endedAtMs" |>.toOption)).map (id, ·))
      let providerCalls ← run.providerCalls
      run.record fun evidence => { evidence with folders, endedAt, providerCalls }
  finally
    let _ ← stop mockProcess

def runFlow (judge : FilePath) (mockCache : IO.Ref (Option FilePath)) (flow : Flow) (invariants : List Invariant) :
    IO (Nat × Option Evidence) := do
  let tests := s!"{flow.kind} {flow.name}" :: invariants.map fun invariant => s!"invariant {invariant.name} after {flow.name}"
  let (failures, observed) ← if !(← judge.pathExists) then
    pure (tests.map fun _ => some s!"judge binary not found: {judge}", none) else do
    let evidence ← IO.mkRef ({
      providerKey := s!"sk-or-v1-BDD-{← IO.monoNanosNow}", modelCalls := flow.«given».config.modelCalls } : Evidence)
    let result ← EIO.toBaseIO do
      let dir := (← IO.currentDir) / ".lake" / "bdd" / flow.name
      if ← dir.pathExists then IO.FS.removeDirAll dir
      IO.FS.createDirAll (dir / "data")
      let script := flow.«given».provider.toArray.map fun reply =>
        Json.arr #[toJson reply.marker, toJson reply.delayMs, toJson reply.status, reply.body]
      IO.FS.writeFile (dir / "provider.json") (Json.arr script).compress
      startRun judge (← buildMock mockCache) dir flow evidence
    let observed ← evidence.get
    pure ((match result with | .ok _ => none | .error error => some (toString error)) ::
      invariants.map (·.violation observed), some observed)
  for (test, failure) in tests.zip failures do
    IO.println (failure.elim s!"PASS {test}" fun message => s!"FAIL {test}: {message}")
  pure ((failures.filter (·.isSome)).length, observed)

def runCrossRunCheck (judge : FilePath) (check : CrossRunCheck) (runs : List Evidence) : IO Nat := do
  let failure := if !(← judge.pathExists) then some s!"judge binary not found: {judge}" else check.violation runs
  IO.println (failure.elim s!"PASS cross-run {check.name}" fun message => s!"FAIL cross-run {check.name}: {message}")
  pure (if failure.isSome then 1 else 0)
