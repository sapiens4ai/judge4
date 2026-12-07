/-
<?why> prove the main review paths work end to end
<?what> one flow per main path from upload to saved result
<?how> given a config and a scripted provider a scenario acts and then checks replies files and calls
-/
import Harness
import «Api.hs.spec»

/-<flow>a small haskell module whose greeting is the given text-/
def greetingSource (text : String) : List (String × String) :=
  [("Greeting.hs", s!"module Greeting (greeting) where\ngreeting :: String\ngreeting = \"{text}\"\n")]

/-<flow>a git patch that changes the greeting to the given text-/
def greetingPatch (text : String) : String := s!"diff --git a/Greeting.hs b/Greeting.hs
index 3b18e51..a4c1d2e 100644
--- a/Greeting.hs
+++ b/Greeting.hs
@@ -1,3 +1,3 @@
 module Greeting (greeting) where
 greeting :: String
-greeting = \"hello\"
+greeting = \"{text}\"
"

/-<flow>submits the greeting module and patch whose greeting is the upload marker-/
def submitGreeting (run : Run) (user marker : String) : IO Reply :=
  run.submit user marker (greetingSource marker) (greetingPatch marker)

/-<flow>a git patch that only makes a script executable-/
def modeOnlyPatch : String := "diff --git a/run.sh b/run.sh
old mode 100644
new mode 100755
"

/-<flow>a small module and a large text file that both change on their first line-/
def contextSource : List (String × String) :=
  [("Small.hs", "bdd-small-changed\nbdd-small-line-2\nbdd-small-line-3\nbdd-small-full-text\n"),
    ("Big.txt", "".intercalate ((List.range 400).map (s!"bdd-big-line-{· + 1} padding that only the full file holds\n")))]

/-<flow>a git patch that changes the first line of both context files-/
def contextPatch : String := "diff --git a/Small.hs b/Small.hs
index 1111111..2222222 100644
--- a/Small.hs
+++ b/Small.hs
@@ -1,2 +1,2 @@
-bdd-small-old
+bdd-small-changed
 bdd-small-line-2
diff --git a/Big.txt b/Big.txt
index 3333333..4444444 100644
--- a/Big.txt
+++ b/Big.txt
@@ -1,2 +1,2 @@
-bdd-big-old
+bdd-big-line-1 padding that only the full file holds
 bdd-big-line-2 padding that only the full file holds
"

/-<flow>a finding with one reference to the first line of its file-/
def finding (file : String) (startLine endLine : Nat) (description : String) : Lean.Json :=
  json% {"file": $(file), "lines": {"start": $(startLine), "end": $(endLine)}, "title": "callers show the new text",
    "description": $(description), "evidence": {"references": [{"file": $(file), "lines": {"start": 1, "end": 1}}],
      "causal_path": "the change replaces the text that every caller prints",
      "missing_safeguard": "no test pins the printed text"}}

/-<flow>the report of a review that kept no finding-/
def approveReport : Lean.Json :=
  json% {"outcome": "approve", "findings": [], "dropped_findings": []}

/-<flow>the expected eval record of one fixture case apart from its time and cost-/
def evalRun (commit kind : String) (found : Bool) : Lean.Json :=
  json% {"commit": $(commit), "kind": $(kind), "found": $(found), "failed": false,
    "model": "bdd/reviewer", "provider": "bdd-provider", "promptVersion": "bdd-reviewer-1"}

/-<flow>a change with no findings completes as approve-/
def approveWithoutFindings : Flow where
  name := "approveWithoutFindings"
  covers := [``Api.Submit, ``Api.ResponseStatus, ``Api.OwnedStatus, ``Api.OwnedResult,
    ``Report.CompletedOutcome, ``Storage.TerminalStorage, ``Storage.RetainReport]
  «given» := { provider := [answerWithFindings (json% [])], users := ["owner"] }
  scenario := fun run => do
    let accepted ← submitGreeting run "owner" "bdd-approve"
    let id ← accepted.reviewId
    run.waitForStatus "owner" id "completed" 10000
    expectReply "submit" accepted 202 (json% {"id": $(id)})
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 approveReport
    expectEqual "review folder" (← run.reviewFiles id) ["metadata.json", "report.json", "status.json"]
    expectEqual "report.json" (← run.reviewJson id "report.json") (some approveReport)
    expectEqual "provider calls" (← run.providerCallsWith []) 1

/-<flow>a change with a valid finding completes as request_changes-/
def requestChangesWithFinding : Flow where
  name := "requestChangesWithFinding"
  covers := [``Report.ServerPartition, ``Report.ValidFinding, ``Report.CompletedOutcome]
  «given» := {
    provider := [answerWithFindings (json% [$(finding "Greeting.hs" 3 3 "every caller now prints the new text")])]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-request-changes").reviewId
    run.waitForStatus "owner" id "completed" 10000
    let report := json% {"outcome": "request_changes", "dropped_findings": [],
      "findings": [$(finding "Greeting.hs" 3 3 "every caller now prints the new text")]}
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 report
    expectEqual "review folder" (← run.reviewFiles id) ["metadata.json", "report.json", "status.json"]
    expectEqual "report.json" (← run.reviewJson id "report.json") (some report)
    expectEqual "provider calls" (← run.providerCallsWith []) 1

/-<flow>findings with an invalid line range and an unknown file are dropped with invalid_range and invalid_file and the review completes as approve-/
def invalidReferencesDropped : Flow where
  name := "invalidReferencesDropped"
  covers := [``Report.ServerPartition, ``Report.ValidDrop, ``Report.ValidReference, ``Report.ReferenceFile,
    ``Report.CompletedOutcome]
  «given» := {
    provider := [answerWithFindings (json% [$(finding "Greeting.hs" 2 99 "the greeting breaks past the end"),
      $(finding "Missing.hs" 1 1 "a file the upload does not have")])]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-invalid-references").reviewId
    run.waitForStatus "owner" id "completed" 10000
    let report := json% {"outcome": "approve", "findings": [], "dropped_findings": [{
      "finding": $(finding "Greeting.hs" 2 99 "the greeting breaks past the end"),
      "reference": {"file": "Greeting.hs", "lines": {"start": 2, "end": 99}}, "reason": "invalid_range"}, {
      "finding": $(finding "Missing.hs" 1 1 "a file the upload does not have"),
      "reference": {"file": "Missing.hs", "lines": {"start": 1, "end": 1}}, "reason": "invalid_file"}]}
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 report
    expectEqual "report.json" (← run.reviewJson id "report.json") (some report)
    expectEqual "provider calls" (← run.providerCallsWith []) 1

/-<flow>a change with no text change completes as nothing_to_review with zero model calls-/
def nothingToReviewWithoutCalls : Flow where
  name := "nothingToReviewWithoutCalls"
  covers := [``Report.NothingToReview, ``Report.ReviewsFile, ``Report.CompletedOutcome]
  «given» := { users := ["owner"] }
  scenario := fun run => do
    let id ← (← run.submit "owner" "bdd-mode-only" [("run.sh", "echo bdd-mode-only\n")] modeOnlyPatch).reviewId
    run.waitForStatus "owner" id "completed" 10000
    let report := json% {"outcome": "nothing_to_review", "findings": [], "dropped_findings": []}
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 report
    expectEqual "review folder" (← run.reviewFiles id) ["metadata.json", "report.json", "status.json"]
    expectEqual "provider calls" (← run.providerCallsWith []) 0

/-<flow>a malformed upload answers 400 and creates nothing-/
def malformedUploadRefused : Flow where
  name := "malformedUploadRefused"
  covers := [``Input.Admissible, ``Api.Submit, ``Api.ClientErrorStatus]
  «given» := { users := ["owner"] }
  scenario := fun run => do
    let refused ← run.submit "owner" "bdd-malformed" (greetingSource "bdd-malformed") "this is not a git patch\n"
    expectError "submit" refused 400 "invalid_input"
    expectEqual "review folders" (← run.reviewIds) []
    expectEqual "provider calls" (← run.providerCallsWith []) 0

/-<flow>unsafe archives with a parent path or a duplicate path answer 400 and create nothing and a symbolic link outside the upload is accepted while reading it fails and its target text reaches no provider request-/
def unsafeArchiveRefused : Flow where
  name := "unsafeArchiveRefused"
  covers := [``Input.ArchiveSafe, ``Input.ArchiveAccess, ``Runtime.AllowedEffect]
  «given» := { provider := [readLinesCall "link" 1 1, answerWithFindings (json% [])], users := ["owner"] }
  scenario := fun run => do
    let parentPath ← run.submit "owner" "bdd-unsafe-parent" (greetingSource "bdd-unsafe-parent" ++
      [("escape.hs", "main = pure ()\n")]) (greetingPatch "bdd-unsafe-parent") #["-s", ",^escape.hs$,../escape.hs,"]
    let duplicatePath ← run.submit "owner" "bdd-unsafe-duplicate" (greetingSource "bdd-unsafe-duplicate" ++
      greetingSource "bdd-unsafe-duplicate") (greetingPatch "bdd-unsafe-duplicate")
    let outside ← run.writeFile "outside.txt" "bdd-outside-text\n"
    let links ← run.writeFile "link.mtree" s!"#mtree\nlink type=link link={outside}\n"
    let outsideLink ← run.submit "owner" "bdd-unsafe-link" (greetingSource "bdd-unsafe-link")
      (greetingPatch "bdd-unsafe-link") #[s!"@{links}"]
    let id ← outsideLink.reviewId
    run.waitForStatus "owner" id "completed" 10000
    expectError "parent path" parentPath 400 "invalid_input"
    expectError "duplicate path" duplicatePath 400 "invalid_input"
    expectReply "symbolic link" outsideLink 202 (json% {"id": $(id)})
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 approveReport
    expectToolError "reading the link" (← run.toolResults "bdd-unsafe-link")
    expectEqual "review folders" (← run.reviewIds) [id]
    expectEqual "provider calls" (← run.providerCallsWith []) 2
    expectEqual "provider calls with the link target text" (← run.providerCallsWith ["bdd-outside-text"]) 0

/-<flow>an upload over a limit answers 413 and creates nothing-/
def oversizedUploadRefused : Flow where
  name := "oversizedUploadRefused"
  covers := [``Input.WithinLimits, ``Api.Submit, ``Api.ClientErrorStatus]
  «given» := { config := { patchBytes := 100 }, users := ["owner"] }
  scenario := fun run => do
    expectError "submit" (← submitGreeting run "owner" "bdd-oversized") 413 "input_over_limit"
    expectEqual "review folders" (← run.reviewIds) []
    expectEqual "provider calls" (← run.providerCallsWith []) 0

/-<flow>a submission to a full queue answers 429 and creates nothing-/
def fullQueueRefused : Flow where
  name := "fullQueueRefused"
  covers := [``Runtime.QueueHasRoom, ``Runtime.WorkerCapacity, ``Api.Submit, ``Api.ClientErrorStatus]
  «given» := {
    config := { concurrentReviews := 1, waitingReviews := 1 }
    provider := [{ answerWithFindings (json% []) with marker := "bdd-queue-running", delayMs := 2000 },
      { answerWithFindings (json% []) with marker := "bdd-queue-waiting" }]
    users := ["owner"] }
  scenario := fun run => do
    let running ← (← submitGreeting run "owner" "bdd-queue-running").reviewId
    run.waitForStatus "owner" running "running" 10000
    let waiting ← (← submitGreeting run "owner" "bdd-queue-waiting").reviewId
    let refused ← submitGreeting run "owner" "bdd-queue-refused"
    run.waitForStatus "owner" waiting "completed" 10000
    run.waitForStatus "owner" running "completed" 10000
    expectError "third submit" refused 429 "queue_full"
    expectEqual "review folders" (← run.reviewIds) [running, waiting].mergeSort
    expectEqual "provider calls" (← run.providerCallsWith []) 2
    expectEqual "provider calls of the refused upload" (← run.providerCallsWith ["bdd-queue-refused"]) 0

/-<flow>a review that needs a call past the call limit fails with call_limit-/
def callLimitFails : Flow where
  name := "callLimitFails"
  covers := [``Runtime.CallBudgetAllows, ``Runtime.WorkerFailure, ``Storage.TerminalStorage]
  «given» := {
    provider := [readLinesCall "Greeting.hs" 1 3, readLinesCall "Greeting.hs" 1 3, readLinesCall "Greeting.hs" 1 3]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-call-limit").reviewId
    run.waitForStatus "owner" id "failed" 10000
    let result ← run.get "owner" s!"/v1/reviews/{id}/result"
    expectError "result" result 200 "call_limit"
    expectEqual "review folder" (← run.reviewFiles id) ["error.json", "metadata.json", "status.json"]
    expectEqual "error.json" (← run.reviewJson id "error.json") (Lean.Json.parse result.body).toOption
    expectEqual "provider calls" (← run.providerCallsWith []) 3

/-<flow>cost cap a review that needs another call after reaching the cap fails with cost_limit and a review that finishes on the call that crosses the cap completes-/
def costCapApplies : Flow where
  name := "costCapApplies"
  covers := [``Runtime.CallBudgetAllows, ``Runtime.ReportedCharges, ``Runtime.WorkerFailure]
  «given» := {
    config := { modelCalls := 5, reviewCostMicrodollars := 1500 }
    provider := [{ readLinesCall "Greeting.hs" 1 3 with marker := "bdd-cost-limit" },
      { readLinesCall "Greeting.hs" 1 3 with marker := "bdd-cost-limit" },
      { readLinesCall "Greeting.hs" 1 3 with marker := "bdd-cost-crossed" },
      { answerWithFindings (json% []) with marker := "bdd-cost-crossed" }]
    users := ["owner"] }
  scenario := fun run => do
    let capped ← (← submitGreeting run "owner" "bdd-cost-limit").reviewId
    let crossed ← (← submitGreeting run "owner" "bdd-cost-crossed").reviewId
    run.waitForStatus "owner" capped "failed" 10000
    run.waitForStatus "owner" crossed "completed" 10000
    expectError "capped result" (← run.get "owner" s!"/v1/reviews/{capped}/result") 200 "cost_limit"
    expectReply "crossed result" (← run.get "owner" s!"/v1/reviews/{crossed}/result") 200 approveReport
    expectEqual "capped folder" (← run.reviewFiles capped) ["error.json", "metadata.json", "status.json"]
    expectEqual "provider calls of the capped review" (← run.providerCallsWith ["bdd-cost-limit"]) 2
    expectEqual "provider calls of the crossing review" (← run.providerCallsWith ["bdd-cost-crossed"]) 2

/-<flow>start context the first call carries the patch and a changed file that fits while a file over startTokens is only named and read through read_lines-/
def startContextLimited : Flow where
  name := "startContextLimited"
  covers := [``Runtime.InitialContext, ``Runtime.ToolAccess, ``Runtime.AllowedEffect]
  «given» := {
    config := { startTokens := 2000, perFileBytes := 65536 }
    provider := [readLinesCall "Big.txt" 300 300, answerWithFindings (json% [])]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← run.submit "owner" "bdd-small-changed" contextSource contextPatch).reviewId
    run.waitForStatus "owner" id "completed" 10000
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 approveReport
    expectEqual "provider calls" (← run.providerCallsWith []) 2
    expectEqual "calls with the patch and the small file" (← run.providerCallsWith ["+bdd-small-changed", "bdd-small-full-text"]) 2
    expectEqual "calls naming the big file" (← run.providerCallsWith ["Big.txt"]) 2
    expectEqual "calls with line 300 of the big file" (← run.providerCallsWith ["bdd-big-line-300 padding"]) 1

/-<flow>a provider error is retried and the review completes-/
def providerErrorRetried : Flow where
  name := "providerErrorRetried"
  covers := [``Runtime.CallHistory, ``Worker.WorkerStopped]
  «given» := { provider := [providerError, answerWithFindings (json% [])], users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-provider-error").reviewId
    run.waitForStatus "owner" id "completed" 10000
    expectReply "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 approveReport
    expectEqual "provider calls" (← run.providerCallsWith []) 2

/-<flow>a review whose provider never answers fails with time_limit after the deadline-/
def silentProviderTimesOut : Flow where
  name := "silentProviderTimesOut"
  covers := [``Runtime.WorkerFailure, ``Runtime.CallHistory, ``Storage.TerminalStorage]
  «given» := {
    config := { runningSeconds := 2 }
    provider := [{ answerWithFindings (json% []) with delayMs := 30000 }]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-time-limit").reviewId
    run.waitForStatus "owner" id "failed" 10000
    let (started, ended) ← run.reviewTimes id
    expectWithin "running milliseconds in metadata.json" (ended - started) 1900 5000
    expectError "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 "time_limit"
    expectEqual "review folder" (← run.reviewFiles id) ["error.json", "metadata.json", "status.json"]
    expectEqual "provider calls" (← run.providerCallsWith []) 1

/-<flow>a restart fails a running review with server_restarted-/
def restartFailsRunningReview : Flow where
  name := "restartFailsRunningReview"
  covers := [``Storage.RestartRecovery, ``Storage.StatusChange, ``Storage.TerminalStorage]
  «given» := {
    config := { runningSeconds := 20 }
    provider := [{ answerWithFindings (json% []) with delayMs := 30000 }]
    users := ["owner"] }
  scenario := fun run => do
    let id ← (← submitGreeting run "owner" "bdd-restart").reviewId
    run.waitForStatus "owner" id "running" 10000
    run.restart
    run.waitForStatus "owner" id "failed" 10000
    expectError "result" (← run.get "owner" s!"/v1/reviews/{id}/result") 200 "server_restarted"
    expectEqual "review folder" (← run.reviewFiles id) ["error.json", "metadata.json", "status.json"]
    expectEqual "provider calls" (← run.providerCallsWith []) 1

/-<flow>two users review at the same time and each review reads only its own upload-/
def usersReadOnlyOwnUploads : Flow where
  name := "usersReadOnlyOwnUploads"
  covers := [``Input.UploadIndex, ``Runtime.ToolAccess, ``Storage.StatusChange]
  «given» := {
    provider := [{ readLinesCall "Greeting.hs" 1 3 with marker := "bdd-user-alice", delayMs := 1000 },
      { answerWithFindings (json% []) with marker := "bdd-user-alice" },
      { readLinesCall "Greeting.hs" 1 3 with marker := "bdd-user-bob", delayMs := 1000 },
      { answerWithFindings (json% []) with marker := "bdd-user-bob" }]
    users := ["alice", "bob"] }
  scenario := fun run => do
    let alice ← (← submitGreeting run "alice" "bdd-user-alice").reviewId
    let bob ← (← submitGreeting run "bob" "bdd-user-bob").reviewId
    run.waitForStatus "alice" alice "running" 10000
    run.waitForStatus "bob" bob "running" 10000
    run.waitForStatus "alice" alice "completed" 10000
    run.waitForStatus "bob" bob "completed" 10000
    expectReply "alice result" (← run.get "alice" s!"/v1/reviews/{alice}/result") 200 approveReport
    expectReply "bob result" (← run.get "bob" s!"/v1/reviews/{bob}/result") 200 approveReport
    expectEqual "provider calls" (← run.providerCallsWith []) 4
    expectEqual "provider calls with alice's text" (← run.providerCallsWith ["bdd-user-alice"]) 2
    expectEqual "provider calls with bob's text" (← run.providerCallsWith ["bdd-user-bob"]) 2
    expectEqual "provider calls with both texts" (← run.providerCallsWith ["bdd-user-alice", "bdd-user-bob"]) 0

/-<flow>eval reviews the fixture cases and prints hits and false alarms-/
def evalCountsHitsAndFalseAlarms : Flow where
  name := "evalCountsHitsAndFalseAlarms"
  covers := [``Eval.Benchmark, ``Eval.BenchmarkTotals, ``Eval.BugMechanismFound, ``Eval.MatcherRecords, ``Api.OperatorResult]
  «given» := {
    provider := [{ matcherDecision "same_mechanism" with marker := "bdd-matcher-alpha" },
      { answerWithFindings (json% [$(finding "alpha.txt" 1 1 "bdd-matcher-alpha the caller shows the label")])
        with marker := "bdd-case-alpha" },
      { answerWithFindings (json% [$(finding "beta.txt" 1 1 "the caller shows the beta label")])
        with marker := "bdd-case-beta" },
      { answerWithFindings (json% []) with marker := "bdd-case-gamma" }]
    serve := false }
  scenario := fun run => do
    run.unpackEvalFixture ["bdd-case-alpha", "bdd-case-beta", "bdd-case-gamma"]
    let output ← run.command #["eval"] 60000
    expectEvalResult output (json% {"bugCases": 2, "cleanCases": 1, "bugHits": 1, "falseAlarms": 1,
      "failedReviews": 0, "matcherCostMicrodollars": 1000})
      [evalRun "e112dd98860ee51f6e91e6ac4e4f5ed671fa1462" "bug" true,
        evalRun "7c5c48842b3c4e8671b1ee75a8807be20bc16b41" "clean" false,
        evalRun "c51b6d20a13d54da3a0d71c2189e42331865a930" "bug" false]
    expectEqual "provider calls" (← run.providerCallsWith []) 4
    expectEqual "matcher calls" (← run.providerCallsByModel "bdd/matcher") 1

/-<flow>all flows in run order-/
def flows : List Flow := [approveWithoutFindings, requestChangesWithFinding, invalidReferencesDropped,
  nothingToReviewWithoutCalls, malformedUploadRefused, unsafeArchiveRefused, oversizedUploadRefused,
  fullQueueRefused, callLimitFails, costCapApplies, startContextLimited, providerErrorRetried,
  silentProviderTimesOut, restartFailsRunningReview, usersReadOnlyOwnUploads, evalCountsHitsAndFalseAlarms]
