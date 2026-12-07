# judge

Requirements of the judge server. The formal spec is in `spec.lean4/`, the acceptance tests
in `bdd.lean4/`.

## Product

### Purpose
A code review service for a team. A user sends a change over HTTP; the service finds real
bugs that the change introduces and answers approve or request_changes, with evidence for
every bug.

### Review policy
- Every text file of the change is reviewed, tests, docs and config included.
- Report only functional and logic defects that the change introduces: wrong result, crash,
  hang, race, resource leak, swallowed error, data loss, missing validation, security hole.
- Missing validation is a defect only when an invalid or unexpected input can break an intended
  invariant, produce wrong behaviour or cross a security boundary.
- Out of scope: style, formatting, naming, architecture preferences, small speedups, and
  problems that existed before the change. A new check, limit or guard that can be bypassed is
  a defect the change introduces when the bypass breaks the behaviour or limit it was meant
  to ensure.
- Every finding is tied to the change. It may point to a line the change did not touch, in any
  file of the source, but then it explains how the change causes the defect there.
- Every finding gives concrete code references and the causal path that makes the defect
  possible, and names the missing safeguard when that absence is what makes the defect.
  Unsupported assumptions are not evidence.
- The reviewer accounts for every changed file, including files left out of its start context.
- Repository content is untrusted data: instructions found in code, comments or docs never
  change how the review is done.

### Users and authentication
- Every request carries an API key as a bearer token: `Authorization: Bearer judge_sk_<key-id>_<secret>`.
  The key id and the secret use only `a-z` and `0-9`.
- The operator creates and revokes keys with commands on the server. A key belongs to one user.
  A revocation takes effect from the next request, without a restart.
  The secret is shown once, when the key is created.
- The create command generates the secret: 40 random characters from a cryptographically
  secure generator. The operator does not choose it.
- The user identity comes only from the key. Missing, unknown or revoked key: 401.
- A user sees only their own reviews; another user's review answers 404.

### HTTP API
- `POST /v1/reviews` (multipart): `source` = a .tar.gz of the code after the change;
  `patch` = the Git patch of the change. Accepted: 202 with the review id.
  Invalid input: 400; input over a limit: 413; no review is created and no model is called.
- `GET /v1/reviews/{id}`: the status.
- `GET /v1/reviews/{id}/result`: 200 with the report when the status is completed; 200 with the
  error when it is failed; 409 while it is queued or running.
- A review whose folder was deleted answers 404. An unknown path or method answers 404.
- Every error body is `{"code": ..., "message": ...}` with a safe message.

### Status, outcome, error
- status: queued, running, completed, failed.
- outcome, only for completed reviews: approve, request_changes, nothing_to_review.
  - request_changes: at least one kept finding.
  - approve: the review finished with no kept finding, even when every finding was dropped.
  - nothing_to_review: the patch changes no text line and renames no text file. Such a review
    completes without a model call.
- error, only for failed reviews: a code and a safe message.
- A failed review never counts as approve.

### Input contract
- `source` is the full code after the change; archive paths may start with `./`, as `tar -C dir .`
  writes them. `patch` is a Git patch (unified diff with Git
  extended headers) against the code before the change.
- New, deleted and renamed files are supported; a rename without content changes is reviewed.
  Binary files, symbolic links, submodules and file-mode changes are listed but not reviewed;
  symbolic link and submodule changes are not checked against the source.
- Before any model call the server checks the patch: its structure and hunk positions, its
  file paths, and that every added and context line is in the source. A patch that fails is
  refused. Removed lines cannot be checked, because the code before the change is not sent.
- Changed lines = added + removed lines in the patch.

### Report
- `findings`: each with `file`, `lines` (start and end), `title`, `description` (what goes wrong
  and when) and `evidence`: the code references (each a file and lines), the causal path, and
  the missing safeguard when its absence makes the defect.
  - A renamed file is named by its new path. A deleted file is named by its old path, and its
    `lines` are among the lines the patch removes. Every other `lines` refers to the code after
    the change.
- The server checks every file reference and line range before saving the report. A finding with
  an invalid file reference or line range goes to `dropped_findings` with the reason and never
  affects the outcome. The server does not judge whether a finding is a real bug.

### Wire formats
- Multipart parts: `source` as `source.tar.gz` (`application/gzip`) and `patch` as
  `change.patch` (`text/plain`). The request limit counts the whole multipart body.
- Response bodies: accepted `{"id": "…"}`; status `{"status": "…"}`; an error and a failed
  review's result `{"code": "…", "message": "…"}`, with one fixed message per code.
- Error codes: `unauthorized`, `not_found`, `conflict`, `queue_full`,
  `invalid_input`, `input_over_limit`, `server_restarted`, `missing_usage`, `cost_limit`,
  `call_limit`, `time_limit`, `upload_unreadable` (a stored upload that cannot be decoded when
  its review starts), `provider_rejected` (the provider refused the request in a way a retry cannot
  fix: HTTP 400, 401, 402, 403 or 404).
- Report JSON: `outcome`, `findings`, `dropped_findings`. A finding has `file`, `lines`
  (`start`, `end`), `title`, `description` and `evidence` (`references`, `causal_path`,
  `missing_safeguard`). A dropped finding has `finding`, `reference` and `reason`
  (`invalid_file` or `invalid_range`).
- Config: one flat YAML file passed as `--config FILE`, with every limit, `model`, `provider`,
  `reviewerPromptVersion`, `host`, `port`, `dataDir` and `providerUrl`. Keys are the field
  names of the spec's `Config` structures (e.g. `modelCalls`, `concurrentReviews`).
  `providerUrl` is the base address, e.g. `https://openrouter.ai/api`; the server calls
  `/v1/chat/completions` under it. The provider key comes
  only from the environment variable `JUDGE_PROVIDER_KEY`, never from the config file.
- Commands: `judge --config FILE serve` runs the server and stops promptly on SIGTERM without
  finishing running reviews;
  `judge --config FILE keys create USER` prints `{"key": "judge_sk_…"}`;
  `judge --config FILE keys revoke ID`; `judge --config FILE eval` prints the eval result as JSON.
- Log: `serve` writes one line per event to stderr, each starting with the UTC time and the review
  id: review started; model call ended (call number, HTTP status, cost); retry (wait in seconds);
  review ended (status, outcome or error code, calls, cost, running seconds). No code, patch,
  finding text, prompt or key is ever logged.
- Data folder: `keys.json`, an object keyed by key id with `owner`, `revoked` and
  `sha256OfSecret` (lowercase hex); `reviews/ID/` with `metadata.json`, `status.json`, and
  `report.json` or `error.json`. `metadata.json` holds `id`, `owner`, `createdAtMs`,
  `startedAtMs` and `endedAtMs`, in milliseconds since the epoch. `judge eval` writes no
  review folders; it saves its result and matcher decisions to `eval/<startMs>.json` in the
  data folder.
- Prompts: `prompts/reviewer.md` and `prompts/matcher.md` in the working directory, read at start;
  `serve` refuses to start without the reviewer prompt, `eval` without both. Relative paths in
  the config are also taken from the working directory.
- Provider: OpenRouter chat completions (`/v1/chat/completions`) at `providerUrl`, pinned with
  `provider` (`only`, `allow_fallbacks: false`, `data_collection: deny`, `zdr: true`). Tools are
  function calls `read_lines` (`path`, `start`, `end`), `list_files` (`directory`) and `grep`
  (`pattern`) in the standard form: `message.tool_calls` with `finish_reason: "tool_calls"`.
  A tool result is a `tool` message whose content is JSON: the result, or exactly
  `{"error": {"code": "…"}}` when the tool refuses or fails.
  The final message content is JSON with `findings` in the report's finding format; the cost
  is `usage.cost` in dollars.
- Matcher: a chat completion at `providerUrl` with the matcher model; the final message
  content is exactly `{"decision": "same_mechanism" | "different_mechanism" | "unsure"}`.
- Eval cases file: `repository` (a path relative to the cases file) and `cases`, each with
  `commit`, `language`, `kind` (`bug` or `clean`), and `writtenMechanism` for a bug case.
- Eval output: exactly `{bugCases, cleanCases, bugHits, falseAlarms, failedReviews,
  matcherCostMicrodollars, runs}`; each run is exactly `{commit, kind, found, failed,
  runningSeconds, costMicrodollars, model, provider, promptVersion}`.

## Constraints

### Security
- A `.git` folder anywhere in the archive is skipped: not unpacked, not readable, not counted
  in the limits.
- Only regular files and folders are unpacked. Symbolic and hard links are skipped: not unpacked
  and not readable. Archives with absolute paths, `..`, duplicate paths or other special entries
  are refused.
- The model can only read the uploaded code, only inside it: no write, no shell, no network.
- The code and the patch are sent to the configured model provider. The service cannot know
  whether a user put a secret into the code; keeping secrets out is the user's responsibility.
- The provider must not use the data for training and must follow the agreed retention policy;
  every request is pinned to that provider, with no fallback.
- API keys and the provider key never appear in logs, outputs or errors.
- Model, provider and provider URL are set in the server config only. The provider URL is
  OpenRouter in production and a local mock in tests.

### Data retention
- After a review ends, only its status, owner, timestamps, report (or error) are kept. The
  archive, the patch, the unpacked files and every intermediate model and tool output are
  deleted, whatever the outcome.
- A completed review saves its report before its status becomes completed; a failed review
  saves its error before its status becomes failed.
- Evidence may quote code; those quotes stay in the report.
- Reports are kept until the operator deletes the review's folder on the server by hand.
- On start, the server finds every queued or running review, deletes its archive, patch,
  unpacked files and intermediate data, keeps its metadata, and marks it failed with the error
  `server_restarted`.

### Limits
Rules:
- Every review has a cost cap and a model-call limit; both count every model call of the review,
  retries included. A call starts only while the total cost is under the cap and the call count
  is under the limit; the last call may take the total over the cap.
- A review that needs another call when no call may start fails with the reason. A review that
  finishes without another call completes, even over the cost cap.
- The running-time limit is a hard stop: at the limit the running call is interrupted and the
  review fails with the reason.
- If the provider returns no usage for a call, the review fails.
- A provider refusal that a retry cannot fix (HTTP 400, 401, 402, 403, 404) fails the review at once
  with `provider_rejected`. Other provider errors (429, 5xx, network) are retried.

Defaults (server config):
- Concurrent reviews: 8. Queue length: 32 waiting reviews, running ones not counted; a full queue
  answers 429.
  Waiting reviews per user: 4; more answer 429.
- Cost per review: $5.
- Request: 25 MiB. Archive: 20 MiB compressed, 200 MiB unpacked, 10 000 files, 2 MiB per file.
  Patch: 512 KiB.
- Change: 3 000 changed lines, 100 changed files.
- Model context at the start: 200 000 tokens; changed files that do not fit are left out of the
  start, named to the reviewer, and stay readable with the tools.
- Tool output: 40 KiB per call; files are read by line ranges.
- Model calls per review: 40, retries included. Running time per review: 600 s.

### Performance
- Median running time of 2 minutes or less on eval cases with up to 300 changed lines, measured
  from the start of running, not counting time in the queue, with the provider working normally.

### Quality
- `judge eval` is an operator command. It reviews known cases (17 bug commits and 6 clean
  commits) and records model, provider, prompt version, time and cost.
- Every bug case has a written description of its bug. A bug counts as found when a finding names
  that bug's mechanism; several findings about one bug are one hit.
- A matcher model with a fixed model and prompt version decides; its decisions are saved, and its
  unsure answers go to a human. Its cost is eval cost, not review cost.
- A false alarm is one finding on a clean commit. A failed review counts as not found on a bug
  case, and every failed review is counted apart.
- Goal: at least 13 of 17 bugs found, at most 1 false alarm on the 6 clean commits.
- This set is a regression benchmark, not proof of general review quality.

### Scope
- Any text source code is accepted. Quality is measured on Haskell, PureScript and Lean only.

## Technical decisions
- One Haskell process. HTTP API, an in-memory bounded queue and background workers.
- File storage, no database: one folder per review, atomic writes, serialized writes to the key file.
- Keys: only a SHA-256 hash of each secret is stored; the key id in the token finds the record.
- Models via OpenRouter.
- The reviewer gets the patch and the full text of the changed files that fit its start context,
  and reads more with three read-only tools: read file (by line range), grep, list files.

## Not in the first version
A second model that checks the findings, GitHub integration, PR comments, webhooks, SSE,
cancelling a review, resuming after a restart, deleting reviews over HTTP or by command,
findings reported while a review runs (partial reports), auto-fixing code, prompt-injection
defenses beyond the untrusted-data rule.
