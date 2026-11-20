# Serve session semantics and API discovery

## Requested changes

1. Explicitly continue persisted agent conversations, retaining SDK conversation
   memory but never resurrecting background processes or stale input/forms.
   Report lost process attempts in the UI and resume event. Refuse incompatible
   deployment snapshots rather than silently mixing harness versions.
2. Distinguish `agent` conversations from `workflow` execution sessions. New
   conversation means agent (only for an agent shell); clicking a workflow creates
   a dedicated run. Workflow sessions have no chat composer, and display workflow
   name/state. Existing low-level workflow operations remain compatible.
3. Generate bounded, cancellable LLM titles for agent chats only; preserve manual
   names, account usage separately, and do not let naming failures affect execution.
4. Verify and document existing `--model` selection.
5. Add authenticated harness-specific API metadata/OpenAPI and a branded API docs
   page, including typed workflow examples and copyable curl commands. Never put
   bearer secrets into documentation payloads.
6. Verify named harness lookup and HEAD fallback. The initial implementation
   incorrectly applied the pi extension's source-directory restriction to the
   standalone SDK command. Corrected: explicit workspace DML paths are allowed;
   named lookup reads `.deepclause/repl` first, then `.pi/deepclause/repl`, without
   initializing/migrating either store. Pi extension layout remains unchanged.

## Implementation

- Versioned session metadata: kind, title source, workflow run status, continuation
  warning. Explicit continuation endpoint restores the same session ID and isolated
  SDK history under current model/tool policy. No automatic process restart.
- Dedicated workflow-run endpoint, independent of selected/archived agent session.
  Diagrams use a separate deployment runtime and remain available from history.
- Separate background title job with timeout, no tools, small output and bounded
  user/answer context. Manual renames win races. Close/cancel abort title work.
- UI separates agent conversations/run history, exposes Continue clearly, shows
  process-loss warnings, and links to harness-specific backend documentation.
- Tests: session/run isolation, archive continuation and restored memory, process
  loss, incompatible snapshots, naming/manual race, workflow-only shells, docs/curl,
  model CLI and named harness lookup; real Chrome smoke and full suite.

## Implementation notes

- Internal serve worker protocol is now 2, so a stale worker cannot silently
  ignore continuation/session-kind fields. Journal envelope remains v1.
- Root workers restore SDK snapshots with `resume: true`, clear obsolete
  suspensions, retain process history, and add the SDK's model-facing resume note.
  Current deployment hash/model/tool policy apply. No process recovery is exposed.
- Each L2 worker incarnation now has a UUID-qualified PID namespace. Persisted old
  pids cannot alias a new worker's p1. Old process trace requests read saved traces,
  not a new runtime's empty capture; empty current captures preserve prior traces.
- Dedicated workflow runs expose actual typed results in `session.workflow.result`.
  Legacy low-level workflow operations inside agents remain compatible; old
  workflow-only histories are explicitly labelled as potentially multi-run.
- Diagram generation is independent of selected runtime state, including a global
  no-session endpoint. Archived diagram-usage writes and continuation are ordered
  to avoid overwriting restored metadata; runtime cleanup runs even on write error.
- Untitled continued agents use bounded restored question/answer context for their
  title. Manual titles always win; naming is tool-free, cancellable, accounted and
  non-fatal. Viewing history never triggers execution or mass auto-naming.
- Assistant tools and Host capabilities are visible only in the top-right Info
  modal beside Processes. Their diagram controls remain available inside Info.

## Validation

- Build, TypeScript, bundled-doc synchronization and runtime identity checks passed.
- Full suite: **135 files passed, 2 skipped; 1,156 passed, 1 expected fail,
  26 skipped (1,183 total)**. Includes 31 serve tests and PID-incarnation regression.
- Expanded real Chrome smoke passed: Info-only capability/tool display, model
  titles, independent workflow sessions, restored agent memory/composer, lost-process
  warning, saved-history diagrams, authenticated harness-specific curl docs,
  logs/traces, session switching and mobile/narrow (320px) layouts.
- Visually inspected Info and workflow screenshots. Browser captures:
  `/tmp/deepclause-serve-sessions-final{,-info,-work,-mobile}.png`.
- `git diff --check` passed. Package dry-run includes documentation page/client,
  API discovery generator and read-only named-slot loader.
- CLI integration verifies an explicit non-default provider/model and both
  `--harness` (main) / `--harness saved`, without provider credentials for pure
  workflows or rewriting shared slots. HEAD-only loading is tested.
- No compiler path was added, no dependencies/provider credentials changed, and
  unrelated judge/runtime working-tree edits were preserved.

Evidence: `/tmp/dc-serve-sessions-final-build.log`,
`/tmp/dc-serve-sessions-final-full.log`,
`/tmp/dc-serve-sessions-final-smoke.log`,
`/tmp/dc-serve-sessions-pack.json`.

## Standalone source-path correction

The user's existing REPL stores harnesses under `.deepclause/repl`. The directory
name itself is not a workspace escape, and the standalone SDK command must not
apply the pi extension's source-directory convention as a file-loading ban.

- Removed directory-name bans; real-path workspace containment remains enforced.
- `--harness main` / bare `--harness` read the SDK store first, with the pi store
  as a compatible fallback. Both live-source and HEAD-only lookup remain read-only.
- Default runtime/policy paths remain `.pi/deepclause`; no config or credential
  migration is performed.
- Added CLI regressions for the exact explicit-file / named / bare SDK commands,
  plus store precedence and SDK HEAD-only lookup.
- Validation: `npm run test:serve` rebuilt successfully; **34 tests passed across
  all 5 serve test files**, including the exact standalone paths. Evidence:
  `/tmp/dc-serve-source-path-fix.log`. The installed `deepclause` executable resolves
  to this checkout's rebuilt `dist/cli/index.js`.

## Send-to-reopen and launch-label correction

The user's saved chats and current deployment had the same program hash, but
old file launches were labelled `harness` while `--harness main` was labelled
`main`. Matching labels as well as hashes incorrectly disabled continuation.

- Program compatibility is checked by deployment hash, not the display/launch
  label. Restoration retains each conversation's original SDK history namespace;
  merely removing the label check would otherwise read the wrong history root.
- Removed the extra Continue button. Compatible saved chats have an editable
  composer, and submitting a chat restores memory before starting that message.
  Viewing history still performs no runtime/model execution.
- Explicit `POST /continue` remains available for API clients. Processes, forms
  and execution continuations are never silently restarted.
- Genuinely changed programs stay read-only, explain the saved/current hashes,
  and offer a working New agent action instead of an unexplained dead button.
- The deployment header consistently shows the current launch name; historic
  labels remain internal to their original saved namespace.
- Validation: build and **all 35 serve tests passed**. Expanded real Chrome smoke
  also passed across actual server restarts: send-to-reopen, retained memory,
  `example` → `main` launch alias, and a genuine program change with actionable
  read-only history. User workspace/session files were only inspected, not edited.
- Evidence: `/tmp/dc-serve-reopen-fix-tests.log`,
  `/tmp/dc-serve-reopen-fix-smoke.log`.

## Serve sandbox verification and command ownership

- Confirmed CLI `--sandbox` / `--require-sandbox` reach session toolsets, root
  worker execution settings, and persisted child launch policy. Startup now
  reports the actual shell backend instead of an ambiguous sandbox warning.
- Exercised real AgentVM bash through DML workflows, background processes, and
  explicitly declared assistant host tools, including `:- require_sandbox.` and
  the `--no-tools` opt-out. No provider credentials or guest network access needed.
- Fixed a real `VM is busy` failure: each session's shared AgentVM command channel
  now serializes callers. Queued cancellation leaves the active caller alone;
  active cancellation, timeout, or disposal invalidates pending commands without
  replay. VM stop is awaited before a new incarnation can start.
- Cancellation and wall-clock timeout now cover VM startup too, and late startup
  completion cannot execute a cancelled command. A failed VM never falls back to
  the unsandboxed host. Added six deterministic command-ownership regressions.
- A separate real-VM probe verified concurrent startup/commands, startup
  cancellation without the marker file being written, and subsequent fresh-VM
  execution. Evidence: `/tmp/dc-serve-sandbox-regression.log`.
- Validation: rebuilt successfully; full suite **136 files passed, 2 skipped;
  1,168 tests passed, 1 expected fail, 26 skipped**. `git diff --check`, CLI help,
  and runtime identity checks passed. Evidence:
  `/tmp/dc-serve-sandbox-final-build.log`, `/tmp/dc-serve-sandbox-full.log`.
