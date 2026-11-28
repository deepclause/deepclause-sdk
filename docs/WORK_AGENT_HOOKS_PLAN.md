# Work agent DML hooks — implementation plan

Status: **phases A/B implemented locally** on `feat/work-agent-hooks`: `on_start`
and `on_message`, state/lifecycle persistence, and mutable effective DML memory.
Tool/result/response hooks (phases C/D) remain proposed and are rejected if declared.
Hooks were introduced in Work contract 2; the current contract is version 3
(inboxes and process-only consume). See `docs/WORK_MODE.md` and
`sdk-examples/hooked-agent.dml` for the implemented surface.

Baseline: local `main`, after merge `07005b3` of `feat/serve-work-http`
(including conversation restoration, separate workflow runs, and AgentVM fixes).

## 1. Goal and core decisions

Keep `shell/1` with `kind: agent` and the existing SDK conversation lifecycle,
but let explicitly declared DML hooks control selected agent decisions. Do not
introduce `kind: agent(Predicate)`, infer `agent_main/0`, or keep an indefinitely
running DML input loop alive.

**Hooks must be able to change the agent's model-facing messages through normal
DML memory operations such as `system/1` and `user/1`.** Running a predicate with
a read-only copy of history is insufficient. Successful hook memory changes must
be visible both to subsequent calls inside that hook and to the outer Work agent.

Other decisions:

- No hooks means unchanged behavior and no extra model calls.
- Hooks are host-invoked DML predicates, not tools offered to the model.
- A message hook can answer directly, bypassing the default assistant entirely.
- Optional explicit application state is threaded through hook arguments, separate
  from conversation memory. No second agent/session owner or database is added.
- Work restrictions, host approvals, sandbox selection, cancellation, streaming,
  usage accounting, and snapshot compatibility continue to apply.
- Implement the reusable behavior in the SDK, not separately in serve, TUI, and web.

## 2. Proposed declaration and predicate contract

Add an optional `hooks` dictionary to an agent shell. Keys name lifecycle events;
values name backing predicates, e.g. `on_message: "route_message"`. Preserve the
existing `system`, `welcome`, `tools`, `host_tools`, and `workflows` fields.

Use one signature for every hook:

`Hook(Context, StateIn, StateOut, Decision)`

`Context` is a versioned tagged DML dict containing the event-specific data and
read-only session/turn identifiers. Active message memory is supplied through the
DML frame, not a second mutable `Context.messages` copy. Hooks inspect it with
`get_memory/1` and modify it through the normal memory predicates.

Initial state is an empty tagged dict (`state{}`). Without `on_start`, that remains
the initial application state. A hook that does not need state returns it unchanged.

| Hook | When it runs | Valid decisions |
| --- | --- | --- |
| `on_start` | Once, on the first user turn of a new logical agent conversation | `continue` |
| `on_message` | After staging a user message, before default assistant execution | `continue`, `reply(Text)`, `reject(Reason)` |
| `on_tool_call` | Before an actual top-level Work assistant tool invocation | `allow`, `deny(Reason)` |
| `on_tool_result` | After recording an actual tool result, before the next model call | `continue` |
| `on_response` | Before publishing the final assistant response | `continue`, `reply(Text)` |

Start with the first two hooks; tool and response hooks are later phases below.
Unknown hook keys are validation errors, not silently ignored extension points.
Use the canonical spelling `on_tool_call`, not several equivalent aliases.

Validate names, arity 4, existence in the pinned harness, and one predicate per
hook key. Reject closures, executable query strings, unknown decisions, unbound
results, and hooks on workflow-only shells. Declaration parsing, normalization,
rendering, editing, export, and restore must preserve hooks losslessly.

## 3. Message semantics: one effective context, preserved provenance

### 3.1 Separate the transcript from effective model context

The original user submissions, actual tool execution records, and published
assistant replies remain the truthful session transcript. Hook-authored context
must not impersonate an additional human submission or silently rewrite that audit
record. Maintain provenance and stable identity for context entries:

- Original user/assistant transcript entries.
- Harness-authored memory entries, including `system/1` and `user/1` additions.
- Internal hook task memory, distinct from a public assistant response.
- Structured provider/tool protocol records, preserved without lossy conversion.

The effective context may differ from the original transcript. Both must restore
coherently; the event journal remains a presentation/execution record, not the
sole source of truth for model memory. Do not create independent competing Work
and hook conversation stores that drift after a turn.

### 3.2 Execute hooks against staged effective memory

1. Stage the incoming user message exactly once in effective conversation memory.
2. Seed a dedicated foreground hook frame from that memory.
3. Run the declared hook with the current explicit application state.
4. Collect the successful frame's resulting memory and validated outputs.
5. Commit the memory/state transition at the documented boundary, then act on the
   decision. The next outer model call must use the committed effective memory.

The bridge must not leave changes solely in the existing DML `harness` memory
slot while `HarnessAgent.messages` continues using an old copy. Likewise, do not
permanently overwrite unrelated manual-workflow memory as a side effect of
preparing a disposable hook frame.

### 3.3 Preserve existing DML memory meanings

- `system(Text)` appends harness-authored system context. It does not replace all
  previous system messages or modify the immutable host policy.
- `user(Text)` appends harness-authored user-role context. It does not generate
  another visible human turn or recursively invoke `on_message`.
- `get_memory/1` reads the hook's current logical memory, including earlier
  successful changes in that frame.
- Memory-bearing `task/N` sees that memory; its accumulated memory is subject to
  the same successful-hook commit. Internal task text is not automatically a
  public assistant reply.
- Isolated `prompt/N` and `with_fresh_memory/1` retain their existing isolation and
  do not leak their scratch memory back to the Work agent.
- `clear_memory` clears the hook-editable effective context, not the session
  journal or protected host instructions. A hook may use it followed by `system/1`
  and `user/1` to deliberately rebuild the text context for subsequent requests.
- `with_model/2` and `with_tools/2` remain scoped to the enclosed DML computation;
  they do not permanently change the outer agent's model or tool grants.

Split the existing combined Work prompt into a protected host policy/environment
layer and an initially seeded, hook-editable harness/persona layer. Shell-authored
`system` content belongs to the latter. Policy enforcement is still in host code;
no arrangement of system messages can bypass tool registration or approval.

### 3.4 Protect structured model protocol

`LLMBackendMessage` contains tool IDs, media references, and opaque provider data
that `MemoryMessage` and `HarnessAgent.getMessages()` do not retain. Do **not**
flatten the entire live provider conversation through those text-only APIs and
then rebuild it after a hook.

Use a lossless context bridge with host-owned identities/opaque segments. DML
gets a documented text projection for opaque provider/tool groups, not writable
provider blobs or credentials. Memory edits affect editable entries; any removal
of completed protocol context must omit whole eligible groups, never leave an
orphan tool result or mutate a signed/native provider object in place. An active
assistant tool-call batch and its required results remain protected until closed,
even if a tool hook calls `clear_memory`.

Prototype this bridge before implementing later hooks. If a provider record
cannot safely be transformed, preserve its opaque group and report unsupported
edits rather than silently corrupting the request. Exercise multi-system-message
normalization and media handling through the actual backend adapters. Model or
provider switching must use the current adapter's compatibility rules, not replay
foreign native records merely because a saved hook context contains them.

## 4. Control flow and commit boundaries

### New user turn

- `on_start`, if needed, initializes state/context before the first message hook.
  Its context does not expose the staged user message; the first `on_message`
  receives that message after initialization.
- `on_message` runs once per accepted top-level user message.
- `continue`: commit the validated state and effective memory, then invoke the
  existing assistant against that context without appending the request again.
- `reply(Text)`: commit the hook transition and pass the text to common response
  finalization; make zero outer assistant calls. Publish/persist one final reply.
- `reject(Reason)`: retain the original submission and rejection in the transcript,
  commit validated application state (e.g. an attempt counter), but discard staged
  message edits and omit that rejected submission from future model context.
- A failed/exceptional/cancelled hook discards its staged memory and state, reports
  a turn error, and never silently falls through to the default assistant.

A successful hook transition is a commit point, not a transaction around the
whole remaining turn. A later provider failure does not undo an already accepted
state transition. Never promise rollback of files, commands, model usage, DML
non-backtrackable facts, or external side effects.

### Tool invocation and result

Tool hooks cover the actual top-level Work assistant tool loop: declared typed
tools, available host helpers, and `run_workflow`. A manual workflow invocation
is not a synthetic user message and does not invoke these agent hooks.

- Validate tool existence/schema before invoking `on_tool_call`; invalid requests
  remain truthful tool errors and are not passed to the tool body.
- `allow` commits the hook transition and proceeds through the original execution
  wrapper, including a fresh policy/approval check. It is not a permission grant.
- `deny` records a paired error result for the original call ID; the tool body
  never runs. The assistant can explain or choose another permitted action.
- No argument rewriting, tool substitution, or fabricated successful results in
  the initial contract.
- Record a real tool result before `on_tool_result`. That hook may update memory
  for the next model call but cannot overwrite the actual execution record.
- On hook failure/cancellation mid-batch, terminate the turn, preserve completed
  results, and close outstanding protocol calls with truthful not-executed/error
  results. Do not leave incomplete tool pairs or retry already executed effects.

### Response and streaming

Both direct hook replies and default assistant replies use common finalization.
`on_response`, once introduced, sees the candidate reply and can replace it without
requesting another outer model turn. Its message edits affect subsequent context.

When that hook is declared, buffer each outer model response's text until its
final/tool-call status and response hook outcome are known. Do not first stream a
raw final answer and then replace it invisibly. Unhooked agents retain existing
live streaming. Hook-internal streams/reasoning are tagged nested activity, not
unconditionally appended to the public assistant message. Direct replies must not
be duplicated by intermediate DML task output.

## 5. Explicit state and lifecycle persistence

Use a bounded, versioned, data-only codec for `StateIn`/`StateOut`: ground tagged
dicts, lists, strings, atoms, finite numbers, and booleans. Preserve term types;
reject open variables, cyclic terms, executable closures, handles, and unsupported
values rather than printing and later executing arbitrary Prolog source. Set
explicit size/depth limits and avoid silent numeric truncation.

Persist application state, effective context, and lifecycle markers together in
the existing SDK session snapshot. Do not store a Prolog execution stack or a
separate DeepClause conversation. State is supplied to hooks, not automatically
copied into every model prompt.

- `on_start` is lazy: shell validation, deployment probes, history reads, diagram
  generation, and session listing must not execute it.
- With persistent history, record initialization as in-progress before running it,
  then atomically checkpoint the completed marker with its state/context. Refuse
  execution if required lifecycle persistence fails; do not swallow that failure
  as a cosmetic history warning.
- Restoring a completed session restores its state/context without rerunning
  `on_start`. An interrupted initialization is surfaced as interrupted and is not
  automatically retried; initially offer starting a new conversation rather than
  silently repeating initialization effects.
- An interrupted later hook/turn is not automatically replayed. Resume from the
  last committed state/context and expose the interrupted operation honestly.
- Viewing an archive never runs a hook. Sending to a compatible restored agent
  retains normal send-to-reopen semantics without reviving old processes/forms.
- Pinned program/script identity includes hook declarations and implementations;
  current model/tool policy still applies on restore. New conversations have fresh
  state. Follow the SDK's existing fork/copy semantics explicitly in tests.
- Old snapshots without hook metadata remain valid for unhooked shells. Never
  guess that a legacy session with newly added hooks has completed initialization.

No claim of exactly-once external effects across crashes is made. Initialization
markers prevent silent replay; they are not a transaction with an external tool.

## 6. Execution boundaries and limits

- Execute hooks as foreground Work frames under the current session's exclusive
  operation. Do not call a public executor that tries to reacquire that same
  operation lock, and do not use Develop scratch authoring transactions.
- Charge nested model calls to the enclosing turn budget; use current backend,
  credential resolution, cancellation, provider concurrency, gas, and timeout
  limits. Keep hook-specific sub-bounds within the parent limits.
- Commit one successful solution only; do not enumerate additional solutions or
  backtrack to repeat side effects. Hook authors must make effectful branches
  deterministic. A rejected decision is not an invitation to try another solution.
- Hook-originated tasks, prompts, capabilities, and replies do not recursively
  invoke the same outer hooks. Tag origin and active hook scope explicitly.
- No hooks for Develop authoring, background process inboxes, title generation,
  compaction model calls, or hook-internal LLM/tool calls in this initial feature.
- Hook DML uses only existing runtime capabilities and nested tool scopes. Shell
  assistant tools do not automatically become tools for every nested task.
- AgentVM selection and all existing approval/tool wrappers remain intact. Allowing
  a tool via a hook never enables an unavailable capability.
- Do not let steering inject messages around the message hook. Initially reject
  steering for hook-enabled active turns with a clear unsupported-operation error;
  normal new turns remain serialized. Add steering semantics separately.
- No persistent custom loop, new REST raw-goal endpoint, automatic process restart,
  compiler, or dynamic hook/authoring tool exposure.

## 7. Implementation seams

1. **Contract:** `src/types.ts`, `src/work/index.ts`, and the shell normalization/
   JSON export predicates in `src/prolog-src/deepclause_mi.pl`. Extend validation,
   canonical rendering, snapshot identity, and round-trip tests together.
2. **Memory/frame bridge:** a small SDK module such as `src/repl/work-hooks.ts`,
   with narrow MI/runner helpers for seeding staged memory and returning successful
   frame memory. Reuse existing execution infrastructure without granting authoring.
3. **Coordinator:** `src/repl/session.ts` owns hook state, lifecycle, serialized
   dispatch, persistence, and event forwarding. `src/repl/agent.ts` exposes safe
   message staging/finalization and tool-loop interception seams; do not overwrite
   private messages via casts or reuse lossy history projections as a live codec.
4. **History:** extend `src/repl/history.ts` snapshot types/validation for state,
   effective context provenance, and initialization status. Keep old readers from
   silently ignoring semantically required hook state.
5. **Hosts:** use the same SDK path through `src/repl/index.ts`, serve's session
   worker, CLI/TUI Work, and sibling web runtime/RPC. No serve-only semantics.
6. **Presentation:** add bounded hook activity/failure events with hook name, turn,
   and origin. Keep intermediate routing output out of the final assistant reply;
   preserve usage attribution and redaction. Hook failures are visible errors.
7. **Versioning:** bump the Work contract/runtime identity for the new required
   behavior; bump worker/RPC or persisted schemas where their payloads change.
   Old hosts must reject hook-bearing deployments they cannot execute, not silently
   fall back to a plain agent. Do not bump unrelated journal protocols by habit.

## 8. Delivery phases

### A. Contract and lossless memory bridge

Specify event/decision/state codecs, memory provenance, protected protocol groups,
commit boundaries, and initialization lifecycle. Prove successful `system/1` and
`user/1` edits reach the next actual backend request; prove failed/fresh-memory
edits do not. This is the gating prototype, not an optional enhancement.

### B. `on_start` and `on_message`

Implement validation, lazy initialization, explicit state, direct replies,
rejection, cancellation, persistence/restore, and unchanged unhooked behavior.
Add a reviewed math/text/other routing example using the user's existing
`triage`/`handle` helpers, without an input loop or an unnecessary outer LLM call.

### C. Tool hooks

Implement allow/deny interception, result-context updates, protocol-safe batch
failure handling, approval preservation, and recursion guards. Scope interception
to the standard Work assistant tool loop.

### D. Response hook and host parity

Implement response transformation with consistent buffered streaming, then verify
serve, TUI, and sibling web behavior, shell-editor round trips, event replay, and
compatible/incompatible host handshakes. Do not advertise a hook a host ignores.
Update authoring documentation alongside each shipped phase.

Deferred: `on_resume`/`on_error`, background event hooks, tool argument rewriting,
synthetic tool results, configurable hook chains, generic per-LLM-call hooks,
steering, state migrations, and execution-continuation/process recovery.

## 9. Acceptance and regression matrix

- Existing unhooked Work shells retain request order, tool grants, streaming,
  workflow behavior, and model-call counts. Develop is unaffected.
- Contract decode/render/export/editor round trips preserve every hook; invalid
  names, arities, keys, decisions, and state fail before action dispatch.
- `on_start` runs once on first chat, not on validation/read/probe/restore. Failed
  or crash-interrupted initialization never silently repeats effects.
- `system/1` and `user/1` additions appear in a captured outer backend request in
  order, including after save/restore; the incoming user message is not duplicated.
- `get_memory/1`, memory-bearing tasks, isolated prompts/fresh-memory scopes, and
  `clear_memory` follow the specified semantics. Branch failure/cancellation does
  not leak uncommitted edits; protected host policy remains present.
- Rebuilding effective context does not alter the original transcript, fabricate
  human messages, expose secrets/provider blobs, lose media, or invalidate tool
  call IDs/native reasoning data. Test real adapter serialization, not just text.
- The routing example returns math/text replies with zero outer assistant calls;
  `continue` uses edited context with the standard assistant. Scoped model/tool
  selection still works, and hook usage is accounted to the owning turn.
- State advances across hooks/turns, stays isolated across sessions, and survives
  compatible restores/forks. Unsupported/oversized/cyclic state is rejected.
- Denied or invalid tool calls cause zero body executions. Allowed calls still
  require normal approval/current registration. Result hooks cannot rewrite facts
  about executed side effects. Multi-call batches remain protocol-valid on failure.
- Hook-internal calls do not recurse through outer hooks or gain authoring tools.
  Manual workflows, background work, titles, and compaction do not trigger hooks.
- Cancellation, timeout, gas/model budget exhaustion, and persistence failure
  terminate the correct owner without silent fallback, auto-retry, or process
  recovery; another session remains responsive.
- A transformed final response is the same in live UI, persisted transcript, and
  future model context. No raw-answer flash or duplicate direct reply occurs.
- Browser disconnection/session switching does not cancel server-owned work.
  Archived history remains read-only until an actual user action requests work.
- Build, full SDK tests, focused hook/Work/serve tests, real Chrome smoke, runtime
  identity checks, and sibling web build/tests pass. Tests use fake backends where
  possible and do not require new credentials, releases, or a Git push.

## 10. Documentation to update when implemented

Update `docs/WORK_MODE.md`, bundled `DML_SHELL.md`, `DML_TASKS.md`,
`DML_REFERENCE.md`, `HARNESS_EXAMPLES.md`, the SDK embedding API, and serve API/UI
notes. Explain the new opt-in Work hook memory bridge without falsely claiming
that all existing authoring, Work, and DML memory stores have always been shared.
Include the routing example, stateful staged intake, context augmentation/rebuild,
and a tool-denial example, plus initialization/restore and streaming caveats.

## 11. Planning baseline validation

The clean merged source (excluding unrelated working-tree edits) built successfully
and passed the full SDK suite: **136 files passed, 2 skipped; 1,166 tests passed,
1 expected fail, 26 skipped**. Evidence: local
`/tmp/dc-hooks-merge-validation.Y4EjMd/build.log` and `tests.log`.

The pre-existing judge/runtime edits were excluded from feature commits and
restored afterward; their binary Git diff was verified byte-for-byte identical.
This validates the merged baseline, not the later hooks implementation. The
acceptance matrix above remains the phased implementation checklist. Nothing was
pushed or released.

## 12. Initial implementation notes

- Added explicit shell decoding/validation/rendering for start/message hook names;
  the SDK coordinator invokes owned foreground frames and commits one solution.
- DML message projection references preserve whole native provider/tool groups and
  media; successful message-memory changes affect the outer agent. The host policy
  stays separate, and temporary hook memory cannot overwrite workflow memory in a
  saved snapshot, even during teardown.
- Versioned state/context and initialization markers use temp-and-rename SDK
  snapshot writes (atomic on native filesystems; the browser OPFS shim currently
  emulates rename). Metadata marks sessions requiring hook state: a missing or
  unreadable required snapshot fails closed rather than reinitializing. Required
  checkpoint failures prevent dispatch; interrupted initialization is not replayed.
  State is data-only, depth 32 / 64 KiB; context is bounded at 8 MiB.
- Hook-internal output is technical activity. Direct replies publish once. Hooks
  share the turn budget, cancel with their owner, and have a 30-second sub-bound.
- Ordinary assistant workflow tools remain intact. SDK and serve regressions cover
  actual `run_workflow` invocation, memory-bearing hook tasks, state restoration,
  and send-to-reopen. The shipped routing example is exercised with a fake model
  resolver/backend; no provider credentials are needed for the tests.
- No tool/result/response hook interception or response-stream transformation is
  advertised in this initial phase. No hooks run for manual workflows, background
  work, Develop, title generation, or compaction calls.

### Initial phase validation

- SDK build/runtime identity checks passed (Work contract **2**).
- Full SDK suite: **137 files passed, 2 skipped; 1,189 tests passed,
  1 expected fail, 26 skipped**. This includes the pre-existing judge changes.
- Sibling web production build passed; **26 files / 113 tests passed**.
- Real Chrome serve smoke covers direct hook replies without an outer model call,
  effective context changes, initialization once, and state retention across a
  real server restart, alongside the existing workflow/process/security checks.
