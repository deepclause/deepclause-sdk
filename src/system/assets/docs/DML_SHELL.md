# Work shell contract

Use a normal shell assistant for ordinary conversation, even with a custom
persona, welcome or tools. Write a DML chat loop only for explicitly custom
turn-by-turn control logic. A shell library needs no `agent_main`.

## Agent shell

```prolog
length_of(Text, N) :- string_length(Text, N).
label(Text, Label) :- prompt("Give a short title for: {Text}", string(Label)).
shell(_{
    kind: agent,
    system: "You are a concise writing assistant.",
    host_tools: [],
    tools: [_{name: "text_length", goal: "length_of", description: "Count characters.",
              inputs: [_{name: "Text", type: string}], outputs: [_{name: "N", type: integer}]}],
    workflows: [_{name: "Create title", goal: "label",
                  inputs: [_{name: "Text", type: string}], outputs: [_{name: "Label", type: string}]}],
    welcome: "Ask about text, or create a title."
}).
```

The Work assistant gets real typed tools plus `run_workflow` if workflows exist.
It does not get DML/authoring tools such as `execute`, `listing` or `define`.
Describe persona/domain in `system`; put capability semantics in tool descriptions.
`welcome` is Markdown. Users can edit this contract in the web Shell editor or in
Develop. TUI Work is entered with `deepclause repl --mode work --harness NAME`;
`/workflows` opens its chooser. Without a shell, use Develop or an explicit Run;
internal predicates are never automatically exported.

## Metadata names must be text, not variables

Write `name: "Query"`, `name: "Url"`, `name: "Report"` (or quoted atoms).
Bare capitalized `Query`, `Url`, `Report` are Prolog variables, not labels. They
produce unbound/empty runtime parameter names. The visual editor quotes names
for you; when authoring DML directly, include the quotes.

`end_turn` refuses an invalid shell before publishing a version. Keep the
transaction open, correct the declarations, then commit again. Full-source
editor saves are checked too. This validates the Work interface; executing a
backing predicate alone is not a substitute for validating its tool declaration.

## Inputs and outputs

For EVERY tool/workflow, actual predicate arguments are inputs followed by outputs,
in declared order. Arity = input count + output count. Manual starts ask only
inputs, leaving outputs unbound. Bind outputs and return; do not call `answer/1`
in place of returning them. An output cannot be left unbound just because text
was printed. Use zero outputs explicitly for a side-effect-only workflow.

Supported Work boundary types are string, integer, number, boolean and file.
A `file` input is a workspace-relative path supplied by the picker/upload, not raw
bytes or a raw Prolog term. Object/array boundary types are currently rejected;
use a JSON string or a file instead. General task/schema outputs still support
complex values. Runtime tool schemas are authoritative, not a wish list.
Old `args` is legacy input data only; author new shells with `inputs`/`outputs`.

Fields preserve `description` in forms and tool schemas. Inputs are required by
default. A typed `default` makes an input optional; `required:false` requires a
default, and `required:true` cannot also have one. For example:
`_{name:"Date",type:string,description:"Empty means today's UTC date",default:""}`.
Omitted/undefined inputs use their defaults; explicit empty strings remain empty
strings for DML to interpret. Null is invalid; false and zero are real values.
Clearing an optional numeric form field omits it; numeric/boolean defaults must
have those types, not quoted strings. Outputs may describe their meaning but must
always bind and cannot declare defaults/required. Every declared input still
occupies one positional predicate argument, including an omitted defaulted input.

## Workflow composition

Same-module predicates compose normally. In `serve`, when the host registers the
run_workflow capability, a workflow can invoke another existing bundled/published
workflow without copying source:

```prolog
reuse(Text, Report) :-
    run_workflow("Text statistics", _{'Text':Text}, R),
    ( get_dict(ok,R,true) ->
        get_dict(outputs,R,Outputs), get_dict('Report',Outputs,Report)
    ; throw(error(workflow_failed(R),reuse/2))
    ).
```

Use the EXACT supplied name and input/output keys from reference topic workflows;
this example's name/fields are placeholders, not a guaranteed installed workflow.
The result contains ok/status/outputs/output/elapsedMs and error on failure.
A missing/deleted workflow or invalid typed inputs fails honestly. Calls run in
separate ordinary workflow execution sessions; use returned data explicitly, not
shared memory or another workflow's private predicates. Child runtimes close on
return and stop their background processes: compose completed results, not detached
job handles or durable suspended stacks. Pending inputs are on the child run;
suspended is not success. Work assistant calls to its own bundled workflows retain
the original owning foreground and process/coordinator semantics. Capabilities remain those
of the approved server runtime; no new network, credentials or message grants.

The root turn captures the catalog's revisions and passes that same catalog down
all nested calls. Publishing during a call cannot silently switch a downstream
revision. Deletion still prevents new calls. Cycles are refused; maximum chain
length is 4 workflows and budget is 16 attempted child calls per root operation,
with the normal live-session limit and timeouts still applying. Cancellation
propagates to active children; there is no retry/replay. Draft authors can discover
contracts and test real workflow calls with the same host policy. These calls have
real effects; fixtures alone are not live integration verification. Outside serve this predicate requires an explicitly registered
run_workflow host capability. The Work MODEL's run_workflow tool is distinct from
DML's three-argument predicate.

## Workflows versus tools

A workflow is a recurring user task with a prescribed result, e.g. intake,
reporting or a review. Users can start it from the sidebar; the assistant can use
`run_workflow(name, inputs)`. A tool is a composable capability the ASSISTANT
chooses. Tools appear for discovery but cannot be run directly from the sidebar.
Do not export internal helpers, docs, schemas or all predicates indiscriminately.

`shell.tools` is NOT `tool/2`: the latter exposes a predicate to a nested agent
inside `task/N`, with a single last output and input types in its annotation.
A predicate may participate in both interfaces if needed, with one implementation.
Host capabilities are also accessible to DML through `exec/2`.
`host_tools: [show_image]` enables the Work image-display helper. To request the
host's bash tool directly for the Work assistant, use `host_tools: [bash]` (or
`[bash, show_image]`). Bash is supplied only when registered and allowed by the
host; its policy/approval wrapper and cancellation still apply. This does not
expose `execute`, authoring tools, or other registry entries. Bash is powerful:
use it only with trusted harnesses/users. `deepclause serve` registers bash by
default; `--no-tools` disables it. DML `exec(bash(...), R)` needs a registered
bash capability, but does not require declaring bash to the assistant.

## Workflow-only shell

```prolog
workflow(_{name:"Uppercase",goal:"uppercase",
           inputs:[_{name:"Text",type:string}],
           outputs:[_{name:"Upper",type:string}]}).
uppercase(Text, Upper) :- string_upper(Text, Upper).
```

Exactly one literal `workflow/1` declaration derives a workflow-only runtime shell
when no explicit `shell/1` exists. General SDK hosts may still use an explicit
workflow shell; isolated serve authors instead expose only the declaration,
implementation/private helpers and supporting assets. They cannot redefine the
Agent shell, `agent_main`, `bp_*`/`dc_*`, qualified heads or expansion hooks, execute
arbitrary directives, or replace host-pinned `use_harness` dependencies. A bundled
source needs reviewed per-workflow ownership provenance; old flattened harnesses
are not copied into editors. See `docs/SERVE_WORKFLOWS.md` for migration.

There is no assistant loop. A manual start executes exactly the selected workflow
with validated inputs and no intervening assistant call, for BOTH shell kinds.
Outputs are named typed values; no solution/unbound output/cancel/suspend is not
success. Active Work conversations are pinned to their program/script snapshot;
refresh opens a new one instead of mixing an old shell with new code.
Interactive workflows must run through foreground form/input handlers. Browser
scratch `execute` workers and worker-hosted processes do not support forms.
Test pure validation/headless paths separately from actual foreground form submits.

## Agent hooks (Work contract 2)

For per-message routing or explicit application state, keep `kind: agent` and add
hooks. All hooks have signature `Hook(Context, StateIn, StateOut, Decision)`:

```prolog
initialize(_, _, state{turns: 0}, continue) :-
    system("Be concise and factual.").
handle_message(Context, State0, state{turns: N}, Decision) :-
    get_dict(turns, State0, Previous), N is Previous + 1,
    get_dict(message, Context, Text),
    ( Text == "ping" -> Decision = reply("pong")
    ; user("Harness context: turn number {N}."), Decision = continue
    ).
shell(_{kind: agent, system: "Helpful assistant", host_tools: [], tools: [],
    workflows: [], welcome: "Ask a question, or say ping.",
    hooks: _{on_start: "initialize", on_message: "handle_message"}}).
```

`on_start` runs once, lazily before the first user message, starting from `state{}`.
It must return `continue`. `on_message` returns `continue` (default assistant),
`reply(Text)` (publish directly, no outer assistant call), or `reject(Reason)`.
Context contains version 1, event, session_id, turn, and message (message hook only).
State must be bounded ground data: tagged dicts/lists/atoms/strings/finite numbers,
with safe integers, maximum depth 32 and maximum serialized size 64 KiB.

The original user message is already in effective memory. `system/1`, `user/1`,
and memory-bearing tasks update that context for the next outer model call.
They do not fabricate visible human turns. `get_memory/1` reads the current hook
view; provider/tool groups appear as opaque text projections, not writable native
blobs. `clear_memory` rebuilds editable context, never host policy. Isolated
prompts and fresh-memory scopes do not leak scratch changes.

Hook failure/cancellation discards staged memory/state, with no assistant fallback.
Rejection commits state but discards staged messages. Hooks execute once, use the
same policy and shared model budget, and have a 30-second wall-clock bound. Side
effects cannot be rolled back. Return the decision normally: do not use answer,
suspend, or an input loop. Internal streams/output are technical activity, not the
final reply. Initialization/state/context persist on restore; interrupted/failed
initialization is not replayed. Steering is not yet supported with hooks.

Manual workflows still execute directly, and `run_workflow` remains available to
the normal assistant. Develop, worker-internal work and title/compaction calls do
not invoke owner hooks; an explicit agent_post delivery does. Only `on_start` and `on_message` are implemented; other keys fail
validation. No agent_main entry is required.

## Work-agent inbox (Work contract 3)

Opt in with `inbox: _{sources:[process]}` on an agent shell. Optional max_pending
(1..32) and max_auto_turns (1..10) lower the host caps. The owning foreground calls
`agent_self(Agent)` and explicitly passes that reference into a child goal.
`agent_post(Agent, message{text:Text, data:payload{...}}, MessageId)` queues a new
agent input; data/key are optional. Acceptance waits for the durable queue write,
not for an answer. References are not pids or persistable state; a child cannot
acquire the parent's reference implicitly. Stale/cross-session references fail.

The existing on_message context has source=user or source=process (atoms). Process
inputs also include message_id, authenticated sender pid/name, and data. Continue,
reply and reject keep their meanings. Process-only consume commits state/memory
without an outer model call or assistant reply. Human consume is invalid. The
input stays visibly labelled as background data, not a human submission or policy.
No hooks are required: absent on_message, the normal assistant handles the input.

FIFO deliveries wait until the active operation ends; they do not interrupt or
recursively invoke hooks. Defaults: 32 queued/running, 16 KiB each, 32 posts/minute,
10 autonomous turns between human messages/resumes, and at most 10 model calls
per background turn. Limits/failure pause delivery; no silent retries. Posting
errors are explicit. Optional key strings deduplicate recent identical posts by
sender pid. Host policy can disable/tighten the inbox without granting tools.

With serve, background execution/replies continue without a browser. Pure-browser
execution cannot continue after page closure. Restore holds pending inputs and
marks running inputs interrupted; it never restarts processes or replays effects.
User messages or explicit resume release held data. Input/approval waits for a
human. Closing a tab is not closing a session. Consult the shipped
sdk-examples/subagent-inbox.dml for a complete generic launch/result pattern.

## Custom conversation

A custom DML `input/1` + `chat/1` loop is for a required protocol or per-turn
state, e.g. staged intake that validates each stage before advancing. Merely
asking for a conversational agent or changing its persona does not require it.
For a turn-based Work agent, use the inbox above for process results, not next/1.
Use `next/1` only for an intentionally custom foreground conversation protocol.
Such loops must run in foreground with an input host, not inside scratch execute.
See `examples` section `custom-intake` for a minimal custom staged protocol.

## Authoring and validation

Define the shell together with the predicates it exposes in one transaction.
Validate goal names/arities, unique tool/workflow names, input/output types and
bound output values. Keep the shell small and its descriptions specific.
A shell change refreshes Work; an already-running process still has its old
harness snapshot. Do not assume a live process updates with edits.
