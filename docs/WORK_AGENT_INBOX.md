# Work-agent inboxes

A Work conversation can receive explicitly posted process results and run another
agent turn without another human submission. This is opt-in and requires Work
contract **3**. It does not require `agent_main/0` or a suspended input loop.

```prolog
shell(_{kind:agent, system:"Coordinate background work.", host_tools:[],
    tools:[], workflows:[], inbox:_{sources:[process]},
    hooks:_{on_message:"intake"}}).

start(Task, Pid) :- agent_self(Main), spawn(worker(Main, Task), Pid).
worker(Main, Task) :-
    with_tools([], prompt("Complete this task: {Task}", string(Result))),
    agent_post(Main, message{text:Result, data:result{task:Task}}, _Id).

intake(Context, State, State, continue).
```

For a complete assistant-callable launch tool, explicit result handling and scoped
worker limits, see `sdk-examples/subagent-inbox.dml`. From this checkout:

```sh
deepclause serve sdk-examples/subagent-inbox.dml
```

Ask it to run one or several self-contained subagent tasks. Workers have no host
or browsing tools. The selected model/credentials/provider concurrency still come
from the host. Their results are summarized with a tool-free prompt; the result
path cannot launch more workers. The example does not claim external verification.

## Language and context

- `agent_self(Agent)` obtains an owning foreground Work-agent reference. Pass it
  explicitly to a child. A child cannot obtain it implicitly with agent_self.
- `agent_post(Agent, Message, MessageId)` accepts a data dictionary with a nonempty
  `text` string, optional `data` dictionary, and optional `key` string. It returns
  after the queue checkpoint succeeds, not after the assistant replies. Do not
  wait for a reply as part of posting: the parent may be waiting for the child.
- Data is finite, depth-limited JSON-compatible DML data; dict tags may be
  anonymous. Variables, executable compounds, cycles and capabilities are not
  message data. Reference terms are not persistable hook application state.
- References are incarnation-scoped `agent_ref/1` capabilities, not process pids,
  user-supplied session IDs or global names. Cross-session/stale references fail.
  `send/2` and process mailboxes retain their existing meanings.

`on_message/4` receives `source: user` or `source: process` (atoms), `message`
(text), and, for process deliveries, `message_id`, `sender` (pid/name data), and
`data`. Provenance comes from the process broker, not a sender-supplied field.
The first dispatched input initializes on_start once; viewing history does not.

Normal continue/reply/reject decisions apply. Process-only `consume` commits
state/effective memory but makes no outer model call and publishes no assistant
reply. It still records the input. Using consume for human input is an error.
Incoming process text/payload is staged once as an explicitly labelled user-role
data envelope, never a system instruction or fabricated tool response. Hooks can
use the existing system/user/get_memory bridge; host policy stays protected.

## Dispatch, limits and controls

One session lock serializes human operations and inbox deliveries. Posting while
a turn/tool/input/approval is active queues the message; it never steers or
recursively invokes the agent. FIFO applies to accepted process messages. Human
requests retain the existing busy behavior. Manual workflow runs do not become
conversation input unless a delegated process explicitly posts a result.

Defaults/hard caps: 32 pending/running deliveries, 16 KiB per message, depth 32,
32 new messages per minute and 10 autonomous turns between human requests or
explicit resumes. A background turn gets at most 10 model calls (or the smaller
configured turn budget). Existing execution/provider/process limits also apply.
The shell may lower max_pending/max_auto_turns; host agentInboxPolicy can disable
or tighten them further. A full queue, bad data, rate rejection or failed durable
write is an explicit post error. Sending again is not an automatic runtime retry.

Failure/cancellation pauses draining. The failed/interrupted delivery is terminal;
resume processes later pending messages, not that delivery again. Quota exhaustion
also pauses. A new human message or explicit resume resets the autonomous-turn
counter, not the one-minute acceptance rate. Pause stops subsequent draining; it
does not cancel an already active response. Stop/cancel still controls that turn.
Human input/approval never auto-approves while the browser is absent.

Serve shows a background-labelled message, normal response, inbox status and
pause/resume buttons. Per-browser read counts mark unread background messages.
Authenticated control: POST `/api/sessions/{id}/inbox` with
`{"action":"pause"}` or `{"action":"resume"}` on a live session.
There is deliberately no public arbitrary-session posting endpoint.

## Host API and lifetime

`HarnessReplOptions` accepts `agentInboxPolicy`, an optional `agentInboxStore`,
`onAgentInboxEvent`, and `onAgentInboxReady`. Without a ready callback the SDK
pumps accepted inputs when idle and emits asynchronous events to the event sink.
History remains the durable presentation source; hosts should wire that sink to
their live UI. With a ready callback the host owns scheduling: drain one input
using `session.processAgentInbox({signal})`. Additional session methods are
`agentInboxStatus`, `pauseAgentInbox`, `resumeAgentInbox`, and
`cancelAgentInboxTurn`. Ready callbacks are notifications, not delivery receipts.

Serve uses its existing server-owned operations, deadlines, cancellation and
journal, so tab closure or SSE disconnection has no effect. The CLI Work REPL
also owns scheduling: TUI, plain readline and piped-input loops wake while idle
and render `Background · <sender>` plus the normal response. Deliveries wait for
foreground turns, forms and pickers; human input entered during a background turn
is queued, not steered or discarded. Foreground agents with hooks or inboxes likewise
queue subsequent human messages rather than attempting unsupported steering.
Unsent editor text survives delivery and
explicit background input prompts. TUI Escape cancels the active background turn;
Ctrl-C exits. History/usage still come from the same SDK turn, with no duplicate
transcript or synthetic human submission.

Browser-only embeddings still require a live page/worker; an always-on host is
required after page closure. The CLI likewise cannot execute after its process
exits (or after piped stdin reaches EOF). Restored pending messages remain paused
until ordinary human input or an explicit SDK resume; opening the REPL does not
replay or restart them.

## Persistence and recovery

The SDK requires history or an explicit durable store for an enabled inbox. Its
bounded `agent-inbox.json` checkpoint lives beside harness/session history; queue
writes are serialized independently of conversation snapshots. Messages/statuses
also enter the normal event journal (SDK event tracing must be enabled when the
SDK owns that journal; serve owns its own JSONL journal).

Acceptance follows a successful write; claiming follows another write, before
hook/model dispatch. No exactly-once external-effect guarantee is made. A lost
acknowledgement may mean the message was accepted. An optional sender-pid-scoped
key deduplicates identical retransmissions while its entry is retained; changing
the payload under the same key is an error. Terminal retention is bounded (128
recent entries, up to 160 records including active messages), not permanent global
idempotency. Native storage uses temporary-file/rename commits; power-loss and
browser virtual-filesystem durability follow the host filesystem's guarantees.

On restoration, running messages become interrupted and are never replayed;
pending messages remain held until a new user message or explicit resume. A
missing, corrupt or incompatible required inbox fails closed. Restoring history does not
restart workers, services, approvals, forms, or execution stacks. References are
always replaced on a new runtime incarnation. Closing disables posting/draining
and stops processes; an explicit later continuation can inspect/handle saved
pending data. Merely visiting a saved conversation never starts execution.
