# Work-agent inbox implementation plan

## Contract

Opt-in `shell/1` agent declaration: `inbox: _{sources:[process]}`. Add
`agent_self(Agent)` (owning foreground only) and `agent_post(Agent, Message, Id)`.
Message is a bounded data dictionary with `text`, optional `data` and optional
`key` (sender-scoped deduplication). References are opaque, incarnation-scoped
`agent_ref/1` capabilities passed explicitly to children, never restored handles.
No cross-conversation addressing. Existing process send/receive stays unchanged.

Messages enter the existing on_message/4 pipeline with source, sender, data and
message_id. Human messages get source=user. Background payload is untrusted data,
never system policy or a synthetic tool result. Add process-only `consume`:
commit state/effective memory, but do not call the outer model or publish a reply.
Inbox-only agents use the same lossless memory bridge even without declared hooks.

## Ownership and dispatch

Implement the queue, codec and serial turn dispatch in the SDK. Background input
never steers or recursively invokes an active turn. SDK hosts may drain through
`processAgentInbox`; a wake callback lets serve schedule ordinary server-owned
operations, with its existing cancellation/deadline/approval/usage machinery.
Without a host dispatcher the SDK drains when idle and publishes session events
through a callback. Human operations retain their existing busy behavior.

Serve does not depend on SSE clients. Root workers proxy child posts through the
existing capability broker. Foreground self-reference acquisition does not grant
children implicit access: children must receive the reference as a goal argument.
Update Work and worker protocols so stale hosts reject incompatible builds.

## Persistence and failure semantics

Use a bounded atomic queue snapshot beside SDK history (no database); actual
messages/statuses/responses also enter normal JSONL session history and the serve
journal. Acknowledge a post only after its queue write succeeds. Serialize queue
mutations independently of turn snapshot writes. A claim is written before hook
or model dispatch. Interruption/failure/cancellation is terminal for that delivery;
never automatically retry external effects. Deduplicate optional keys, not model
execution, and make no exactly-once side-effect claim.

On restore, running deliveries become interrupted; pending deliveries are held
until explicit user activity/resume. No process or service recovery. References
change on every runtime incarnation. Closing stops dispatch and processes.
Browser disconnect does nothing. Browser-only execution still requires the page;
headless operation requires serve or another always-on SDK host.

## Limits and presentation

Conservative caps: 32 pending messages, 16 KiB per message, 32 accepted messages
per minute, 10 autonomous turns between human messages; host policy can disable
or tighten limits. Preserve bounded deduplication/status history. Refuse full,
closed, unauthorized, invalid and over-rate posts explicitly. Pause on autonomous
budget exhaustion/failure rather than spinning. Surface queue status and process
provenance in history/UI. Stop cancels a current turn, not an approval grant.

## Work items

1. Contract parsing/rendering/validation, process primitives and broker transport.
2. Bounded persistent SDK inbox and hook/context/consume integration.
3. Serve wake/dispatch, truthful background transcript and queue status controls.
4. Generic subagent harness: declared typed launch tool, isolated bounded workers,
   explicit post-back, on_message processing and no custom conversation loop.
5. Tests: isolated sessions, L1/L2 transport, no-browser HTTP delivery, FIFO/busy,
   failed writes, malformed payloads, stale references, bounds, deduplication,
   consume, restore without replay, cancellation and regression suite/build.

Implementation preserves all pre-existing uncommitted hook/judge/runtime work.
No push or release is part of this task.

## Implemented status

All five work items are implemented locally. Work contract is 3, SDK process-worker
protocol is 4, and serve-worker protocol is 3. The complete generic harness is
`sdk-examples/subagent-inbox.dml`; usage and recovery semantics are documented in
[WORK_AGENT_INBOX.md](./WORK_AGENT_INBOX.md).

Validation includes actual L2 worker provenance/delegation, FIFO and isolated
sessions, bounded autonomous model calls (including unlimited-human-budget hosts),
fault-injected acceptance/claim/final checkpoints, idle recovery without replay,
server restart with held data, and the example's real typed launch-tool path.
Chrome smoke unloads the UI, waits for headless delivery, then verifies persisted
background provenance, unread-on-scroll behavior and pause/resume controls. Native
metadata/snapshot commits use temporary-file/rename; filesystem durability caveats
and lack of exactly-once effects are explicit.

Final validation: SDK build/runtime identity and package inclusion passed; SDK
regression suite **138 files passed, 2 skipped; 1,213 tests passed, 1 expected
failure, 26 skipped**. Focused inbox/hook suites passed **37 tests**. Sibling web
production build and **26 files / 113 tests** passed without working-tree changes.
The Chrome serve smoke passed with the UI actually unloaded during delivery.
