# Serve a Work harness over HTTP

`deepclause serve` hosts **one validated Work harness**, with multiple independent
server-owned conversations and a bundled web interface. The client reuses the
DeepClause web project's warm-grey/teal theme, logo, Work navigation and fonts;
it adds responsive navigation/process drawers and safe Markdown/code rendering. It never exposes Develop,
arbitrary goals, compilation, or a remote file editor.

## Quick start

Build from source once (`npm run build`), then:

```bash
deepclause serve writing.dml
# From this checkout: node dist/cli/index.js serve writing.dml
```

Open the printed URL, including its `#token=…` fragment. The client moves the token
into tab-local session storage and removes the fragment. The fragment is not sent
in HTTP requests. Treat the printed URL as a secret.

The default model backend is pi: existing model selection, credentials and model
catalog are reused; the server does not request keys or change provider environment
variables. Explicit `--model` and `--thinking` overrides are available. Environment
provider credentials can be used with `--backend env --model openai:gpt-4o`.
Pure workflows need no credentials with `--backend env`.

A minimal example:

```prolog
uppercase(Text, Upper) :- string_upper(Text, Upper).

shell(_{
    kind: agent,
    system: "You are a concise writing assistant.",
    welcome: "Ask about writing, or choose Uppercase.",
    host_tools: [],
    tools: [],
    workflows: [_{name: "Uppercase", goal: "uppercase",
                  inputs: [_{name: "Text", type: string}],
                  outputs: [_{name: "Upper", type: string}]}]
}).
```

Use `kind: workflow` for workflows without a chat assistant. An `agent_main` entry
is not required. Missing or invalid `shell/1` fails startup; helpers are never
implicitly exported. See [Work mode](./WORK_MODE.md) for types and semantics.

## Configuration and workspace

```bash
deepclause serve writing.dml --workspace ./project --port 8080
deepclause serve --harness writing --workspace ./project
```

The harness file must be a `.dml` file inside the workspace. `--harness` selects a
committed slot in `.pi/deepclause/repl`; if the harness exists elsewhere, pass its
DML file explicitly. Serve does not inspect or initialize the standalone CLI's
legacy `.deepclause` directory.

Runtime defaults are read from `.pi/deepclause/config.json` through the shared
Work policy resolver (`repl.gasLimit`, `maxModelCalls`, `maxDepth`,
`providerConcurrency`, `compaction`). No configuration file is created/overwritten.

New serve state defaults to:

```text
.pi/deepclause/serve/
  server.lock
  events.jsonl
  diagrams/<artifact-id>.json      # bounded SVG/Mermaid artifacts
  sessions/<session-id>/
    session.json
    processes.json
    trace.json                    # when captured
    trace-<process-id>.json        # when captured
    history/                      # SDK-owned snapshots and history
```

`--state-dir` changes the root, which must remain inside the workspace. State
paths cannot be symlinked. New directories/files are created with private
permissions. A missing state-local `.gitignore` is seeded to ignore runtime data. Existing user documentation and DML files are not overwritten.
Each runtime has a distinct SDK history root, avoiding shared history/HEAD writers.
The main server is the sole event-journal/process-registry writer.

Startup captures a pinned deployment snapshot. Every new session starts from that
snapshot, not from another conversation's mutated facts. Source edits do not
change the deployment; restart serve to deploy them. Linked-script changes are
rejected by SDK checks rather than silently combined with old source.

## Sessions and processes

The browser supports session selection, new conversations and renaming. Each
session owns a root worker, its conversation, foreground operation, input/forms
and background process host.

- Switching sessions or disconnecting the browser does **not** stop execution.
- Foreground operations are serialized per session; different sessions can run
  concurrently. Manual workflow starts call the exact named entry without an
  assistant decision.
- Stop foreground cancels that operation. Stopping a selected process respects
  existing process links. Closing a session explicitly stops all its processes.
- Sessions with services are never silently expired. Default maximum: 8 live
  sessions. Close sessions explicitly to release slots.
- Provider concurrency is bounded across sessions (default 4). Each SDK process
  host also has its existing live-process/mailbox limits.
- Default foreground wall-clock limit: 10 minutes (`--operation-timeout <ms>`).
  Work gas defaults to 1,000,000; gas is not a universal native-call time limit.
- An operation that cannot acknowledge cancellation within 2 seconds triggers
  root-worker termination. That session is marked interrupted; other sessions
  continue. Host calls are brokered by the server so cancellation can reach them.
- Node's existing L2 worker hosts a session's processes together. If stopping one
  requires hard termination, the whole session and sibling processes are marked
  interrupted. The UI warns about this rather than claiming process-local hard
  preemption.

The process panel shows states, activity, registered aliases, mailbox depth and
usage. Select a process for logs, follow-tail, saved log pages, and its trace.
Logs continue to be collected when the process/session is not selected.

### Restart-ready, not automatic restart

Each process has a stable logical ID and an attempt ID separate from its PID.
Before its body runs, the host awaits atomic persistence of a launch definition:
goal/options/snapshot, deployment identity, effective model, capability names and
limits. Failed registration prevents execution. Explicit Stop persists
`desiredState: stopped` before cancellation.

This version deliberately has **no Restart action or automatic recovery**. Old
sessions remain visible as read-only history after server restart; no background
process is silently recreated. A future restart can execute a saved definition
as a fresh attempt, subject to current policy and dependency checks. It is not
checkpoint/resume, and may repeat side effects. There is no exactly-once guarantee.

Live DML suspension has an explicit Resume action; merely viewing history never
executes a continuation. Forms/handles/mailboxes are not restored from event logs.

## Traces and diagrams

Root and process traces come from actual SDK MI/tool traces, not inferred logs.
The SDK caps its internal trace store at 50,000 entries; HTTP captures expose at
most 10,000 entries and report partial/truncated status. The process host retains
traces for up to 50 completed children; serve also saves captures at process/turn
completion where available. If a busy engine cannot answer, return the last saved
capture with an explicit stale/partial note, or report unavailable. Trace contents
can include sensitive arguments/results.

Diagram buttons are available for declared workflows/tools. Generation makes an
explicit model call on a separate pinned, capability-free runtime, with usage
reported to the requesting session. Results are cached by deployment/entry/mode
for this server lifetime. One generation at a time is allowed, with cancellation.
Artifacts are stored separately from the journal (maximum 4 MiB), so replay
contains references rather than large SVG payloads. The UI displays SVG as an
image and offers Mermaid source. These are model-generated
explanations, not exact execution traces. No executable HTML miniapp bridge exists.

The UI renders sanitized Markdown with the same marked/DOMPurify stack as
DeepClause web. Code fences remain code; HTML applications, scripts, remote media
embeds and the `dc.call`/workspace bridges are never enabled. File
inputs are existing workspace-relative files, with real-path/symlink containment
checks for manual workflows and assistant-declared tools. Upload/download and
filesystem browsing are not part of this version.

## Event journal

The JSONL file contains the same versioned envelope as the SSE feed:

```json
{"v":1,"seq":42,"time":"2026-11-19T10:00:00Z","sessionId":"s_…","processId":"p_…","attemptId":"a_…","kind":"process_event","payload":{"type":"output","content":"Checked sources"}}
```

Events are broadcast immediately and buffered in a memory ring capped at 2,000
events and 8 MiB. Disk appends are serialized, batched every 250 ms, 200 events or
256 KiB, and flushed at turn end
and graceful shutdown. No per-event fsync: abrupt crashes/power loss can lose the
unflushed tail. The journal is not a transactional execution log.

At startup the file is scanned to recover sequence numbers and the recent buffer.
Malformed/incomplete records are diagnosed and skipped, and an incomplete final
line is terminated before appending. Writes that fail produce a persistence warning;
execution continues. Lost batches are not silently represented as durable.

Sensitive credential-shaped fields and the bearer token are redacted before
memory, broadcast and disk. Add text patterns with repeatable `--redact <regex>`.
This is not a guarantee of automatic secret detection. The executable process
registry/SDK snapshots are private recovery metadata, not redacted launch code.

Clients reconnect with a sequence cursor. Memory covers normal reconnects; JSONL
history supplies bounded older pages. A cursor gap requests snapshot/history
refresh. Large traces are separate captures; large strings are truncated in events.
The browser retains recent events and offers paged saved process logs.

No indexes, database, log rotation or automatic retention deletion are added.
Archive state while the server is stopped. Preserve sequence continuity if retaining
an active journal; archive the entire state directory for a clean deployment.
The ownership lock prevents two servers sharing a state directory. After a crash,
verify the recorded PID is not serving before manually removing `server.lock`.

## HTTP API

API requests require `Authorization: Bearer <token>`. JSON action requests require
`Content-Type: application/json`; maximum body size is 256 KiB. No query-string
authentication or permissive CORS is supported.

| Method/path | Purpose |
|---|---|
| `GET /api/harness` | Public Work interface, model/capabilities and persistence health |
| `GET /api/sessions` | Live and archived sessions |
| `POST /api/sessions` | New session (`{ "title": "…" }`, or `{}`) |
| `GET/PATCH/DELETE /api/sessions/:id` | Inspect, rename, explicitly close |
| `POST /api/sessions/:id/operations` | Start chat/workflow/resume; returns 202 and operation ID |
| `POST /api/sessions/:id/cancel` | Cancel the identified current operation |
| `POST /api/sessions/:id/inputs/:inputId` | Answer/cancel pending input |
| `POST /api/sessions/:id/forms/:formId` | Submit action, revision and values |
| `GET /api/sessions/:id/processes` | Current process table |
| `GET /api/sessions/:id/processes/:processId/logs` | Saved log events |
| `POST /api/sessions/:id/processes/:processId/stop` | Explicit process stop (`{}`) |
| `GET /api/sessions/:id/trace` | Root trace capture |
| `GET /api/sessions/:id/processes/:processId/trace` | Process trace capture |
| `POST /api/sessions/:id/diagrams` | Generate/cache declared entry diagram |
| `POST /api/sessions/:id/diagrams/:jobId/cancel` | Cancel generation (`{}`) |
| `GET /api/diagrams/:artifactId` | Read a saved diagram artifact |
| `GET /api/events?after=N` | Authenticated multiplexed SSE |
| `GET /api/events/history?after=N&limit=500` | JSONL replay; optional sessionId/processId filters |

Workflow body:

```json
{"kind":"workflow","name":"Uppercase","inputs":{"Text":"hello"}}
```

Chat body: `{"kind":"chat","text":"Help me write…"}`.
Resume body: `{"kind":"resume"}`.
Cancel body: `{"operationId":"…"}`.
Workflow success is determined by `workflow_result.result`, not merely an ended
stream. Do not automatically retry operations after network errors: effects may
already have happened.

## Security and public exposure

This is for a **trusted operator, trusted harness and trusted users** sharing one
principal. A bearer token is not tenant isolation. Sessions have independent runtime
state, but share workspace files. Concurrent filesystem side effects require
harness-level coordination. No distributed writer leases are implemented.

**Bash is enabled by default in serve.** Existing DML `exec(bash(...), Result)`
and background processes can use it without another flag. To expose bash directly
to the Work assistant, declare `host_tools: [bash]` in `shell/1`. Both declaration
and host registration are required; undeclared tools are not exposed to the model.
The original host tool/approval wrapper, cancellation signal and SDK tool policy
are preserved. This does not expose arbitrary DML/authoring tools.

```bash
deepclause serve writing.dml --no-tools               # disable host capabilities
deepclause serve writing.dml --tools bash             # explicit selection
deepclause serve writing.dml --sandbox --require-sandbox
```

Only the supported `bash` capability is registered. The sidebar reports whether
it is available to DML only, to the assistant as well, or disabled by the host.
Without a sandbox, bash executes as your user account. Only serve trusted harnesses
to trusted users; use `--no-tools` when shell access is not needed.

Work mode and worker isolation are not a security sandbox. `--require-sandbox`
fails if the effective shell boundary is unavailable. Native/workspace operations
remain subject to the SDK's existing boundaries and operator grants.

Default bind is loopback with a generated token. Explicit tokens must contain at
least 24 non-whitespace characters. Non-loopback requires an explicit secret and
expected public origin:

```bash
export DC_SERVE_TOKEN='a-long-random-secret-at-least-24-characters'
deepclause serve writing.dml --host 0.0.0.0 \
  --public-url https://work.example.com --token-env DC_SERVE_TOKEN
```

### Binding to a specific address or LAN

`--host` and `--port` control the listening socket independently of the expected
browser origin. Defaults: `--host 127.0.0.1 --port 8080`.

```bash
# Another local port:
deepclause serve writing.dml --host 127.0.0.1 --port 9090
# IPv6 loopback:
deepclause serve writing.dml --host ::1 --port 9090

# All IPv4 interfaces; replace the example LAN IP with this machine's address:
export DC_SERVE_TOKEN="$(openssl rand -hex 32)"
deepclause serve writing.dml --host 0.0.0.0 --port 9090 \
  --public-url http://192.168.1.50:9090 --token-env DC_SERVE_TOKEN
```

Use a specific interface IP instead of `0.0.0.0` to bind only that interface.
Open the printed public URL; `0.0.0.0` is a bind address, not a browser destination.
Non-loopback bindings still require an explicit token and public origin to prevent
accidental unauthenticated exposure/DNS rebinding. Plain HTTP exposes the token to
the network: use it only on a trusted LAN, or use HTTPS via a reverse proxy.
The CLI prints the actual listening address/port separately from the public URL.

Use a TLS reverse proxy that preserves the public Host, disables buffering for
SSE, and allows long-lived event responses. Host/Origin checks are exact. No provider
credentials are sent to the browser; no login or arbitrary RPC endpoint exists.

## Development checks

```bash
npm run test:serve          # builds worker/assets, then focused tests
npm run smoke:serve         # Node >=22 + Google Chrome; CHROME overrides binary
npm test
npm run check:runtime
```

The SDK package includes UI assets and workers. No sibling web checkout, browser
WASM/Pyodide installation or frontend development server is needed at runtime.
