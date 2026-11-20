# Work HTTP server — first-version implementation plan

Branch: `feat/serve-work-http`. Existing uncommitted judge/runtime edits are outside
this change and must be preserved. No release, push, or provider configuration changes.

## Accepted scope

One explicitly selected, validated Work harness per server; pinned deployment;
multiple independently worker-hosted sessions; asynchronous foreground operations;
server-owned background processes; JSON action API and authenticated multiplexed
SSE feed; bundled lightweight web UI with session switching, workflows/chat,
forms/input, process table/logs, execution traces and model-generated diagrams.
A single-writer batched JSONL journal supplements a bounded memory buffer.
Stable managed-process/attempt identities and durable launch metadata prepare for
future restart. Actual restart, automatic retries, and boot-time process recovery
are deferred. Work is not a sandbox or a multi-tenant authorization system.

All new workspace state lives under `.pi/deepclause/serve/` by default. Do not
read/create `.deepclause/`. Existing SDK history APIs receive an explicit state
root. Serve does not invoke compilation, expose Develop/raw goals, or silently
change models/credentials. The UI ships with the SDK, with no sibling checkout or
frontend development server required at runtime.

## Implementation steps

1. **Server foundations** — typed protocol, single-writer JSONL journal with
   redaction, batching, bounded replay, recovery diagnostics and atomic JSON
   metadata. Authentication, Host/Origin checks, bounded HTTP bodies and sessions.
2. **Work runtime host** — root worker per session, backend/tool configuration
   without terminal UI, immutable startup snapshot, session lifecycle,
   foreground serialization, cancellation and bounded hard-stop fallback.
3. **Observability and process identity** — event sink and process snapshots/logs;
   read-only traces including process trace retrieval; diagrams with accounting
   and cache; durable process registration before execution, fresh attempt IDs.
4. **HTTP API and CLI** — `deepclause serve <file>` and `--harness`, action routes,
   status/history/events, forms/input, process stop/trace and diagram requests.
   Disconnects do not cancel execution. Explicit session/server teardown does.
5. **Bundled UI** — small dependency-free Work-only client using the existing web
   app's layout and SDK form semantics as references. Sessions/activity badges,
   workflow inputs/chat, transcript, forms/input, process/log panel, trace viewer,
   safe diagram display, reconnect/history, token handling. No arbitrary HTML
   execution, miniapp bridge, authoring, filesystem browser, or provider login.
6. **Validation and documentation** — unit and real worker/HTTP integration tests,
   browser smoke where available, typecheck/build/full tests, usage/security and
   limitations documentation. Record actual results and unresolved limits below.

## Validation checklist

- Pure manual workflow makes zero assistant calls; invalid/missing shell fails
  startup; typed inputs and truthful outcomes use SDK codecs.
- Multiple sessions switch without cancellation or state mixing. Processes/logs
  continue without a browser; per-session stop/disposal cannot stop another session.
- JSON/SSE auth, traversal/symlink/Host/Origin/body-limit checks, bounded replay,
  partial journal recovery and persistence-failure diagnostics.
- Forms/input cancellation/ownership/revision checks; explicit resume only.
- Root/process traces are real traces (capture/missing/partial stated honestly).
  Diagrams are explicit model calls, safely rendered and cached by snapshot.
- Process launch metadata precedes execution; stable logical IDs and per-attempt
  logs survive journal viewing; no automatic process restart after server restart.
- No `.deepclause/` artifacts; no compilation; user files not silently overwritten.
- SDK npm build includes web assets; CLI is usable without the sibling web repo.

## Execution record

Completed on `feat/serve-work-http`.

Implemented the CLI, worker-isolated Work host, authenticated JSON/SSE API,
independent sessions, background process panel/logs, forms/input, trace retrieval,
separate diagram artifacts/cache, batched JSONL replay/recovery, and bundled UI.
Process registration is awaited before execution; the durable registry captures
logical/attempt identity, source/snapshot, model/provider, capabilities and limits.
Archived session views recover registry metadata but never restart execution.
Usage, configuration, API, security and operational limits are in `docs/SERVE.md`.

Validation completed:

- `npm run test:serve`: build and **17 tests passed** across four files. Includes
  real workers/HTTP, CLI startup without credentials/legacy initialization, typed
  results, forms/revisions, independent sessions, model cancellation/usage, SSE
  replay/disconnect, pinned source, limits, auth/Host/Origin/body checks, symlink
  rejection, and read-only restart/registry recovery.
- Explicit native-loop cancellation test: **passed**, requiring the uncooperative
  root to become interrupted while HTTP and a second session remain responsive.
- `npm run smoke:serve`: **passed** against real headless Google Chrome and the
  built server/workers: workflow, process/logs, root/process traces, SVG diagram,
  and multiple sessions. No frontend test dependency was added.
- `npm test`: **134 files passed, 2 skipped; 1,140 tests passed, 1 expected fail,
  26 skipped** (1,167 total).
- `npm run check:runtime`, TypeScript/build and `git diff --check`: **passed**.
- `npm pack --dry-run`: **passed**; confirmed CLI/root worker, static UI assets
  and serve usage documentation are included.
- Clean committed-source archive (without the user's unrelated working-tree
  edits): **build and all 17 serve tests passed** independently.

Intentional first-version limits: trusted shared principal/workspace (not tenant
isolation); explicit capabilities only; archived sessions read-only; no process
restart/retry/boot recovery; no upload/editor/HTML bridge; bounded trace capture;
no journal indexing/rotation/per-event fsync. A stale ownership lock requires
operator verification/removal after a crash. Hard process preemption can interrupt
its session siblings and is disclosed. Existing unrelated judge/runtime changes
were preserved; no provider keys, release or push were performed.

## Follow-up: web branding, host tools and bind options

Addressed the requested UI/runtime refinements:

- Copied the actual `deepclause-web` core/Work CSS, logo/mark, Manrope and IBM Plex
  Mono fonts (with licenses), and reused its icon geometry. Serve-specific styling
  adds a full-height conversation, responsive sidebar/process drawers, session
  activity, richer workflow results, safe Markdown/code blocks, styled dialogs,
  draft preservation, and accessible controls. No browser runtime/HTML bridge was
  copied. Markdown uses marked + DOMPurify with a narrow typography allowlist.
- Bash is now registered by default in serve for DML and child processes.
  `host_tools: [bash]` additionally requests it for the Work assistant. Registration,
  declaration and SDK tool policy are all required; the original execution/approval
  wrapper receives the call signal, and policy revocation is checked at invocation.
  `--no-tools` is the explicit opt-out; `--tools bash` remains available.
- Confirmed/documented `--host`/`--port`, improved CLI help/listening diagnostics,
  and tested a distinct bound IP with public-origin validation. Non-loopback
  authentication/origin requirements are deliberately preserved.

Validation: **21 serve tests**, **13 focused Work tests**, and the expanded real
Chrome smoke passed (branding/assets, streamed Markdown without duplication or
executable HTML, workflows, processes/logs, root/process traces, diagrams, sessions,
and desktop/mobile navigation). Desktop/mobile screenshots were visually inspected.
Full suite: **1,145 passed, 1 expected fail, 26 skipped** across **134 passing files
and 2 skipped files**. Build, runtime identity, package contents and whitespace
checks passed; packaged assets include fonts, branding, CSS, browser ESM and licenses.
Existing unrelated working-tree edits remain outside this follow-up.
