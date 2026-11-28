# Live workflows, schedules and workspace files

Every workflow row has **Run**, **Diagram**, **Edit**, and a confirmed **Delete** control. Catalog diagrams use the selected immutable revision, not the startup harness. Editing a bundled workflow opens/reuses an isolated Develop copy with only its own declaration, implementation/private helpers, and captured linked assets. Shared policy/helpers are immutable imported dependencies, not editable harness code. Unmigrated flattened deployments keep Run/Diagram/Delete but disable Edit with a provenance explanation. It does not mutate the pinned deployment or publish until you commit. Copies receive distinct names to avoid replacing bundled entries.

## Harness interface

The interface is named **DeepClause Harness**. The sidebar has a New agent pill, normal Agents, and workflows. Each workflow has one persistent author conversation. Edit opens/reopens that same conversation; there is no author list, and workflow authors are not mixed into the normal Agent list. Unpublished workflows still have a workflow row. The author UI has Workflow settings (initially the name), not Agent settings/close/delete actions. Workflow deletion belongs to the workflow row.

Starting or reopening an author shows a loading modal with a spinner while the runtime and conversation load. It closes on readiness or error; failed creation keeps the entered name/ID so it can be retried. This is startup feedback, not a new authoring mode or execution approval.

Selecting an author opens a desktop split view: conversation alongside editable DML. Code refreshes after commits, with a bounded line-based Changes view. Unsaved local edits are preserved when the Agent changes code; load the latest version explicitly before saving a conflict. Draft diagram buttons use the idle author's own snapshot and isolated linked assets, not the startup program. On a narrow screen, Code/Conversation switches between the two panes.

**History** inspects published source and diffs. Restore uses an expected-head check, replaces code and captured linked assets in that same author session, and publishes a new validated revision while preserving its conversation. It requires an idle author, asks before discarding local edits, and does not rewind active execution or undo other workspace file writes/external effects. Asset restoration itself performs file writes; failures are reported rather than silently undoing those writes. It is not automatic rollback of an application's data.

Workflow executions appear in the right-hand **Runs** pane alongside the Processes tab: a status/filter table, inputs/results/downloads, stop controls and access to the full saved run. Starting a workflow does not replace the current Agent conversation.

Deletion removes a live workflow's catalog entry and all its author sessions, disables linked schedules, and removes inactive schedule definitions. Startup workflows can also be durably removed from the chooser and future Agent tool catalogs without rewriting the pinned source file. Existing accepted runs and their results retain private immutable code/assets; deletion is not cancellation or a rewrite of running code. Deletion tombstones block late author commits and resurrection after restart. Published history cannot reactivate a deleted ID; create a new workflow instead.

Serve has four user-facing objects: **Agents**, **Workflows**, **Schedules**, and
**Runs**. Agents retain their normal conversation/model/tools/history. Work Agents
execute capabilities; separate Develop Agents author named workflows. Session IDs
and `/api/sessions` remain stable internal/transport names.

## Agent creation, settings and deletion

A fresh Agent deployment starts with one idle **Example Agent** using the normal
harness plus editable additional instructions. Seeding makes no model calls or
executions, leaves incoming messages disabled, and does not repeat on restart when
Agents already exist. Saved Agents remain saved until explicitly reopened.
Deleting the example does not silently recreate it.

**New Agent** opens a name/instructions form. The optional additional system
prompt is appended to the existing harness policy/persona, not substituted for it.
It cannot grant new tools, networking or approvals. **Agent settings** edits the
name and additional instructions later; instruction changes require an idle Agent
and take effect on its next turn. Saved Agent settings can be edited without
reopening or executing it.

Enable **Allow incoming messages** independently in each receiving Agent's
creation/settings form (`allowMessages:true` in the API). Multiple Agents can be
enabled at once. There is no workspace default or per-run recipient grant. DML
explicitly addresses the destination by its exact unique name or stable session
ID; the host checks the receiving flag for every send. Turning it off blocks new
deliveries without recalling already accepted messages. Saved flags can be edited
without execution, but closed/saved recipients need an explicit reopen first.
This flag controls cross-Agent/workflow delivery, not separately delegated
`agent_post/3` notifications from the Agent's own jobs. DML cannot set the flag.

The separate trash button **permanently deletes** live or saved Agents after
confirmation. It stops their runtime/managed work, removes their private
conversation, inbox, history, traces and draft directory, and physically purges
their session records from the shared event journal. It revokes delivery and
pauses schedules whose legacy address alias targets that Agent. Interrupted deletion resumes
on startup; content-free ID tombstones prevent resurrection. A workspace that has
deleted Agents does not automatically create a new blank Agent on restart.

**Close** remains a separate action that retains history for explicit reopening.
Permanent Agent deletion does not delete published workflows, other Agents'
copies of previously received information, shared diagram references, or ordinary
workspace artifacts. It cannot erase external provider records or backups.

## Create, test, commit — no restart

1. Choose **Workflows → Create**, supply a name and a lowercase ID.
2. Describe the procedure to the Develop Agent. Its prompt guides it to discuss
   inputs/defaults, reusable workflows, steps, evidence, outputs, effects,
   capability gaps and tests with you before implementing. Agree the plan in the
   normal conversation—no separate modes or approval controls. The initial draft
   is an echo template, not an inferred implementation.
3. The Agent uses existing REPL `begin_turn`, `define`, `delete`, `write_file`,
   `execute`, `end_turn` and `rollback` tools. Built-in `reference` provides DML
   contracts. There is no Markdown compiler.
4. A successful commit validates exactly one literal `workflow/1` declaration and its owned code, snapshots supporting files
   and atomically switches the workflow's active revision. The chooser updates
   immediately. **Code & versions** offers direct source editing with expected-hash
   checks and read-only inspection of published versions, including each version's
   linked files with a lazy bounded text preview (files are shown as published,
   never edited in place).
5. **Test draft** invokes a declared typed entry against scratch code, without
   publishing it. **Run workflow** executes a selected committed revision.

Author ordinary workflow DML, for example (the host supplies the runtime shell):

```prolog
workflow(_{name:"Summarize",goal:"summarize",
           inputs:[_{name:"Text",type:string}],
           outputs:[_{name:"Summary",type:string}]}).
summarize(Text,Summary) :-
    prompt("Summarize the supplied text faithfully: {Text}",string(Summary)).
```

### Capabilities, inputs and reusable workflows

`reference(topic:"tools")` reports actual draft tools/schemas separately from
published-run capabilities. The author model's tools are separate again. Drafts
inherit the server's configured tools, sandbox, networking and app-preview policy.
Bash is available without a sandbox when the server enables it; `--no-tools` still
removes Bash. Commands, network calls, messages and composed workflow calls are
real. Existing receive permissions and new-Agent approvals still apply. Private
draft downloads remain local presentation. The network flag is not a host firewall
for unsandboxed execution; AgentVM network access follows the server setting.

Input/output fields retain `description`. Inputs are required unless a typed
`default` is declared (e.g. `default:""` for an optional Date); `required:false`
requires a default. Omission uses the default, explicit empty strings remain
strings, null is invalid, and false/zero are real inputs. Forms and schedules
show descriptions/defaults, and tool schemas have the same required/default rules.
All declared inputs still occupy predicate arguments. Outputs must always bind.

Authors can inspect `reference(topic:"workflows")` for existing bundled/published
names, typed contracts and root-turn revision pins, then compose instead of copying:

```prolog
reuse(Text, Summary) :-
    run_workflow("Summarize", _{'Text':Text}, R),
    ( get_dict(ok,R,true) ->
        get_dict(outputs,R,O), get_dict('Summary',O,Summary)
    ; throw(error(workflow_failed(R),reuse/2))
    ).
```

Use names/keys actually present in the catalog; the example requires Summarize
above to be published. `run_workflow/3` is a serve host capability, not a generic
Prolog module import. Same-module predicates remain ordinary calls. Calls launch
ordinary workflow execution sessions with normal typed validation, captured assets,
file-input snapshots and cancellation. The root operation pins the available
catalog and propagates it transitively, so publishing during a run cannot change
a nested target. New root runs capture the then-current catalog; this is not a
permanent dependency pin stored at publication. Deletions still block new calls.
Cycles are refused; at most four workflows in a chain and sixteen child-run
attempts per root operation, within the normal live-session limits/timeouts.
No retries/replay, implicit permissions or shared conversation memory are added.
Child runtimes close on return, stopping their background processes. Compose
completed outputs, not detached job/process handles or durable suspended stacks.
Interactive child inputs are available on that child's run; suspended is not
success. Existing Work assistant calls to its own bundled workflows retain their
original owning foreground, forms and process/coordinator ownership.
Calls require an active execution operation, not an idle background process. Child
runs appear in Runs with their own events, outputs and usage. Draft tests can call
these real workflows as well, with the same bounded calls and permissions. Discuss
external effects before testing; fixtures alone do not verify a live integration. Tool-free prompt/llm cannot
search; fresh retrieval needs actual permitted tools/network and bounded, dated,
URL-backed evidence, never a silent model-knowledge substitute. The authoring
reference includes short retrieval, script, typed-stage, file and clock recipes.

### Ownership and migration

The editor never flattens the Agent shell or other workflows into a draft. Source
validation rejects `shell`, `agent_main`, reserved `bp_*`/`dc_*` definitions,
qualified heads, expansion hooks and unapproved directives **before loading or
executing those directives**. Dependencies are host-pinned `use_harness` modules;
the author cannot install or replace them. A bundled workflow's policy guard
retains its original policy name even if the copy is renamed. Supporting-file
edits affect only the isolated draft and subsequent immutable publications.

The blueprint assembler emits `harness.workflows.json`, linking each separately
owned `skills/<name>/workflow.dml` and its assets to the deployment's captured
hashes. Serve verifies and captures that reviewed provenance at startup. It does
not infer ownership from arbitrary Prolog call graphs. Use one workflow per source
package for independent editing. A standalone workflow-only `workflow/1` file can
serve as its own ownership unit. Legacy flattened deployments, published drafts,
and saved authors remain readable/runnable where previously supported, but cannot
be edited or restored into an isolated author until explicitly migrated from
reviewed sources. Existing history is not silently rewritten or discarded.

Each Develop Agent has its own draft source workspace inside private serve state.
It does not replace the deployment or another Agent's harness. Execution inherits
the server's host tools and sandbox/network policy, including on explicit reopen.
There is no draft-only Bash restriction or extra execution mode/toggle. Commands
run with the draft directory as cwd; the Test form copies selected workspace file
inputs there. These are real tests: shell commands, network calls, Agent messages
and composed workflow calls may have external effects and consume model usage.
Without a server sandbox, commands run as the host user and can affect files
outside the draft directory. With AgentVM, the draft is its mounted workspace and
network follows the server flag. Private draft file downloads are shown locally,
not published as links into private serve state. Transactions undo DML edits,
**not external effects or supporting-file writes**; do not mistake a separate
source directory for OS isolation. Begin the transaction before editing linked files:
`end_turn` versions their content changes even when no DML clause changed.

Linked UTF-8 support files must be declared by `script_file/2`. All support files,
including imports/resources used by scripts, must be linked. On commit the host
captures their contents and relocates their literal `script_file/2` declarations
to the immutable revision's asset tree. Scripts should use the working directory
for workspace inputs, rather than derive the workspace from `__file__` parents.
Bundle limits: 1 MiB DML, 64 assets, 8 MiB total asset text. The direct source
editor uses the normal 256 KiB JSON request limit. Publication validation runs in
a temporary workspace containing only the captured assets, without executing an
entry. Linked assets require a state directory inside the workspace.

Each run pins code and assets. Publishing never executes an entry, retries work,
changes a running job, or replaces an Agent's private facts/context/hooks. Work
Agents adopt the current named workflow tool catalog only between turns; tool
invocations from an already-started turn retain its catalog revision. Static
startup-deployment capabilities remain pinned; editing their source files still
requires an explicit deployment change. No arbitrary Prolog dispatcher is exposed.

Each author has existing REPL transaction/version history. Published workflow
versions also record the author Agent and its REPL version. A failed publication
keeps the old active revision and reports that a local authoring version was
saved but activation failed. A host-owned serial publication queue and expected
base revision prevent concurrent authors from overwriting each other. Reopening
an existing workflow reuses/reopens its one author conversation, preserving its
history and draft. Only a workflow with no author yet gets a new conversation from
the published bundle. Saved Develop Agents can be explicitly continued; reopening
history alone never executes authoring or tests.

## Schedules

Choose a workflow, supply its typed inputs, then **Schedule instead**. Review and
explicitly enable a one-off ISO timestamp (with timezone/offset), an interval
(60 seconds to one year), or a five-field cron expression with an IANA timezone.
The default budget is ten runs; configurable range is 1..10,000. Croner computes
occurrences; DeepClause owns execution, budgets, cancellation and persistence.

- A schedule pins its selected revision and input bindings.
- No overlapping runs; busy occurrences are recorded as skipped, not queued.
- An occurrence claim is durably recorded **before** execution is requested.
- No automatic retries or catch-up. Failure pauses the schedule.
- Unexpected forms/human input pause future scheduling; open the run to answer or
  cancel it. Normal operation deadlines remain in force.
- Schedules run while the host is alive even if no browser is connected.
- Host restart restores definitions **paused**. Running claims are interrupted,
  never replayed. Resume is explicit and considers future occurrences only.
- Published updates do not silently alter schedules. Pause and finish the current
  run, then **Update to vN**, review inputs and explicitly resume. Updating retains
  the remaining run budget. Delete/recreate to change timing or grant a new budget.
- Static deployment schedules pin its hash and fail closed if it changes.

Scheduled and Agent-invoked workflow runtimes are bounded executions and are
closed after returning their result, stopping any unjoined child processes. Join
workers before returning if their results are required. Manual runs remain live
until explicitly closed, preserving the existing background-process behavior.

## Workflow-to-Agent delivery

A workflow can use this host-backed primitive:

```prolog
agent_send(existing("Example Agent"), message{text:Summary,data:_{report:ReportPath}}, Receipt).
agent_send(existing(AgentId), message{text:Summary}, Receipt).
agent_send(new(_{title:"Report review"}), message{text:Summary}, Receipt).
```

Existing names/IDs may address any live Work Agent that has opted into incoming
messages. Duplicate names are rejected; IDs survive renames. A workflow can send
to several enabled Agents without a recipient picker or grant on its
run. Work Agent DML tools can use the same primitive. Old code hardcoding a deleted
`TestAgent` must be updated to a real name/ID; it is never silently redirected.

### Recipient discovery and best-effort broadcast

```prolog
agent_recipients(Agents).
agent_broadcast(message{text:"The updated report is ready."}, Report).
```

`agent_recipients/1` returns minimal `{id,name,status}` data for live opted-in Work
Agents. Busy Agents are eligible to queue data; authors, runs, closed/deleted and
receive-disabled Agents are excluded. Authenticated clients can use
`GET /api/agents/recipients` (`{agents:[...]}`). This is a snapshot, not a permission
grant, reservation or automatic reopen.

`agent_broadcast/2` snapshots those recipients, excludes a sending Agent itself,
and rechecks each delivery independently, with at most two in flight. It returns
`{status:"completed",accepted,failed,skipped,results:[...]}`. Accepted results
contain `agent`, `name`, `status:"accepted"` and a durable `message` ID; failed
results contain an independent `reason`. One full inbox, revocation or closed
recipient does not abort later deliveries. Cancellation skips remaining attempts;
already accepted messages are not recalled. The ordinary 16-deliveries/operation
budget is shared with `agent_send`; recipients beyond the budget are reported
individually, not silently retried. An empty audience returns zero counts.

Discovery/broadcast cannot change receiving flags, create recipients, wait for
replies or enlarge tool/network/approval permissions. Draft discovery and messages
use this same live audience, acceptance checks, operation budget and cancellation;
draft sends and broadcasts are real deliveries, not previews. The
`agentBroadcast` capability identifies hosts with these primitives.

For compatibility, the API's optional run/schedule `recipient` field is only an
address alias for `agent_send(recipient,...)`, never a default or permission
grant. Agent-invoked workflows can use that alias to address their caller, but the
caller must still opt in. Explicit API `allowNewAgents:true` is still required
for `new(...)`, which creates one receive-enabled Work Agent reused within the
run. On workflow-only hosts it uses a restricted result-reviewing template.
Saved Agents reopen explicitly; no messages or effects are replayed.

Receipts are data dicts with `status:"accepted"`, `agent` and `message`. Acceptance
means the recipient inbox checkpoint succeeded, **not** that the Agent replied.
Delivery is asynchronous behind the recipient's current turn/forms. Messages
carry host-authenticated workflow/run/revision/schedule or sending-Agent/operation
provenance, not fake human messages or process IDs. Work hook `Context.source` is
`workflow` or `agent` respectively. Existing
`agent_post/3` delegated-process references and opt-in process inbox policy are
unchanged. Workflow delivery cannot activate Develop authoring or enlarge tools,
credentials, network permissions or approvals.

Bounds: 16 sends/operation, one newly-created recipient/run, 16 KiB/message, existing
32-message/rate and ten-autonomous-turn inbox bounds, plus live-Agent/runtime
quotas. No implicit reply wait, retries, replay or exactly-once external-effect
claim. An acknowledged message is durable; a lost response does not justify
retrying an effect. A failed delivery may leave a newly-created empty recipient;
it never reports successful delivery. `agentInboxPolicy.enabled:false` disables
workflow delivery as well as process delivery.

## Files: browser, picker and downloads

The header **Files** button opens a read-only workspace browser. It is hidden
until explicitly opened: no eager directory scans. Browse directories, filter the
current page, inspect a bounded plain-text preview, or download a file. The
browser is separate from input dialogs, so choosing a file does not discard form
values. File inputs have **Choose from workspace** and **Upload file** controls;
the DML value remains a workspace-relative string.

Uploads stream into `.pi/deepclause/uploads/<generated-id>/<safe-filename>` without
overwriting files. Limits: 25 MiB/file, one file/request, three concurrent uploads,
128 retained upload directories/workspace. Remove unused uploads explicitly with
your normal workspace tools. Failed uploads are removed. Uploading never activates
code. Serve-launched workflow file inputs are copied at launch into
`.pi/deepclause/artifacts/inputs/<id>/`; a run records original/selected paths,
byte sizes and hashes. The aggregate snapshot limit is 128 MiB. Scheduled workspace
bindings are re-read for each occurrence; retained uploads reuse their contents.
CLI/direct SDK file-input semantics are unchanged.

Produce download ribbons using any of:

```prolog
output(file("reports/summary.csv")).
exec(download_file(path:"reports/summary.csv"), FileInfo).
```

Work Agents have the host's read-only `download_file` presentation tool. They can
also write a relative Markdown link, such as
`[Download summary](reports/summary.csv)`. Typed workflow `file` outputs get
ribbons automatically. DML child-process output links are forwarded to the owning
Agent. Ribbons show file icons, a label/path and size when known. They contain file
references, not embedded contents; download access is checked again at click time.
Ordinary workspace links point to the file's current contents, not an immutable
historical copy. Use uniquely named artifacts when preserving earlier reports.

All file endpoints require the same bearer authentication and Host/Origin checks
as other serve APIs. Tokens are never put into download URLs. The UI fetches with
an Authorization header and offers a local Blob download. Responses force
`application/octet-stream`, attachment disposition, no-sniff and restrictive CSP;
HTML is never executed on the Work origin. Previews are escaped text, not HTML.
Private serve/history/auth files, common credential locations, traversal and
symlinks are rejected consistently. This is application policy, **not OS
containment** against another local process or unrestricted Bash. Downloads are
bounded to 128 MiB; previews to 64 KiB; directory pages to 200 (10,000-entry scan
limit). File snapshots and artifact links are records/files, not recovery of
suspended execution.

## HTTP additions

All control endpoints require bearer authentication. JSON retains its 256 KiB
limit; only the upload endpoint accepts multipart form data.

| Method/path | Purpose |
|---|---|
| `POST /api/sessions` | Create Agent: `{title,additionalSystemPrompt,allowMessages}` |
| `PATCH /api/sessions/{id}` | Edit name/additive instructions/incoming-message flag |
| `DELETE /api/sessions/{id}?purge=true` | Permanently delete an Agent and its private records |
| `DELETE /api/sessions/{id}` | Close runtime but retain history |
| `GET /api/workflows` | Static and live typed workflow catalog |
| `POST /api/workflows` | Create/open Develop Agent: `{id,name}` |
| `POST /api/workflows/{id}/edit` | Open an existing workflow's author |
| `GET /api/workflows/{id}/versions[/{revision}]` | Published version metadata/source plus linked files (path, size, sha256) |
| `GET /api/workflows/{id}/versions/{revision}/asset?path=…` | Read-only bounded preview of one linked file as captured in that version |
| `GET/PUT /api/sessions/{id}/source` | Develop source; PUT requires `expectedHash` |
| `POST /api/sessions/{id}/test` | Test draft: `{name,inputs}` |
| `POST /api/workflows/{name}/runs` | Run, optionally pinning `{workflowId,revision,recipient,allowNewAgents}` |
| `GET/POST /api/schedules` | List/create a bounded schedule |
| `PATCH /api/schedules/{id}` | Explicit pause/resume or paused revision/input update |
| `DELETE /api/schedules/{id}` | Delete an inactive schedule |
| `GET /api/files?path=…&offset=…` | Bounded directory listing |
| `GET /api/files/preview?path=…` | Bounded text preview |
| `GET /api/files/content?path=…` | Attachment download |
| `POST /api/files/uploads` | Streaming single-file upload |

Active revisions and linked assets live in private
`.pi/deepclause/serve/workflows/`; schedule definitions in `schedules.json`.
Author histories remain under their Agent's existing serve directory. Existing
user source/documentation is never silently overwritten.
