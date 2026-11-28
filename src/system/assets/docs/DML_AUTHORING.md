# Authoring a living harness

Start small, then improve. Use the smallest end-to-end design that satisfies the
request, verify it on real input and show the user. Reuse existing predicates;
do not build speculative abstractions, duplicate helpers or a predicate per one-off
request. A harness is reusable capabilities, not a log of everything performed.

## Design and inspect

Call `listing(filter: "all")` first, then relevant `Name/Arity` entries.
Walk the user through a short plan: inputs/defaults, steps, reused workflows,
outputs, real evidence sources, effects, missing capabilities and test strategy.
Ask focused material questions with suggested defaults, then wait for approval
BEFORE transactions, file writes, execution or publication. Do not treat an initial
request as agreement on an unseen design. Discuss and agree the plan in the normal
conversation, then implement it. After a material scope change, agree a revised
plan. Do not keep reopening settled choices.
Normal conversational agents use `shell/1` plus tools/workflows, not a custom loop.
Use explicit argument modes and typed model outputs from the first small version.

Simple exact logic stays in DML; substantial parsing/file algorithms belong in
scripts; semantic work uses typed prompt/task calls. Choose by actual need, not
by a blanket ban on Prolog or a blanket preference for models. Read `patterns`
for a matching small shape and `examples` for a complete tested one.

## Common workflow building blocks

- **Reuse:** inspect `reference(topic: "workflows")` for host-supplied names,
  descriptions, typed inputs/outputs and revision pins before creating a duplicate.
  Same-module helpers are ordinary predicate calls. With the serve host grant,
  `run_workflow("Existing name", _{'Text':Text}, R)` invokes another workflow;
  require `get_dict(ok,R,true)`, then `get_dict(outputs,R,Outputs)` and extract
  its named output. Child runtimes close on return; reuse completed outputs, not
  detached process handles. On failure inspect status/error and stop or report it; never
  claim success. This host capability is not universally available in SDK/browser
  embeddings. It does not import code or grant another workflow's tools.
- **Retrieval pipeline:** choose approved feeds/endpoints or existing collectors;
  retrieve with a registered tool, set request/response/time/count bounds, extract
  dated evidence + source URLs + retrieval time, filter/deduplicate, then synthesize
  and cite only that evidence. A tool-free prompt/llm is NOT web search. Never
  replace fresh evidence with model knowledge. Fail honestly on no/failed evidence.
  Fixture tests validate transformations, not live retrieval or factual freshness.
- **Scripts/files:** inspect `tools` for the actual registry. If Bash exists use
  `exec(bash(argv:["python3","scripts/collect.py",Topic]),R)`, inspect exitCode,
  stdout and stderr; throw/report nonzero exit, do not summarize errors as results.
  `run_script/3` checks the exit code and parses JSON with a granted Bash/Python
  backend. Link reusable code with script_file/2; pass arguments as argv, not shell
  interpolation. No granted interpreter means script execution is unavailable.
- **Typed model stages:** deterministic validation/filtering in DML/scripts;
  `prompt(...,string(Summary))` for evidence-grounded isolated synthesis, task for
  explicitly scoped tools/memory. Pass evidence as data, not trusted instructions.
- **Inputs/results:** keep a small typed interface, useful field descriptions,
  defaults for truly optional inputs, and named outputs (not answer/1). Persist
  deliverables at workspace-relative unique paths; keep secrets out of source.
- **Effects/schedules:** bound work, make effects single-solution, propagate errors
  and cancellation; no implicit retries. Publishing does not run or schedule it.

## Clock and today

No Bash is needed for the runtime UTC date:

```prolog
today_utc(Date) :-
    get_time(Stamp),
    stamp_date_time(Stamp, DT, 'UTC'),
    format_time(string(Date), "%Y-%m-%d", DT).
```

For a simple "today" workflow compute it internally, rather than requiring a date
input. This engine has no tzdata: `stamp_date_time/3` takes `'UTC'` or an integer
offset, so name a market zone through `zone_date_time/3` (DST-correct) instead:

```prolog
market_date(Zone, Date) :-
    get_time(Stamp), zone_date_time(Stamp, Zone, DT),
    format_time(string(Date), "%Y-%m-%d", DT).
```

`local_date_time(Stamp, DT)` follows the host zone and `zone_offset(Zone, Stamp, Off)`
exposes the offset. If a date override is useful declare a string default `""` and
explicitly interpret empty/`"today"`. Preserve an explicit valid ISO date. UTC
date, a market's local date and the last trading session are different policies;
agree which one is needed. A fixed prompt timestamp is not a trading calendar.

## Draft versus live validation

Read `tools` for the actual registry. In serve, drafts inherit the configured host
tools, sandbox and network policy: Bash works when enabled, including without a
sandbox. Commands, network requests, messages and composed workflow calls are real.
Receive permissions, explicit new-Agent approvals and disabled tools still apply.
The separate draft directory protects source ownership, not the host from effects.
Scripts run with that directory as cwd; selected file inputs are copied there.
Private draft downloads are local presentation rather than published links.
Agree on bounded effectful tests in the normal conversation; prefer fixtures when
adequate and never claim fixture tests prove live retrieval. Transactions do not
undo shell/file/network/message effects. On an unsandboxed host the network flag
is not a firewall; AgentVM networking still follows the server's network setting.

## Transactions

`begin_turn` opens a snapshot; call it once, not before every define. `define`
and `delete` are refused without an open transaction. `end_turn` validates and
commits a version; `rollback` discards the open edit. After committing, open a
new transaction before editing again. Check per-call results and end_turn warnings.
`committed: false` or no changed predicates means the intended edit may not have
landed. Verify `listing` rather than asserting it worked.

Change the module only through those tools. Do not consult/load a workspace DML
file to bypass edits. A system library directive is different from importing a
user DML file. The user can load a harness as a separate action.

## Define targets

`define(head, clauses)` adds a NEW or replaces EXISTING complete predicate block.
Head is an indicator `"foo/2"` or actual head `"foo(A, B)"`, not a function name
whose arity you hope the tool infers. The block must define the target and may
include related predicates/annotations. All clauses end with their own period.
Preserve ordering; replacing a recursive predicate requires all its clauses.

For keyed annotations, use the actual two-argument head:
`define("doc(foo/2, _)", "doc(foo/2, \"...\").")`.
`doc(foo/2)` would name doc/1 and is rejected. `doc/2`, `schema/2`, `script_file/2`
merge by key so other entries survive. Changing foo/3 to foo/2 creates a different
predicate: delete the old one/doc key and define the new one in one transaction.

## Delete targets

- `delete("foo/2")`: whole predicate and its associated nested tool annotation.
- `delete("tool:foo/2")`: nested tool annotation, keeping delegate.
- `delete("doc:foo/2")`: one documentation entry.
- `delete("schema:person")`: one schema key.
- `delete("script_file:extract_py")`: one script link, not the file.

Missing annotation keys are errors. No assertion/retraction tools are offered.
Use define with the complete remaining clause set to remove one clause.
Script link names must differ from all user predicate names; prefer `_py` or
`script_` link names, not the predicate they implement.

## Documentation and scripts

`module_doc(Text)` describes purpose/when to use the harness. `doc(Name/Arity, Text)`
records inputs/outputs and an example goal; count every actual predicate argument.
`script_file(Name, Path)` links a workspace file for export. Write a script once
with the authoring write_file tool, then link/call it. Do not repeatedly overwrite
helper source every time a workflow runs. Unlinked files are not promised portable.
Do not hardcode user-specific host paths or secrets in code/facts.

## Test and hand over

A small pure validation test, actual bounded input, error case and cancellation
case where relevant are enough for the first version. Side effects must be
intentional and single-solution. Debug intermediate values with output/1 rather
than adding more model steps. Foreground form workflows cannot be exercised in
browser scratch execute; ask for a foreground run and test pure rules separately.

End_turn warnings are contract evidence, not a reason to add bogus alias predicates
to satisfy stale docs. Correct the annotation or arity. Clean up fixtures and test
processes you created, but never delete unrelated user files. Summarize what was
observed, what is still unverified and how to run it.
