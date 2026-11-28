# Search-led multi-agent research

Run from the SDK checkout/workspace root:

```sh
deepclause serve sdk-examples/deep-research.dml
```

Then simply ask a research question, for example:

> Research the evidence for grid-scale batteries improving electricity reliability.
> Compare benefits, limitations, counterevidence and current research gaps.

No source packet, file selection, or research mode is required. StartResearch takes
only `question`. Native Python 3 runs **through bash**, using an argv list; no
Python tool is called or probed. Serve must allow its normal bash capability
(`--no-tools` deliberately prevents execution). Models use the host's configured
model/credentials and never receive generic shell tools.

## Plan, then search

A typed planning prompt chooses concrete provider/query pairs from this fixed
catalog, divided into three complementary workstreams:

| Provider ID | Use | Interface/limitations |
|---|---|---|
| `duckduckgo` | General web leads | HTML snippets; best-effort, automation may be challenged. |
| `bing` | General web leads | RSS search snippets; not a guaranteed search API; relevance varies. |
| `crossref` | Scholarly literature | Public API: publication metadata and abstracts when available. |
| `europepmc` | Biomedical/life-sciences literature | Public API: metadata and available abstracts. |
| `github` | Software/projects | Unauthenticated repository search, not code search; rate-limited. |
| `hackernews` | Technology discussion | Algolia story search; discussion/opinion, not authoritative evidence. |

No API keys are needed by these adapters. This does not guarantee availability,
accuracy or permission to bypass provider restrictions. The helper records HTTP
errors, rate limits, empty responses and anti-bot challenges; it does not solve
CAPTCHAs, rotate proxies or silently fabricate fallback results. Do not include
confidential material in queries sent to public services.

The planner normally picks 2–3 searches per workstream. If it proposes more,
the helper validates up to twelve candidates per workstream, then retains at most
three, preferring provider diversity and preserving their original order. The
original proposal and all skipped queries are saved; budget adjustments appear
in review context and report limitations rather than aborting the run. Invalid
providers/queries are still rejected, including candidates beyond the budget.
Three DML workers run their batches concurrently, each executing its own searches
sequentially. The initial budget is **at most nine searches**; a skeptic can
request **one follow-up workstream with at most two new searches**. Each search
retains up to three results. Duplicate provider/query pairs are rejected, and at
most two initial queries may target GitHub. Model prompts are not allowed to
supply endpoints, commands, credentials or executable code.

## Investigation and report

After searching, each worker produces typed findings with actual result IDs and
verbatim supporting passages. The skeptic checks relevance, source dependence,
contradictions and gaps. After the optional follow-up, synthesis proposes claims
and an isolated citation-review prompt accepts/rejects them. Deterministic code
rejects invented IDs, non-verbatim passages and citations to nonexistent evidence.
The report renders only accepted claims, plus uncertainty and review notes.

**Evidence here is search snippets, API abstracts and metadata. The helper does
not fetch arbitrary result pages, full papers or repository code.** A metadata
record supports metadata claims, not scientific conclusions. Matching a quotation
and model citation review establish traceability, not truth. Multiple agents,
URLs, or provider hits are not automatically independent corroboration.

Empty/failed searches are visible. Usable remaining evidence can produce a
partial report; no supported evidence produces an explicit failure instead of a
knowledge-only answer disguised as searched research.

## Background operation and artifacts

The lead offers StartResearch, ResearchStatus, ReadResearchReport and CancelResearch.
One research supervisor is active per conversation. It returns immediately, while
three investigators, the skeptic, synthesis and review run in the background.
Progress is in process activity/logs. One compact inbox notification supplies the
report path and summary; large evidence never goes through the 16 KiB inbox.
ReadResearchReport supplies a bounded 16,000-character preview on request.

Artifacts live under `.pi/deepclause/research/dr_<random-id>/`:

- `run.json`, `plan-proposal.json`, `plan.json`: question, original proposal,
  bounded APIs/queries and explicit budget adjustments.
- `search-investigator-*.json`, optional `search-follow-up.json`: query, provider,
  status, timestamps, result counts, errors and retained source text/provenance.
- `investigator-*.json`, optional `follow-up.json`: findings and rejected evidence.
- `sources.json`, `evidence.json`, `critique.json`, `draft.json`, `audit.json`.
- `report.md`: accepted findings, citations, executed searches and limitations.
- `cancel.json`, where applicable.

Workers own separate search/evidence files; the supervisor consolidates them.
Writes use temporary-file/rename commits, not a transactional database. Existing
symlinks and path traversal are rejected; this is not hostile-tenant isolation.
Sources retain at most 2,000 characters per hit, with a maximum of 36 source
records and 512 KiB per artifact. Result URLs are citation metadata only. Network
requests and redirects are restricted to fixed HTTPS provider origins; no general
URL-fetch capability is exposed.

## Bounds and failure semantics

The supervisor has an eight-minute timeout. Host model-call/provider/process
policies still apply; this is not a fixed token/dollar budget. Peak background
processes are the supervisor, one unlinked observer, and three linked workers.
Cancellation records a marker and stops the supervisor/linked investigators.
Reports and searches already obtained remain available.

Host/provider crashes can bypass Prolog catch and stop linked processes. The
observer reports abnormal termination without restarting anything. A failed inbox
post does not overwrite a completed report. Search batches record intent before
network requests and are never automatically replayed after interruption; saved
completed batches can be read without sending searches again.

Browser closure is safe while serve stays alive. Session/server closure stops the
runtime. Restoration recovers saved data, not processes, suspended execution or
external requests. Status inspection never restarts research.

## Tests

`tests/deep-research.test.ts` uses actual bash/Python/L2 processes with deterministic
model responses and HTTP-boundary fixtures. It exercises all six real provider
parsers, query-plan validation, six-search parallel execution and optional extra
searches, provenance/citation rejection, partial results, hard failures,
cancellation, anti-bot failures, interrupted-batch no-replay, and bash-only execution.
Fixtures are injected only into temporary test copies; there is no production
packet/offline mode. Live provider probes are separate and provider failures are
reported honestly; no paid live-model quality evaluation is implied.
