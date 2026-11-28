#!/usr/bin/env python3
"""Restricted research-example I/O, not a general browser or an execution service.

Search a fixed provider catalog; never execute model code or fetch arbitrary
result URLs. Run from the SDK checkout/workspace root. No input packets or keys.
"""
import datetime as dt
import hashlib
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
import sys
import tempfile
import urllib.parse
import urllib.request
import uuid
import xml.etree.ElementTree as ET

MAX_SOURCES = 36
MAX_TEXT = 2000
MAX_JSON = 512 * 1024
RUN_RE = re.compile(r"dr_[0-9a-f]{32}\Z")
SLOTS = {"investigator-1", "investigator-2", "investigator-3", "follow-up"}


def text(value, limit, name="text"):
    if not isinstance(value, str) or not value.strip() or len(value) > limit:
        raise ValueError(f"Invalid/bounded {name}")
    return value


def strings(value, count=16, limit=1500):
    if not isinstance(value, list) or len(value) > count:
        raise ValueError("Invalid bounded string list")
    return [text(item, limit) for item in value]


def decode(raw):
    if len(raw.encode("utf-8")) > MAX_JSON:
        raise ValueError("JSON input too large")
    return json.loads(raw)


def checked(path, root=None):
    root = (root or Path.cwd()).resolve()
    path = Path(path)
    if path.is_absolute() or ".." in path.parts:
        raise ValueError("Expected contained workspace-relative path")
    candidate = root
    for part in path.parts:
        candidate = candidate / part
        if candidate.is_symlink():
            raise ValueError("Symlinks are not accepted by this example")
    if not candidate.resolve().is_relative_to(root):
        raise ValueError("Path escapes workspace")
    return candidate


def folder(run):
    if not RUN_RE.fullmatch(run):
        raise ValueError("Invalid research run ID")
    return checked(Path(".pi/deepclause/research") / run)


def read(path):
    if path.is_symlink() or path.stat().st_size > MAX_JSON:
        raise ValueError("Unsafe or oversized artifact")
    return decode(path.read_text(encoding="utf-8"))


def write(path, value):
    # Each worker owns one file; only the supervisor writes consolidated state.
    checked(path.relative_to(Path.cwd().resolve()))
    path.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
    serialized = value if isinstance(value, str) else json.dumps(value, ensure_ascii=False, allow_nan=False) + "\n"
    if len(serialized.encode("utf-8")) > MAX_JSON:
        raise ValueError("Artifact exceeds 512 KiB limit")
    descriptor, temporary = tempfile.mkstemp(prefix=".research-", dir=path.parent)
    try:
        with os.fdopen(descriptor, "w", encoding="utf-8") as stream:
            stream.write(serialized)
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def now():
    return dt.datetime.now(dt.timezone.utc).isoformat()


PROVIDERS = {
    "duckduckgo": "General web search snippets via HTML; best-effort, may challenge/block automation.",
    "bing": "General web search snippets via RSS; best-effort, not a guaranteed API.",
    "crossref": "Scholarly publication metadata and abstracts when available; not full papers.",
    "europepmc": "Biomedical/life-sciences publications and available abstracts.",
    "github": "Public repository metadata; unauthenticated, tightly rate-limited; not code search.",
    "hackernews": "Technology discussions via Algolia; opinions/leads, not authoritative evidence.",
}
HOSTS = {"html.duckduckgo.com", "duckduckgo.com", "www.bing.com", "bing.com",
         "api.crossref.org", "www.ebi.ac.uk", "api.github.com", "hn.algolia.com"}


def allowed_url(url):
    parsed = urllib.parse.urlsplit(url)
    if parsed.scheme != "https" or parsed.netloc not in HOSTS:
        raise ValueError("Search endpoint/redirect outside fixed provider origins")


class SearchRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, request, fp, code, message, headers, newurl):
        allowed_url(newurl)
        return super().redirect_request(request, fp, code, message, headers, newurl)


def http_get(url):
    allowed_url(url)
    request = urllib.request.Request(url, headers={"User-Agent": "DeepClauseResearchExample/0.2", "Accept": "application/json, application/xml, text/html"})
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), SearchRedirect())
    with opener.open(request, timeout=12) as response:
        raw = response.read(1024 * 1024 + 1)
    if len(raw) > 1024 * 1024:
        raise ValueError("Search response too large")
    return raw.decode("utf-8", errors="replace")


class PlainText(HTMLParser):
    def __init__(self):
        super().__init__(); self.parts = []
    def handle_data(self, data):
        self.parts.append(data)


def plain(value):
    parser = PlainText(); parser.feed(str(value or ""))
    return " ".join(" ".join(parser.parts).split())


class DuckResults(HTMLParser):
    def __init__(self):
        super().__init__(); self.items = []; self.current = None; self.field = None; self.depth = 0
    def handle_starttag(self, tag, attributes):
        attrs = dict(attributes); classes = attrs.get("class", "").split()
        if "result__a" in classes:
            href = urllib.parse.urljoin("https://html.duckduckgo.com", attrs.get("href", ""))
            parsed = urllib.parse.urlsplit(href)
            if parsed.hostname in {"duckduckgo.com", "html.duckduckgo.com"}:
                href = urllib.parse.parse_qs(parsed.query).get("uddg", [href])[0]
            self.current = {"url": href, "title": "", "text": ""}; self.items.append(self.current)
            self.field = "title"; self.depth = 1
        elif "result__snippet" in classes and self.current is not None:
            self.field = "text"; self.depth = 1
        elif self.field and tag not in {"br", "img", "input", "meta", "link", "hr"}:
            self.depth += 1
    def handle_endtag(self, tag):
        if self.field:
            self.depth -= 1
            if self.depth <= 0: self.field = None
    def handle_data(self, data):
        if self.field and self.current is not None:
            self.current[self.field] += data


def search_provider(provider, query):
    if provider not in PROVIDERS:
        raise ValueError("Unknown search provider")
    query = text(query, 400, "search query")
    encode = urllib.parse.urlencode
    if provider == "duckduckgo":
        body = http_get("https://html.duckduckgo.com/html/?" + encode({"q": query}))
        if any(marker in body for marker in ["anomaly-modal", "challenge-form", "anomaly.js"]):
            raise ValueError("DuckDuckGo challenged automation; no bypass attempted")
        parser = DuckResults(); parser.feed(body)
        return [{**item, "content_kind": "search_snippet"} for item in parser.items[:3] if item["text"].strip()]
    if provider == "bing":
        body = http_get("https://www.bing.com/search?" + encode({"q": query, "format": "rss"}))
        if "<!DOCTYPE" in body.upper() or "<!ENTITY" in body.upper():
            raise ValueError("Unexpected XML declarations")
        root = ET.fromstring(body)
        return [{"title": item.findtext("title"), "url": item.findtext("link"), "text": plain(item.findtext("description")), "content_kind": "search_snippet"} for item in root.findall("./channel/item")[:3]]
    if provider == "crossref":
        data = json.loads(http_get("https://api.crossref.org/works?" + encode({"query": query, "rows": 3, "select": "DOI,title,URL,abstract,published"})))
        return [{"title": (item.get("title") or ["Untitled"])[0], "url": item.get("URL") or "https://doi.org/" + item["DOI"],
                 "text": plain(item.get("abstract")) or "Publication metadata only. Title: " + (item.get("title") or ["Untitled"])[0],
                 "date": str(item.get("published", {}).get("date-parts", "unknown")), "content_kind": "abstract" if item.get("abstract") else "publication_metadata"} for item in data.get("message", {}).get("items", [])[:3]]
    if provider == "europepmc":
        data = json.loads(http_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search?" + encode({"query": query, "format": "json", "pageSize": 3, "resultType": "core"})))
        return [{"title": item.get("title", "Untitled"), "url": "https://europepmc.org/article/" + str(item["source"]) + "/" + str(item["id"]),
                 "text": plain(item.get("abstractText")) or "Publication metadata only. Title: " + item.get("title", "Untitled"),
                 "date": item.get("firstPublicationDate", "unknown"), "content_kind": "abstract" if item.get("abstractText") else "publication_metadata"} for item in data.get("resultList", {}).get("result", [])[:3]]
    if provider == "github":
        data = json.loads(http_get("https://api.github.com/search/repositories?" + encode({"q": query, "per_page": 3})))
        if "items" not in data: raise ValueError("GitHub search error/rate limit")
        return [{"title": item["full_name"], "url": item["html_url"], "text": "Repository metadata: " + item["full_name"] + ". " + str(item.get("description") or "No description"), "content_kind": "repository_metadata", "date": item.get("updated_at", "unknown")} for item in data["items"][:3]]
    data = json.loads(http_get("https://hn.algolia.com/api/v1/search?" + encode({"query": query, "tags": "story", "hitsPerPage": 3})))
    return [{"title": item.get("title", "Untitled"), "url": "https://news.ycombinator.com/item?id=" + str(item["objectID"]),
             "text": "Discussion metadata: " + item.get("title", "Untitled") + ". " + plain(item.get("story_text")), "content_kind": "discussion_metadata", "date": item.get("created_at", "unknown")} for item in data.get("hits", [])[:3]]


def normalize_sources(items, provider):
    result = {}
    for item in items[:3]:
        url = text(item.get("url"), 2000, "citation URL")
        parsed = urllib.parse.urlsplit(url)
        if parsed.scheme not in {"https", "http"} or not parsed.netloc or parsed.username or parsed.password:
            raise ValueError("Invalid search result URL")
        excerpt = text(item.get("text"), 100000, "search text")[:MAX_TEXT]
        key = "S" + hashlib.sha256((url + "\n" + excerpt).encode()).hexdigest()[:12]
        result[key] = {"id": key, "title": text(item.get("title"), 2000, "title")[:300], "url": url, "text": excerpt,
                       "date": str(item.get("date", "unknown"))[:100], "kind": "unknown",
                       "provenance": provider, "content_kind": item.get("content_kind", "search_snippet"), "retrieved_at": now()}
    return list(result.values())


def ensure_active(directory):
    if (directory / "cancel.json").exists():
        raise ValueError("Research cancelled")


def validate_searches(value, maximum=3):
    if not isinstance(value, list) or not 1 <= len(value) <= maximum:
        raise ValueError(f"Expected 1..{maximum} searches")
    seen, result = set(), []
    for item in value:
        provider, query = item.get("provider"), text(item.get("query"), 400, "query")
        if provider not in PROVIDERS: raise ValueError("Unknown search provider")
        if (provider, query) in seen: raise ValueError("Duplicate planned search")
        seen.add((provider, query)); result.append({"provider": provider, "query": query})
    return result


def bound_searches(value, maximum):
    # Validate the whole proposal before selecting: unknown providers/invalid data
    # must not become acceptable merely because they fall beyond the budget.
    proposed = validate_searches(value, 12)
    first_by_provider = {}
    for index, item in enumerate(proposed):
        first_by_provider.setdefault(item["provider"], index)
    preferred = list(first_by_provider.values())
    preferred += [index for index in range(len(proposed)) if index not in preferred]
    selected = set(preferred[:maximum])
    return ([item for index, item in enumerate(proposed) if index in selected],
            [item for index, item in enumerate(proposed) if index not in selected])


def search_assignment(directory, run, slot):
    if slot not in SLOTS: raise ValueError("Unknown search slot")
    plan = read(directory / ("follow-up-plan.json" if slot == "follow-up" else "plan.json"))
    stream = plan if slot == "follow-up" else plan["workstreams"][int(slot[-1]) - 1]
    file = directory / ("search-" + slot + ".json")
    if file.exists():
        saved = read(file)
        if saved["state"] != "completed": raise ValueError("Interrupted search batch; no automatic retry")
    else:
        saved = {"state": "running", "question": stream["question"], "searches": [], "sources": []}
        write(file, saved)  # Record intent before external requests, never replay it.
        for search in stream["searches"]:
            ensure_active(directory)
            record = {**search, "at": now()}
            try:
                found = normalize_sources(search_provider(search["provider"], search["query"]), search["provider"])
                record.update(status="ok" if found else "empty", results=len(found))
                known = {source["id"] for source in saved["sources"]}
                saved["sources"] += [source for source in found if source["id"] not in known]
            except Exception as error:
                record.update(status="error", error=str(error)[:400])
            saved["searches"].append(record); write(file, saved)
        saved["state"] = "completed"; write(file, saved)
    if not saved["sources"]: raise ValueError("No usable search results; refusing invented evidence")
    return {"context": json.dumps({"brief": read(directory / "run.json")["question"], "question": saved["question"], "sources": saved["sources"], "searches": saved["searches"]}, ensure_ascii=False)}


def context(directory):
    manifest = read(directory / "run.json")
    sources_by_id, warnings = {}, []
    search_plan = read(directory / "plan.json")
    for adjustment in search_plan.get("adjustments", []):
        warnings.append("Search budget adjustment: " + adjustment["reason"] + "; skipped: " + "; ".join(item["provider"] + ": " + item["query"] for item in adjustment["omitted"]))
    for slot in sorted(SLOTS):
        file = directory / ("search-" + slot + ".json")
        if file.exists():
            batch = read(file)
            sources_by_id.update({item["id"]: item for item in batch["sources"]})
            if batch["state"] != "completed": warnings.append("Interrupted search batch: " + slot)
            for search in batch["searches"]:
                if search["status"] != "ok": warnings.append(search["provider"] + " search " + search["status"] + ": " + search["query"] + " " + search.get("error", ""))
    sources = list(sources_by_id.values())
    if len(sources) > MAX_SOURCES: raise ValueError("Source budget exceeded")
    if (directory / "worker-failure.json").exists(): warnings.append("An investigator failed; coverage is incomplete")
    findings, gaps, rejected = [], [], []
    for slot in sorted(SLOTS):
        file = directory / (slot + ".json")
        if file.exists():
            notes = read(file)
            findings.extend(notes["findings"])
            gaps.extend(notes["gaps"])
            rejected.extend(notes["rejected"])
    unique = {}
    for finding in findings:
        unique.setdefault((finding["claim"], finding["source_id"], finding["quote"]), finding)
    evidence = [{"id": f"E{index}", **finding} for index, finding in enumerate(unique.values(), 1)]
    value = {"brief": manifest["question"], "search_plan": search_plan, "provider_catalog": PROVIDERS, "sources": sources,
             "evidence": evidence, "gaps": gaps, "rejected_findings": rejected, "warnings": warnings}
    if (directory / "critique.json").exists():
        value["critique"] = read(directory / "critique.json")
    return value


def assignment(run, slot):
    return {"run": run, "slot": slot}


def safe_md(value):
    # Render model/source strings as plain prose, not executable markup or links.
    return re.sub(r"([\\`*_{}\[\]<>#!|])", r"\\\1", str(value)).replace("\r", " ").replace("\n", " ")


def announcement(run, status):
    return f"Research {run}: {status}.\nReport: .pi/deepclause/research/{run}/report.md\nEvidence and audit artifacts are alongside it. This is source-bounded model review, not independent verification."


def dispatch(args):
    operation = args[0]
    if operation == "providers":
        return {"providers": PROVIDERS, "initial_searches": "3 workstreams, 1..3 searches each (prefer 2..3)", "follow_up_searches": 2, "results_per_search": 3}
    if operation == "init":
        question = text(args[1], 6000, "research brief")
        run = "dr_" + uuid.uuid4().hex
        directory = folder(run)
        write(directory / "run.json", {"run": run, "question": question, "created_at": now(), "state": "running"})
        return {"run": run}
    run = args[1]
    directory = folder(run)
    manifest = read(directory / "run.json")
    if operation == "status":
        return {**manifest, "state": "cancelled" if (directory / "cancel.json").exists() else manifest["state"], "cancel_requested": (directory / "cancel.json").exists(), "artifacts": sorted(path.name for path in directory.iterdir() if not path.name.startswith("."))}
    if operation == "report":
        file = directory / "report.md"
        if file.is_symlink() or file.stat().st_size > MAX_JSON:
            raise ValueError("Unsafe or oversized report")
        report = file.read_text(encoding="utf-8")
        return {"text": report[:16000] + ("\n\n[Preview truncated; full report: .pi/deepclause/research/" + run + "/report.md]" if len(report) > 16000 else "")}
    if operation == "cancel":
        if manifest["state"] != "running":
            raise ValueError("Research is already terminal; nothing was cancelled")
        write(directory / "cancel.json", {"requested_at": now()})
        return {"run": run, "cancel_requested": True}
    if operation == "interrupted":
        if manifest["state"] != "running" or (directory / "cancel.json").exists():
            return {"notify": False}
        result = dispatch(["failed", run, "Supervisor interrupted; no automatic retry. " + args[2][:1500]])
        return {"notify": True, **result}
    if operation == "failed":
        cancelled = (directory / "cancel.json").exists()
        manifest["state"] = "cancelled" if cancelled else "failed"
        manifest["error"] = args[2][:2000]
        write(directory / "report.md", "# Research " + manifest["state"] + "\n\n" + safe_md(manifest["error"]) + "\n\nNo completed research result is claimed. Retained artifacts may be partial.\n")
        write(directory / "run.json", manifest)
        return {"message": announcement(run, manifest["state"])}
    ensure_active(directory)
    if operation == "prepare":
        streams = decode(args[2]).get("workstreams")
        if not isinstance(streams, list) or len(streams) != 3:
            raise ValueError("Planner must return exactly three workstreams")
        proposed, bounded, adjustments = [], [], []
        for index, item in enumerate(streams, 1):
            question = text(item.get("question"), 1000)
            searches = validate_searches(item.get("searches"), 12)
            kept, omitted = bound_searches(searches, 3)
            proposed.append({"question": question, "searches": searches})
            bounded.append({"question": question, "searches": kept})
            if omitted:
                adjustments.append({"workstream": index, "reason": f"Workstream {index}: bounded {len(searches)} proposed searches to 3, preferring provider diversity", "omitted": omitted})
        streams = bounded
        pairs = [(item["provider"], item["query"]) for stream in streams for item in stream["searches"]]
        if len(set(pairs)) != len(pairs): raise ValueError("Duplicate searches across workstreams")
        if sum(provider == "github" for provider, _ in pairs) > 2: raise ValueError("At most two initial GitHub searches")
        write(directory / "plan-proposal.json", {"workstreams": proposed})
        write(directory / "plan.json", {"workstreams": streams, "adjustments": adjustments})
        return {"assignments": [assignment(run, f"investigator-{index}") for index in range(1, 4)], "adjustments": adjustments}
    if operation == "search":
        return search_assignment(directory, run, args[2])
    if operation == "worker":
        slot = args[2]
        if slot not in SLOTS:
            raise ValueError("Unknown worker slot")
        notes = decode(args[3])
        findings = notes.get("findings")
        if not isinstance(findings, list) or len(findings) > 6:
            raise ValueError("At most six findings per investigator")
        sources = {source["id"]: source for source in read(directory / ("search-" + slot + ".json"))["sources"]}
        accepted, rejected = [], []
        for finding in findings:
            claim = text(finding.get("claim"), 1500, "claim")
            source = sources.get(finding.get("source_id"))
            quote = text(finding.get("quote"), 1500, "verbatim quote")
            if source is None or len(quote) < 20 or quote not in source["text"]:
                rejected.append("Rejected unsupported/non-verbatim finding: " + claim)
            else:
                accepted.append({"claim": claim, "source_id": source["id"], "quote": quote})
        write(directory / (slot + ".json"), {"findings": accepted, "rejected": rejected, "gaps": strings(notes.get("gaps"))})
        return {"slot": slot, "accepted": len(accepted)}
    if operation == "collect":
        outcomes = decode(args[2])
        if not isinstance(outcomes, list) or len(outcomes) > 3:
            raise ValueError("Invalid worker outcomes")
        if any(item.get("failed") for item in outcomes):
            write(directory / "worker-failure.json", {"warning": "An investigator failed; coverage is incomplete"})
        review = context(directory)
        write(directory / "sources.json", review["sources"])
        write(directory / "evidence.json", review)
        if not review["evidence"]:
            raise ValueError("No supported evidence; refusing an unsupported synthesis")
        return {"review": json.dumps(review, ensure_ascii=False)}
    if operation == "critique":
        critique = decode(args[2])
        value = {"issues": strings(critique.get("issues")), "follow_up": critique.get("follow_up")}
        if not isinstance(value["follow_up"], str) or len(value["follow_up"]) > 1000:
            raise ValueError("Invalid single follow-up")
        value["searches"] = validate_searches(critique.get("searches"), 2) if value["follow_up"].strip() else []
        if not value["follow_up"].strip() and critique.get("searches") != []: raise ValueError("Searches require a follow-up question")
        write(directory / "critique.json", value)
        if value["follow_up"].strip():
            previous = {(item["provider"], item["query"]) for stream in read(directory / "plan.json")["workstreams"] for item in stream["searches"]}
            if any((item["provider"], item["query"]) in previous for item in value["searches"]): raise ValueError("Follow-up repeats a previous search")
            write(directory / "follow-up-plan.json", {"question": value["follow_up"], "searches": value["searches"]})
        return {"assignments": [assignment(run, "follow-up")] if value["follow_up"].strip() else []}
    if operation == "draft":
        draft = decode(args[2])
        review = context(directory)
        valid = {item["id"] for item in review["evidence"]}
        claims, rejected = [], []
        if not isinstance(draft.get("claims"), list) or len(draft["claims"]) > 12:
            raise ValueError("At most twelve report claims")
        for index, item in enumerate(draft["claims"], 1):
            statement = text(item.get("statement"), 2000, "report statement")
            refs = strings(item.get("evidence_ids"), 6, 40)
            if not refs or any(ref not in valid for ref in refs):
                rejected.append("Rejected draft claim with missing/unknown evidence: " + statement)
                continue
            claims.append({"id": f"P{index}", "statement": statement, "evidence_ids": refs})
        review["draft"] = {"claims": claims, "rejected": rejected, "uncertainties": strings(draft.get("uncertainties"))}
        write(directory / "draft.json", review["draft"])
        return {"review": json.dumps(review, ensure_ascii=False)}
    if operation == "finish":
        audit = decode(args[2])
        supported = set(strings(audit.get("supported_claims"), 12, 40))
        issues = strings(audit.get("issues"))
        draft = read(directory / "draft.json")
        if not supported.issubset({claim["id"] for claim in draft["claims"]}):
            raise ValueError("Auditor invented claim IDs")
        review = context(directory)
        claims = [claim for claim in draft["claims"] if claim["id"] in supported]
        evidence = {item["id"]: item for item in review["evidence"]}
        warnings = review["warnings"] + review["rejected_findings"] + draft["rejected"]
        state = "completed" if claims and not warnings and len(claims) == len(draft["claims"]) else "partial"
        lines = ["# Source-bounded research report", "", "## Brief", safe_md(manifest["question"]), "", "## Scope and limitations",
                 "Planned searches across selected providers. Evidence is search snippets, API abstracts or metadata; original result pages/full papers were NOT fetched. Provider coverage and availability vary.",
                 "Model citation review is fallible. Matching a quotation does not prove its interpretation or the source's truth. Repeated URLs are not independent corroboration.",
                 "Search excerpts are capped at 2,000 characters. Dates/metadata are not guarantees of accuracy or currency.", "", "## Executive summary"]
        lines += ["- " + safe_md(claim["statement"]) for claim in claims[:3]] or ["No report claim passed evidence/citation review."]
        lines += ["", "## Supported claims"]
        used = set()
        for claim in claims:
            source_ids = sorted({evidence[ref]["source_id"] for ref in claim["evidence_ids"]})
            used.update(source_ids)
            lines.append("- " + safe_md(claim["statement"]) + " " + " ".join("[" + source + "]" for source in source_ids))
        lines += ["", "## Evidence passages"]
        for ref in sorted({ref for claim in claims for ref in claim["evidence_ids"]}):
            item = evidence[ref]
            lines.append(f"- {ref} [{item['source_id']}]: “{safe_md(item['quote'])}”")
        lines += ["", "## Sources"]
        for source in review["sources"]:
            if source["id"] in used:
                lines.append(f"- [{source['id']}] {safe_md(source['title'])} — {safe_md(source['url'])}; date: {safe_md(source['date'])}; kind: {safe_md(source['kind'])}; provenance: {source['provenance']}")
        lines += ["", "## Executed searches"]
        for slot in sorted(SLOTS):
            file = directory / ("search-" + slot + ".json")
            if file.exists():
                for search in read(file)["searches"]:
                    lines.append("- " + safe_md(search["provider"] + ": " + search["query"] + " — " + search["status"]))
        lines += ["", "## Gaps, disagreements and review notes"]
        notes = warnings + review["gaps"] + review.get("critique", {}).get("issues", []) + draft["uncertainties"] + issues
        lines += ["- " + safe_md(note) for note in notes] or ["No additional issue recorded; this does not imply exhaustive coverage."]
        write(directory / "audit.json", {"supported_claims": sorted(supported), "issues": issues})
        write(directory / "report.md", "\n".join(lines) + "\n")
        ensure_active(directory)
        manifest.update(state=state, finished_at=now(), supported_claims=len(claims))
        write(directory / "run.json", manifest)
        return {"message": announcement(run, state) + "\n\n" + "\n".join("- " + claim["statement"][:220] for claim in claims[:3])}
    raise ValueError("Unknown research helper operation")


if __name__ == "__main__":
    try:
        result = dispatch(sys.argv[1:])
        print(json.dumps(result, ensure_ascii=False, allow_nan=False))
    except Exception as error:
        print(str(error)[:2000], file=sys.stderr)
        sys.exit(1)
