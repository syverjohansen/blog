#!/usr/bin/env python3
"""Observe expected daily publication; never dispatch forecasts or send SMTP."""
from __future__ import annotations

import argparse
from datetime import UTC, date, datetime, timedelta
import hashlib
from html.parser import HTMLParser
import json
import os
from pathlib import Path
import re
from urllib.error import HTTPError, URLError
from urllib.request import Request, urlopen

from release_supervisor import LABELS, RELATED, api, find_issues, public_ready, required_fragments, stamp

DEADLINE_HOUR_UTC = 6  # Same daily-release deadline as the existing supervisor.
CHILD_GRACE_MINUTES = 10
MAX_HTML_BYTES = 8 * 1024 * 1024


def inspect_post(text: str, day: date, required: dict) -> dict:
    if not text:
        return {"exists": False, "valid": False, "tables": 0}
    pieces = text.split("---", 2)
    headings = set(re.findall(r"^## (.+)$", text, re.M))
    refs = re.findall(r'{{<\s+[\w-]+/datatable\s+"([^"]+)"\s*>}}', text)
    counts = {sport: 0 for sport in required}
    sections = re.split(r"^## (.+)$", text, flags=re.M)
    for heading, section in zip(sections[1::2], sections[2::2]):
        for sport in required:
            if heading == LABELS[sport]:
                sport_refs = re.findall(r'{{<\s+([\w-]+)/datatable\s+"([^"]+)"\s*>}}', section)
                counts[sport] += sum(tag == sport and ref.startswith(sport + "/")
                                     and f'/race-picks/{day:%Y%m%d}/' in ref
                                     for tag, ref in sport_refs)
    valid = (all(counts.values()) and len(pieces) == 3 and not pieces[0].strip()
             and 'draft: false' in pieces[1]
             and f'Race Picks for {day:%m/%d/%Y}' in pieces[1]
             and {LABELS[s] for s in required} <= headings
             and len(refs) >= len(required)
             and all(f'/race-picks/{day:%Y%m%d}/' in ref for ref in refs))
    return {"exists": True, "valid": valid, "tables": len(refs), "sport_tables": counts,
            "sha256": hashlib.sha256(text.encode()).hexdigest()}


def public_sport_tables(body: str, required: dict) -> dict:
    class Sections(HTMLParser):
        def __init__(self):
            super().__init__()
            self.counts = {sport: 0 for sport in required}
            self.active = None
            self.heading = None
        def handle_starttag(self, tag, attrs):
            if tag.lower() == "h2":
                self.active = None
                self.heading = []
            elif tag.lower() == "table" and self.active is not None:
                self.counts[self.active] += 1
        def handle_data(self, data):
            if self.heading is not None:
                self.heading.append(data)
        def handle_endtag(self, tag):
            if tag.lower() == "h2" and self.heading is not None:
                label = " ".join("".join(self.heading).split())
                self.active = next((s for s in required if LABELS[s] == label), None)
                self.heading = None
    parser = Sections()
    parser.feed(body)
    parser.close()
    return parser.counts


def fetch_public(url: str, day: date, required: dict, expected_tables: int, expected_sport_tables: dict | None = None) -> dict:
    try:
        request = Request(url, headers={"User-Agent": "Mozilla/5.0 (NordicNumbers publication monitor)"})
        with urlopen(request, timeout=20) as response:
            if response.url.split('/')[2] not in {"www.daehl-e.com", "daehl-e.com"}:
                return {"state": "unknown", "reason": "unexpected_redirect"}
            raw = response.read(MAX_HTML_BYTES + 1)
            if len(raw) > MAX_HTML_BYTES:
                return {"state": "unknown", "reason": "response_size_limit"}
            body = raw.decode("utf-8")
            counts = public_sport_tables(body, required)
            minimums = expected_sport_tables or {sport: 1 for sport in required}
            valid = all(counts[sport] >= minimums[sport] for sport in required) and response.status == 200 and public_ready(body, day, required) and len(re.findall(r'<table(?:\s|>)', body)) >= expected_tables
            return {"state": "verified" if valid else "invalid", "http_status": response.status,
                    "reason": None if valid else "date_sport_or_table_mismatch"}
    except HTTPError as exc:
        # A denied probe cannot establish that a deployed page is missing.
        code = exc.code
        exc.close()
        return {"state": "not_found" if code == 404 else "unknown", "http_status": code}
    except (URLError, TimeoutError, OSError, UnicodeError) as exc:
        return {"state": "unknown", "reason": type(exc).__name__}


def assess(snapshot: dict, now: datetime) -> dict:
    day = date.fromisoformat(snapshot["date"])
    deadline = datetime.combine(day, datetime.min.time(), UTC) + timedelta(hours=DEADLINE_HOUR_UTC)
    alert_after = deadline + timedelta(minutes=CHILD_GRACE_MINUTES)
    required = snapshot.get("required")
    missing = {sport: [name for name in names if name not in snapshot.get("fragments", [])]
               for sport, names in (required or {}).items()}
    missing = {sport: names for sport, names in missing.items() if names}
    post, public = snapshot.get("post", {}), snapshot.get("public", {})
    runs = snapshot.get("runs", [])
    if snapshot.get("error") or required is None:
        status = "failed"
    elif not required:
        status = "no_work"
    elif post.get("valid") and public.get("state") == "verified":
        status = "published"
    elif post.get("valid"):
        status = "deployment_unverified"
    elif post.get("exists"):
        status = "failed"
    elif any(r["status"] != "completed" for r in runs):
        status = "running"
    elif any(r.get("conclusion") in {"failure", "timed_out", "cancelled", "action_required"} for r in runs):
        status = "failed"
    else:
        # A successful combined dispatch/build without the actual page stays waiting.
        status = "waiting"
    return {"schema_id": "nordicnumbers.daily-publication-observation/v1", "date": str(day),
            "status": status, "published_verified": status == "published",
            "required": required, "missing_sports": sorted(missing) if required is not None else None,
            "missing_fragments": missing if required is not None else None,
            "post": post, "public": public, "runs": runs,
            "combined_reports": snapshot.get("combined_reports", []),
            "error": snapshot.get("error"), "checked_at": now.isoformat(),
            "deadline_utc": deadline.isoformat(), "alert_after_utc": alert_after.isoformat(),
            "alert_due": status not in {"published", "no_work"} and now >= alert_after,
            "public_url": f"https://www.daehl-e.com/post/race-picks/{day:%Y%m%d}/"}


def collect(repo: str, ski_root: Path, blog_root: Path, day: date, now: datetime, snapshot: dict | None = None) -> dict:
    snapshot = snapshot if snapshot is not None else {"date": str(day)}
    snapshot.update(required=required_fragments(ski_root, day), runs=[])
    snapshot["fragments"] = [p.stem for p in (blog_root / f"race-picks/fragments/{day:%Y%m%d}").glob("*.md")]
    post = blog_root / f"content/post/race-picks/{day:%Y%m%d}.md"
    snapshot["post"] = inspect_post(post.read_text() if post.is_file() else "", day, snapshot["required"])
    snapshot["public"] = {"state": "not_checked"}
    if snapshot["required"] and snapshot["post"]["valid"]:
        snapshot["public"] = fetch_public(f"https://www.daehl-e.com/post/race-picks/{day:%Y%m%d}/", day,
                                           snapshot["required"], snapshot["post"]["tables"], snapshot["post"]["sport_tables"])
    if not snapshot["required"]:
        return snapshot
    workflows = {"combined-race-picks.yml"}
    for sport in snapshot["required"]:
        workflows.update(RELATED[sport])
    for workflow in sorted(workflows):
        rows = api(repo, f"actions/workflows/{workflow}/runs?per_page=20")["workflow_runs"]
        today = [r for r in rows if stamp(r["created_at"]).date() == day]
        # Retain latest and running observations; an old failure alone must not
        # override a newer success. Run inputs are not inferred from creation date.
        selected = today[:1] + [r for r in today[1:] if r["status"] != "completed"]
        for row in selected:
            snapshot["runs"].append({"workflow": workflow, "id": row["id"], "url": row["html_url"],
                                      "status": row["status"], "conclusion": row.get("conclusion"),
                                      "created_at": row["created_at"], "scope": "created_on_release_date_inputs_unattested"})
        if workflow == "combined-race-picks.yml" and today:
            row = today[0]
            artifacts = api(repo, f"actions/runs/{row['id']}/artifacts?per_page=100")["artifacts"]
            snapshot["combined_reports"] = [{"run_url": row["html_url"], "artifact_id": a["id"],
                                              "name": a["name"], "expired": a["expired"]} for a in artifacts]
    return snapshot


def maintain_incident(repo: str, report: dict) -> None:
    """Use the existing GitHub issue notification channel, without email or retries."""
    marker = f"<!-- daily-publication-monitor:{report['date']} -->"
    existing = find_issues(repo, marker)
    if len(existing) > 1:
        raise ValueError("duplicate daily-publication incident records")
    if report["status"] in {"published", "no_work"}:
        if existing and existing[0]["state"] == "open":
            api(repo, f"issues/{existing[0]['number']}", method="PATCH", payload={"state": "closed", "state_reason": "completed"})
        return
    if not report["alert_due"]:
        return
    detail = {k: report[k] for k in ("date", "status", "required", "missing_sports", "missing_fragments", "post", "public", "error")}
    detail["runs"] = report["runs"]
    detail["combined_reports"] = report["combined_reports"]
    body = (marker + "\nExpected daily Race Picks publication is not verified after the existing 06:00 UTC deadline and ten-minute child grace.\n\n"
            "No forecast or publication was dispatched by this monitor. HTTP 403 or other probe failures mean deployment is UNKNOWN, not a missing page.\n\n"
            + "```json\n" + json.dumps(detail, indent=2, sort_keys=True) + "\n```\n\n"
            + "Monitor evidence: https://github.com/" + repo + "/actions/runs/" + os.environ.get("GITHUB_RUN_ID", ""))
    payload = {"title": f"[Daily publication] {report['date']} {report['status']}", "body": body, "state": "open"}
    if existing:
        row = existing[0]
        if row["body"] == body and row["state"] == "open":
            return
        api(repo, f"issues/{row['number']}", method="PATCH", payload=payload)
    else:
        payload.pop("state")
        api(repo, "issues", method="POST", payload=payload)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--date", type=date.fromisoformat, required=True)
    parser.add_argument("--ski-root", type=Path, required=True)
    parser.add_argument("--blog-root", type=Path, default=Path.cwd())
    parser.add_argument("--report", type=Path, required=True)
    parser.add_argument("--alert", action="store_true")
    args = parser.parse_args()
    now = datetime.now(UTC)
    if args.alert and args.date != now.date():
        parser.error("historical publication observations cannot mutate incidents")
    repo = os.environ.get("GITHUB_REPOSITORY", "syverjohansen/blog")
    snapshot = {"date": str(args.date)}
    try:
        snapshot = collect(repo, args.ski_root, args.blog_root, args.date, now, snapshot)
    except Exception as exc:
        snapshot["error"] = f"{type(exc).__name__}: {exc}"
    report = assess(snapshot, now)
    report["observed_revisions"] = {"code": os.environ.get("GITHUB_SHA"),
                                    "publication": os.environ.get("PUBLICATION_SHA"),
                                    "ski_schedule": os.environ.get("SKI_SHA")}
    try:
        if args.alert:
            maintain_incident(repo, report)
    except Exception as exc:
        report["notification_error"] = f"{type(exc).__name__}: {exc}"
    finally:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(report, indent=2) + "\n")
        if os.environ.get("GITHUB_STEP_SUMMARY"):
            with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as summary:
                summary.write(f"## Daily publication {args.date}: {report['status']}\n\n"
                              f"Verified live: {report['published_verified']}; missing sports: {report['missing_sports']}\n")
        print(json.dumps(report, indent=2))
    # Waiting/running/deployment-unknown is explicitly non-green; no rerun is triggered.
    return 0 if report["status"] in {"published", "no_work"} and "notification_error" not in report else 2


if __name__ == "__main__":
    raise SystemExit(main())
