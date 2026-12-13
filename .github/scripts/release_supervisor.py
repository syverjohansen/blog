#!/usr/bin/env python3
"""Check a whole daily release, recover bounded failures, and escalate once."""
from __future__ import annotations

import argparse
import csv
import hashlib
import html
import json
import os
import subprocess
import time
from datetime import UTC, date, datetime, timedelta
from html.parser import HTMLParser
from pathlib import Path

SPECS = {
    "alpine": ("alpine-site-data-update.yml", "alpine-site-data-update.yml", "alpine-production-shadow.yml", "alpine", "alpine-daily-pipeline"),
    "cross-country": ("cross-country-site-data-update.yml", "cross-country-site-data-update.yml", "cross-country-fantasyxc-evidence.yml", "ski", "cross-country-daily-pipeline"),
    "biathlon": ("biathlon-site-data-update.yml", "biathlon-site-data-update.yml", "biathlon-predictions.yml", "biathlon", "biathlon-results"),
    "skijump": ("ski-jumping-schedule-update.yml", "ski-jumping-results-update.yml", "ski-jumping-prediction-shadow.yml", "skijump", "ski-jumping-results"),
    "nordic-combined": ("nordic-combined-schedule-update.yml", "nordic-combined-results-update.yml", "nordic-combined-prediction-shadow.yml", "nordic-combined", "nordic-combined-results"),
}
RELATED = {
    "alpine": ["alpine-site-data-update.yml", "alpine-production-shadow.yml"],
    "cross-country": ["cross-country-site-data-update.yml", "cross-country-fantasyxc-evidence.yml", "cross-country-individual-predictions.yml", "cross-country-team-predictions.yml"],
    "biathlon": ["biathlon-site-data-update.yml", "biathlon-predictions.yml"],
    "skijump": ["ski-jumping-schedule-update.yml", "ski-jumping-results-update.yml", "ski-jumping-site-data-update.yml", "ski-jumping-prediction-shadow.yml"],
    "nordic-combined": ["nordic-combined-schedule-update.yml", "nordic-combined-results-update.yml", "nordic-combined-site-data-update.yml", "nordic-combined-prediction-shadow.yml"],
}
SITE_WORKFLOWS = {"skijump": "ski-jumping-site-data-update.yml", "nordic-combined": "nordic-combined-site-data-update.yml"}
LABELS = {"alpine": "Alpine", "cross-country": "Cross-Country", "biathlon": "Biathlon", "skijump": "Ski Jumping", "nordic-combined": "Nordic Combined"}


def stamp(value):
    return datetime.fromisoformat(value.replace("Z", "+00:00"))


def api(repo, endpoint, *, method="GET", payload=None, allow_missing=False):
    command = ["gh", "api", f"repos/{repo}" + (f"/{endpoint}" if endpoint else ""), "--method", method]
    if payload is not None:
        command += ["--input", "-"]
    for attempt in range(3):
        result = subprocess.run(command, input=json.dumps(payload) if payload is not None else None,
                                text=True, capture_output=True)
        if result.returncode == 0:
            return json.loads(result.stdout) if result.stdout.strip() else None
        if allow_missing and "HTTP 404" in result.stderr:
            return None
        if method != "GET" or attempt == 2:
            raise RuntimeError(f"GitHub API failed: {method} {endpoint}: {result.stderr[-800:]}")
        time.sleep(2 ** attempt)


def required_fragments(ski_root, day):
    required = {}
    for sport, (_, _, _, source, _) in SPECS.items():
        with (ski_root / f"elo/python/{source}/polars/excel365/races.csv").open(newline="", encoding="utf-8-sig") as handle:
            reader = csv.DictReader(handle)
            fields = reader.fieldnames or []
            required_fields = {"Date", "Distance"} if sport == "cross-country" else {"Date"}
            if len(fields) != len(set(fields)) or not required_fields <= set(fields):
                raise ValueError(f"invalid {sport} schedule columns")
            rows = list(reader)
        if not rows:
            raise ValueError(f"empty {sport} schedule is not a verified off-day")
        selected = []
        for row in rows:
            if None in row or any(not isinstance(row.get(field), str) or not row[field].strip() for field in required_fields):
                raise ValueError(f"incomplete {sport} schedule row")
            value = row["Date"].strip()
            parsed = None
            for pattern in ("%m/%d/%Y", "%Y-%m-%d", "%m/%d/%y"):
                try:
                    parsed = datetime.strptime(value, pattern).date(); break
                except ValueError:
                    pass
            if parsed is None:
                raise ValueError(f"unsupported {sport} schedule date: {value}")
            if parsed == day:
                selected.append(row)
        if selected:
            if sport == "cross-country":
                required[sport] = sorted({"cross-country-team" if r["Distance"] in {"Rel", "Ts"} else "cross-country-individual" for r in selected})
            else:
                required[sport] = [{"skijump": "ski-jumping"}.get(sport, sport)]
    return required


class Headings(HTMLParser):
    def __init__(self):
        super().__init__(); self.tag = None; self.parts = []; self.values = []
    def handle_starttag(self, tag, attrs):
        if tag in {"h1", "h2"}: self.tag, self.parts = tag, []
    def handle_data(self, value):
        if self.tag: self.parts.append(value)
    def handle_endtag(self, tag):
        if tag == self.tag:
            self.values.append((tag, " ".join("".join(self.parts).split()))); self.tag = None


def public_ready(body, day, sports):
    page = Headings(); page.feed(body)
    return (any(day.strftime("%m/%d/%Y") in text for tag, text in page.values if tag == "h1")
            and {LABELS[s] for s in sports} <= {text for tag, text in page.values if tag == "h2"})


def publication_state(snapshot):
    """A verified off-day says nothing about results-maintenance success."""
    required = snapshot.get("required")
    if snapshot.get("error") or not isinstance(required, dict):
        raise ValueError("expected publication calendar is unavailable or invalid")
    if any(sport not in SPECS or not isinstance(names, list) or not names
           or any(not isinstance(name, str) or not name for name in names)
           for sport, names in required.items()):
        raise ValueError("expected publication calendar is incomplete")
    missing = {sport: [name for name in names if name not in snapshot["fragments"]]
               for sport, names in required.items()}
    missing = {sport: names for sport, names in missing.items() if names}
    status = ("no_work" if not required else
              "published" if not missing and snapshot["post"] and snapshot["public"] else
              "waiting_for_fragments" if missing else
              "waiting_for_post" if not snapshot["post"] else "deploying")
    return {"status": status, "required": required, "missing_fragments": missing}


def evaluate(snapshot, state, now, policy):
    """Pure decisions: one recovery per sport; never overwrite data or guess IDs."""
    publication = publication_state(snapshot)
    day = date.fromisoformat(snapshot["date"])
    deadline = datetime.combine(day, datetime.min.time(), UTC) + timedelta(hours=policy["deadline_hour_utc"])
    actions, problems, statuses = [], [], {}
    attempts = state.get("attempts", {})
    def recover(key, workflow, inputs, detail):
        if key.endswith("/forecasts") and now >= deadline:
            problems.append({"stage": key, "reason": "forecast_deadline_passed", "detail": detail})
            return "needs_attention"
        old = attempts.get(key, {})
        if old.get("count", 0) >= policy["max_recoveries"]:
            problems.append({"stage": key, "reason": "automatic_recovery_exhausted", "detail": detail})
            return "needs_attention"
        if old.get("at") and (now - stamp(old["at"])).total_seconds() < policy["retry_minutes"] * 60:
            return "retry_cooldown"
        actions.append({"key": key, "workflow": workflow, "inputs": inputs})
        return "recovering"
    for sport, spec in SPECS.items():
        runs = snapshot["active"].get(sport, [])
        stalled = [r for r in runs if (now - stamp(r["created_at"])).total_seconds() > policy["stalled_minutes"] * 60]
        if stalled:
            problems.append({"stage": sport, "reason": "stalled_run", "detail": stalled[0]["html_url"]})
            statuses[sport] = "needs_attention"
            # Do not cancel or supersede a possibly running writer automatically.
            continue
        if runs:
            statuses[sport] = "running"; continue
        fact = snapshot["results"].get(sport, {})
        if fact.get("status") != "success":
            inputs = {"as_of": snapshot["cutoff"]}
            if sport == "cross-country":
                inputs["force_site_refresh"] = "true"
            statuses[sport] = recover(f"{sport}/results", spec[0], inputs, fact.get("run_url", "No completed results receipt for cutoff"))
            continue
        if sport in SITE_WORKFLOWS and snapshot.get("site", {}).get(sport, {}).get("status") != "success":
            if fact.get("completed_at") and (now - stamp(fact["completed_at"])).total_seconds() < 600:
                statuses[sport] = "waiting_for_child"; continue
            site = snapshot.get("site", {}).get(sport, {})
            statuses[sport] = recover(f"{sport}/site", SITE_WORKFLOWS[sport],
                                      {"as_of": snapshot["cutoff"], "ski_ref": "main"},
                                      site.get("run_url", "No successful site publication after results processing"))
            continue
        names = snapshot["required"].get(sport, [])
        missing = [name for name in names if name not in snapshot["fragments"]]
        if not missing:
            statuses[sport] = "ready"; continue
        # Give the normal producer-to-child dispatch time to become visible.
        if fact.get("completed_at") and (now - stamp(fact["completed_at"])).total_seconds() < 600:
            statuses[sport] = "waiting_for_child"; continue
        inputs = {} if sport == "biathlon" else {"ski_ref": "main"}
        if sport == "cross-country":
            inputs.update(logical_date=snapshot["date"], continue_prediction_chain="true")
        elif sport == "biathlon":
            inputs.update(logical_date=snapshot["date"])
        else:
            inputs.update(logical_date=snapshot["date"], publish_predictions="true")
        statuses[sport] = recover(f"{sport}/forecasts", spec[2], inputs, "Missing fragments: " + ", ".join(missing))
    # Immutable forecast fragments can be published while an independent
    # results-maintenance retry remains incomplete. Never manufacture a
    # missing fragment from an updater job's success status.
    ready = not publication["missing_fragments"]
    overall = "recovering" if actions else "waiting"
    if ready:
        if not snapshot["required"]:
            overall = "complete"
        elif not snapshot["post"]:
            if snapshot.get("combined_active"):
                overall = "publishing"
            else:
                overall = recover("combined/publication", "combined-race-picks.yml", {"logical_date": snapshot["date"]}, "All fragments ready, combined post missing")
        elif snapshot["public"]:
            overall = "complete"
        else:
            overall = "deploying"
    weekly = snapshot.get("weekly", {})
    if overall == "complete" and weekly.get("required"):
        if weekly.get("active"):
            overall = "waiting_for_weekly_recap"
        elif not weekly.get("post"):
            overall = recover("weekly/publication", "weekly-recap.yml", {"logical_date": snapshot["date"]}, "Monday weekly recap is missing")
        elif not weekly.get("public"):
            overall = "deploying_weekly_recap"
    if now >= deadline and publication["status"] not in {"published", "no_work"}:
        problems.append({"stage": "daily-release", "reason": "publication_deadline_missed", "detail": publication})
    weekly_status = ("no_work" if not weekly.get("required") else "published" if weekly.get("post") and weekly.get("public")
                     else "running" if weekly.get("active") else "pending")
    if now >= deadline and weekly_status not in {"published", "no_work"}:
        problems.append({"stage": "weekly-recap", "reason": "weekly_publication_deadline_missed", "detail": weekly_status})
    if problems:
        overall = "needs_attention"
    results_status = {sport: snapshot["results"].get(sport, {}).get("status", "unknown") for sport in SPECS}
    maintenance = {"status": "ready" if all(value == "success" for value in results_status.values()) else "incomplete", "sports": results_status}
    return {"date": snapshot["date"], "cutoff": snapshot["cutoff"], "status": overall,
            "publication": publication, "results_maintenance": maintenance, "weekly_status": weekly_status,
            "sports": statuses, "actions": actions, "problems": problems,
            "checked_at": now.isoformat(), "public_url": snapshot["public_url"]}


def collect(repo, ski_root, blog_root, day, now):
    cutoff = day - timedelta(days=1)
    start = datetime.combine(day, datetime.min.time(), UTC)
    cache = {}
    def runs(workflow):
        if workflow not in cache:
            cache[workflow] = api(repo, f"actions/workflows/{workflow}/runs?per_page=10")["workflow_runs"]
        return cache[workflow]
    snapshot = {"date": day.isoformat(), "cutoff": cutoff.isoformat(), "required": required_fragments(ski_root, day),
                "results": {}, "site": {}, "active": {}, "failures": {}, "fragments": [], "post": False, "public": False,
                "public_url": f"https://www.daehl-e.com/post/race-picks/{day:%Y%m%d}/"}
    for sport, (_, workflow, _, _, prefix) in SPECS.items():
        snapshot["active"][sport] = [r for name in RELATED[sport] for r in runs(name)
                                       if r["status"] != "completed"]
        failures = []
        for related in RELATED[sport]:
            latest = runs(related)
            if latest and latest[0]["conclusion"] == "failure" and stamp(latest[0]["created_at"]) >= start:
                failed_run = latest[0]
                jobs = api(repo, f"actions/runs/{failed_run['id']}/jobs?per_page=100")["jobs"]
                failed_steps = [f"{job['name']}: {step['name']}" for job in jobs for step in job.get("steps", []) if step.get("conclusion") == "failure"]
                failures.append({"workflow": related, "run_url": failed_run["html_url"], "failed_steps": failed_steps})
        snapshot["failures"][sport] = failures
        for run in runs(workflow):
            artifacts = api(repo, f"actions/runs/{run['id']}/artifacts?per_page=100")["artifacts"]
            if any(a["name"].startswith(f"{prefix}-{cutoff.isoformat()}-") for a in artifacts):
                snapshot["results"][sport] = {"status": run["conclusion"], "run_url": run["html_url"],
                                              "completed_at": run["updated_at"], "created_at": run["created_at"]}
                break
        if sport in SITE_WORKFLOWS and sport in snapshot["results"]:
            result_started = stamp(snapshot["results"][sport]["created_at"])
            recent = [r for r in runs(SITE_WORKFLOWS[sport]) if stamp(r["created_at"]) >= result_started]
            if recent:
                snapshot["site"][sport] = {"status": recent[0]["conclusion"], "run_url": recent[0]["html_url"]}
    folder = blog_root / f"race-picks/fragments/{day:%Y%m%d}"
    for path in folder.glob("*.md"):
        snapshot["fragments"].append(path.stem)
    snapshot["post"] = (blog_root / f"content/post/race-picks/{day:%Y%m%d}.md").is_file()
    snapshot["combined_active"] = any(r["status"] != "completed" and stamp(r["created_at"]) >= start for r in runs("combined-race-picks.yml"))
    if snapshot["post"]:
        fetched = subprocess.run(["curl", "--fail", "--location", "--silent", "--show-error", "--max-time", "20",
                                  snapshot["public_url"] + f"?health={int(now.timestamp())}"],
                                 text=True, capture_output=True, timeout=25)
        if fetched.returncode == 0:
            snapshot["public"] = public_ready(fetched.stdout, day, snapshot["required"])
        else:
            snapshot["public_fetch_error"] = fetched.stderr[-500:]
    if day.weekday() == 0:
        weekly_sports = sorted({sport for offset in range(1, 8)
                               for sport in required_fragments(ski_root, day - timedelta(days=offset))
                               if sport != "nordic-combined"})
        weekly = {"required": weekly_sports, "post": (blog_root / f"content/post/weekly-recap/{day:%Y%m%d}.md").is_file(),
                  "public": False, "active": any(r["status"] != "completed" for r in runs("weekly-recap.yml"))}
        if weekly["post"]:
            url = f"https://www.daehl-e.com/post/weekly-recap/{day:%Y%m%d}/?health={int(now.timestamp())}"
            result = subprocess.run(["curl", "-fsSL", "--max-time", "20", url], text=True, capture_output=True, timeout=25)
            page = Headings(); page.feed(result.stdout)
            dates = [(day - timedelta(days=offset)).strftime("%m/%d/%Y") for offset in (7, 1)]
            labels = {"alpine": "Alpine", "cross-country": "Cross Country", "skijump": "Ski Jumping", "biathlon": "Biathlon"}
            weekly["public"] = result.returncode == 0 and any(all(d in text for d in dates) for tag,text in page.values if tag == "h1") and {labels[s] for s in weekly_sports} <= {text for tag,text in page.values if tag == "h2"}
        snapshot["weekly"] = weekly
    return snapshot


def incident(repo, report, state, email):
    problem_key = [{"stage": r["stage"], "reason": r["reason"]} for r in report["problems"]]
    fingerprint = hashlib.sha256(json.dumps(problem_key, sort_keys=True).encode()).hexdigest() if problem_key else ""
    marker = f"<!-- daily-release:{report['date']} -->"
    existing = find_issues(repo, marker)
    if report["status"] == "complete":
        for row in existing:
            if row["state"] == "open":
                api(repo, f"issues/{row['number']}", method="PATCH", payload={"state": "closed", "state_reason": "completed"})
        state["alert_digest"] = ""; return
    if not problem_key or fingerprint == state.get("alert_digest"):
        return
    off_day = report.get("publication", {}).get("status") == "no_work"
    subject = "results/recap maintenance needs attention" if off_day else "daily release needs attention"
    body = marker + f"\n{report['date']}: {subject}. Automatic recovery remains within its configured limits.\n\n"
    body += ("Race Picks publication: **no_work**; the verified calendar requires no daily page.\n" if off_day else
             f"Race Picks publication: **{report.get('publication', {}).get('status', 'unknown')}**.\n")
    body += f"Results maintenance: **{report.get('results_maintenance', {}).get('status', 'unknown')}**; weekly recap: **{report.get('weekly_status', 'unknown')}**.\n\n"
    body += "\n".join(f"- **{p['stage']}**: {p['reason']} — {p['detail']}" for p in report["problems"])
    failures = report.get("snapshot", {}).get("failures", {})
    body += "\n\nLatest failed steps:\n" + "\n".join(f"- {s}: {f['run_url']} — {', '.join(f['failed_steps'])}" for s, rows in failures.items() for f in rows)
    body += "\n\nReview the linked run's first failed step and retained evidence. Identity ambiguity requires a reviewed ID mapping; never bypass validation. After resolving it, rerun the linked failed workflow. The supervisor will observe recovery and close this incident automatically.\n"
    payload = {"title": f"[Daily release] {report['date']}: {subject}", "body": body}
    if existing:
        api(repo, f"issues/{existing[0]['number']}", method="PATCH", payload={**payload, "state": "open"})
    else:
        api(repo, "issues", method="POST", payload=payload)
    if email and os.environ.get("FANTASYXC_SMTP_PASSWORD"):
        from fantasyxc_roster_digest import send_digest
        send_digest(sender=email, recipient=email, password=os.environ["FANTASYXC_SMTP_PASSWORD"],
                    subject=f"Nordic Numbers {report['date']}: {subject}",
                    text_body=body, html_body="<pre>" + html.escape(body) + "</pre>")
    state["alert_digest"] = fingerprint


def find_issues(repo, marker):
    # Paginate: a large athlete-review queue must not hide the retry budget.
    for page in range(1, 101):
        rows = api(repo, f"issues?state=all&per_page=100&sort=updated&direction=desc&page={page}")
        found = [row for row in rows if marker in (row.get("body") or "")]
        if found or len(rows) < 100:
            return found
    raise RuntimeError("issue lookup exceeded its bound; refusing to reset recovery state")


def remote_state(repo, day):
    marker = f"<!-- daily-release-state:{day} -->"
    found = find_issues(repo, marker)
    if not found:
        return {"date": str(day), "attempts": {}}, None
    if len(found) != 1:
        raise ValueError("duplicate release state records; refusing to reset retry budgets")
    state = json.loads(found[0]["body"].split("```json\n", 1)[1].split("\n```", 1)[0])
    if state["date"] != str(day) or not isinstance(state["attempts"], dict):
        raise ValueError("invalid persisted release state; refusing to reset retry budgets")
    return state, found[0]["number"]


def persist_remote(repo, day, state, number):
    # One global workflow concurrency group serializes this record's writers.
    # An issue avoids deployment-triggering commits and evictable Actions caches.
    body = (f"<!-- daily-release-state:{day} -->\nMachine-maintained recovery budget; no action required. "
            "Do not delete: the supervisor saves attempts here before dispatch.\n\n```json\n" +
            json.dumps(state, indent=2) + "\n```\n")
    if number is None:
        created = api(repo, "issues", method="POST", payload={
            "title": f"[Operations state] Daily release {day}", "body": body})
        number = created["number"]
    api(repo, f"issues/{number}", method="PATCH", payload={"body": body, "state": "closed"})
    return number


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--date", type=date.fromisoformat, required=True)
    parser.add_argument("--ski-root", type=Path, required=True)
    parser.add_argument("--blog-root", type=Path, default=Path.cwd())
    parser.add_argument("--state", type=Path, required=True)
    parser.add_argument("--report", type=Path, required=True)
    parser.add_argument("--apply", action="store_true")
    args = parser.parse_args()
    now = datetime.now(UTC)
    if args.apply and args.date != now.date():
        raise ValueError("automatic recovery only applies to today's UTC release; historical checks are read-only")
    policy = {"deadline_hour_utc": 6, "max_recoveries": 3, "retry_minutes": 20, "stalled_minutes": 120}
    repo = os.environ.get("GITHUB_REPOSITORY", "syverjohansen/blog")
    args.state.parent.mkdir(parents=True, exist_ok=True)
    args.report.parent.mkdir(parents=True, exist_ok=True)
    report = {"date": str(args.date), "status": "supervisor_failed"}
    try:
        state, state_number = remote_state(repo, args.date)
        snapshot = collect(repo, args.ski_root, args.blog_root, args.date, now)
        report = evaluate(snapshot, state, now, policy)
        report["snapshot"] = snapshot
        if args.apply:
            for action in report["actions"]:
                previous = state["attempts"].get(action["key"], {})
                state["attempts"][action["key"]] = {"count": previous.get("count", 0)+1, "at": now.isoformat()}
                # Save before dispatch; never repeat an uncertain POST automatically.
                state_number = persist_remote(repo, args.date, state, state_number)
                api(repo, f"actions/workflows/{action['workflow']}/dispatches", method="POST", payload={"ref": "main", "inputs": action["inputs"]})
            incident(repo, report, state, os.environ.get("FANTASYXC_EMAIL_ADDRESS"))
            if report["actions"] or report["problems"] or state_number:
                persist_remote(repo, args.date, state, state_number)
        args.state.write_text(json.dumps(state, indent=2)+"\n")
    except Exception as exc:
        report.update(status="supervisor_failed", error=str(exc))
        if args.apply and os.environ.get("FANTASYXC_SMTP_PASSWORD") and os.environ.get("FANTASYXC_EMAIL_ADDRESS"):
            try:
                from fantasyxc_roster_digest import send_digest
                message = (f"Daily release {args.date}: supervisor failed.\n{exc}\n"
                           f"https://github.com/{repo}/actions/runs/{os.environ.get('GITHUB_RUN_ID', '')}")
                address = os.environ["FANTASYXC_EMAIL_ADDRESS"]
                send_digest(sender=address, recipient=address, password=os.environ["FANTASYXC_SMTP_PASSWORD"],
                            subject=f"Nordic Numbers {args.date}: release supervisor failed", text_body=message,
                            html_body="<pre>" + html.escape(message) + "</pre>")
            except Exception:
                print("Supervisor failure email could not be delivered; see failed workflow notification.")
        raise
    finally:
        args.report.write_text(json.dumps(report, indent=2)+"\n")
        if os.environ.get("GITHUB_STEP_SUMMARY"):
            with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as handle:
                handle.write(f"## Daily release {args.date}: {report['status']}\n\n" +
                             f"Race Picks publication: {report.get('publication', {}).get('status', 'unknown')}; " +
                             f"results maintenance: {report.get('results_maintenance', {}).get('status', 'unknown')}; " +
                             f"weekly recap: {report.get('weekly_status', 'unknown')}\n\n" +
                             "\n".join(f"- {sport}: {status}" for sport,status in report.get('sports', {}).items()) + "\n")
        print(json.dumps(report, indent=2))
    if args.apply and report["status"] == "needs_attention":
        raise SystemExit(2)


if __name__ == "__main__":
    main()
