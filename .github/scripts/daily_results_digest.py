#!/usr/bin/env python3
"""Email result-run evidence and maintain durable athlete identity review issues."""

from __future__ import annotations

import argparse
import csv
from difflib import SequenceMatcher
import unicodedata
import html
import json
import hashlib
import os
from pathlib import Path
import subprocess

from fantasyxc_roster_digest import send_digest

REVIEW_LABEL = "athlete-identity"
NEW_METHODS = {
    "newcomer_fis_identity",
    "prediction_ledger_fis_identity",
    "new_official_ibu_identity",
    "accepted_fis_identity_review",
}


def source_key(row):
    if row.get("queue_item_id"):
        key = row["queue_item_id"]
        if (not isinstance(key, str) or not key.startswith("identity:")
                or len(key) != 73 or any(c not in "0123456789abcdef" for c in key[9:])):
            raise ValueError("invalid shared registry queue key")
        return "registry-queue:" + key
    return (row.get("fis_code") or row.get("IBUId")
            or ("fis-competitor:" + row["fis_competitor_id"] if row.get("fis_competitor_id") else ""))


def review_key(sport, row):
    source_id = source_key(row)
    if not source_id or row.get("sex") not in {"M", "L", "Mixed"}:
        raise ValueError(f"identity evidence lacks a stable sex/source ID: {row}")
    return f"{sport}/{row['sex']}/{source_id}"


def collect(roots):
    reviews, reports, matched = {}, [], set()
    intake_roots = []
    for root in roots:
        if not root.exists():
            reports.append({"path": str(root), "status": "evidence_not_produced"})
            continue
        for path in sorted(root.rglob("*.json")):
            if not (path.name.endswith("report.json") or path.name in {"report.json", "scope.json"}):
                continue
            report_bytes = path.read_bytes()
            report = json.loads(report_bytes)
            reports.append(
                {
                    "path": str(path.relative_to(root)),
                    "status": report.get("status", "unknown"),
                }
            )
            if report.get("schema_version") == "nordicnumbers.alpine-prediction-component-scope/v1":
                validate_alpine_component_notice(report)
                reports[-1].update(native_counts_unknown=True, pending_sections=report["pending_rating_events"])
                continue
            if report.get("schema_version") == "nordicnumbers.result-identity-intake/v1":
                entrants = report.get("entrants")
                if (not isinstance(entrants, list)
                        or len(entrants) != report.get("source_appearance_count")
                        or [e.get("source_record") for e in entrants] != list(range(1, len(entrants) + 1))):
                    raise ValueError("incomplete shared identity intake appearances")
                intake_roots.append(path.parent)
                for entrant in entrants:
                    if entrant.get("identity_state") not in {"known", "unresolved", "conflict"}:
                        raise ValueError("invalid shared identity disposition")
                    row = dict(entrant,
                        sex=entrant.get("source_sex"),
                        fis_competitor_id=entrant.get("native_id") or "",
                        fis_code=entrant.get("provider_code") or "",
                        fis_name=entrant.get("source_label") or "",
                        evidence_report_sha256=hashlib.sha256(report_bytes).hexdigest(),
                        publication_state=report.get("publication_state"),
                        status="unresolved" if entrant["identity_state"] != "known" else "canonical_pending")
                    key = (row["sex"], source_key(row))
                    occurrence = {k: entrant.get(k) for k in ("event_key", "source_record", "occurrence_id")}
                    if entrant["identity_state"] == "known" and entrant.get("canonical_application_ready") is True:
                        matched.add(key)
                    else:
                        current = reviews.setdefault(key, row)
                        current.setdefault("source_occurrences", []).append(occurrence)
            for row in report.get("review_required", []):
                key = (row.get("sex"), source_key(row))
                reviews[key] = row
        for path in sorted(
            [*root.rglob("identity_map.csv"), *root.rglob("unresolved_identities.csv")]
        ):
            if any(parent in path.parents for parent in intake_roots):
                # The new source report already preserves every occurrence,
                # including genuine no-native claims. Do not collapse those
                # into the legacy empty-code key or raise a notification error.
                continue
            with path.open(newline="", encoding="utf-8-sig") as handle:
                for row in csv.DictReader(handle):
                    row["sex"] = (
                        row.get("sex")
                        or row.get("canonical_sex")
                        or row.get("event_sex", "")
                    )
                    if path.name == "unresolved_identities.csv":
                        row["status"] = "unresolved"
                    method = row.get("identity_match_method") or row.get("method", "")
                    key = (row.get("sex"), source_key(row))
                    if row.get("status") == "unresolved" or method in NEW_METHODS:
                        reviews.setdefault(
                            key, dict(row, reason=row.get("reason") or method or "unresolved")
                        )
                    elif method == "reviewed_alias":
                        matched.add(key)
    return list(reviews.values()), reports, matched


def accepted_provisionals(history_root, aliases):
    """Keep first-run newcomers visible even on subsequent no-change runs."""
    reviewed = set()
    if aliases and aliases.exists():
        with aliases.open(newline="", encoding="utf-8-sig") as handle:
            reviewed = {(r["sex"], r["fis_code"]) for r in csv.DictReader(handle)}
    found, historical = {}, {}
    nation_names = {}
    if history_root:
        nation_contract = (
            history_root.parent / "cross_country_world_cup_quotas_2027.json"
        )
        if nation_contract.is_file():
            nation_names = {
                r["code"]: r["name"]
                for r in json.loads(nation_contract.read_text())["nations"]
            }

    def nation(value):
        return nation_names.get(value.upper(), value).casefold()

    if history_root:
        for sex, filename in [("M", "men_chrono.csv"), ("L", "ladies_chrono.csv")]:
            path = history_root / filename
            if not path.exists():
                continue
            with path.open(newline="", encoding="utf-8-sig") as handle:
                for row in csv.DictReader(handle):
                    # The XC newcomer contract uses a seven-digit FIS code as
                    # provisional ID; legacy canonical IDs are separate integers.
                    code = row["ID"]
                    if len(code) < 7:
                        historical[(sex, code)] = (row["Skier"], row.get("Nation", ""))
                    if (
                        code.isdigit()
                        and len(code) == 7
                        and (sex, code) not in reviewed
                    ):
                        found[(sex, code)] = {
                            "sex": sex,
                            "fis_code": code,
                            "fis_name": row["Skier"],
                            "canonical_athlete_id": code,
                            "nation": row.get("Nation", ""),
                            "reason": "Accepted FIS-code newcomer has no reviewed historical alias",
                            "status": "provisional_newcomer",
                        }

    def comparable(name):
        return " ".join(
            sorted(
                unicodedata.normalize("NFKD", name)
                .encode("ascii", "ignore")
                .decode()
                .lower()
                .split()
            )
        )

    for (sex, _), row in found.items():
        row["suggestions"] = sorted(
            [
                {
                    "canonical_id": code,
                    "name": name,
                    "score": round(
                        SequenceMatcher(
                            None, comparable(row["fis_name"]), comparable(name)
                        ).ratio(),
                        3,
                    ),
                }
                for (history_sex, code), (name, country) in historical.items()
                if history_sex == sex and nation(country) == nation(row["nation"])
            ],
            key=lambda item: (-item["score"], item["canonical_id"]),
        )[:3]
        row["suggestions"] = [
            item for item in row["suggestions"] if item["score"] >= 0.65
        ]
    return list(found.values()), reviewed


def exclude_automatic_aliases(matched, aliases):
    if not aliases or not aliases.exists():
        return matched
    with aliases.open(newline="", encoding="utf-8-sig") as handle:
        automatic = {
            row["IBUId"]
            for row in csv.DictReader(handle)
            if row.get("reason") == "automatic official IBU debut identity"
        }
    return {
        (sex, source_id) for sex, source_id in matched if source_id not in automatic
    }


def api(endpoint, *, method="GET", payload=None):
    command = ["gh", "api", endpoint, "--method", method]
    if method == "GET":
        command += ["--paginate", "--slurp"]
    if payload is not None:
        command += ["--input", "-"]
    result = subprocess.run(
        command,
        input=json.dumps(payload) if payload is not None else None,
        capture_output=True,
        text=True,
        check=True,
    )
    return json.loads(result.stdout) if result.stdout.strip() else None


def sync_issues(repo, sport, reviews, matched, run_url):
    # Reuse existing email credentials; issues survive cache expiry and no-op runs.
    labels = [r for page in api(f"repos/{repo}/labels?per_page=100") for r in page]
    if not any(label["name"] == REVIEW_LABEL for label in labels):
        try:
            api(
                f"repos/{repo}/labels",
                method="POST",
                payload={
                    "name": REVIEW_LABEL,
                    "color": "D93F0B",
                    "description": "Athlete identities awaiting historical match or debut confirmation",
                },
            )
        except subprocess.CalledProcessError:
            labels = [
                r for page in api(f"repos/{repo}/labels?per_page=100") for r in page
            ]
            if not any(label["name"] == REVIEW_LABEL for label in labels):
                raise

    issues = [
        r
        for page in api(
            f"repos/{repo}/issues?state=all&labels={REVIEW_LABEL}&per_page=100"
        )
        for r in page
        if "pull_request" not in r
    ]
    indexed = {}
    for issue in issues:
        for line in (issue.get("body") or "").splitlines():
            if line.startswith("<!-- athlete-identity:"):
                indexed[
                    line.removeprefix("<!-- athlete-identity:").removesuffix(" -->")
                ] = issue
    for sex, code in matched:
        existing = indexed.get(f"{sport}/{sex}/{code}")
        if existing and existing["state"] == "open":
            api(
                f"repos/{repo}/issues/{existing['number']}",
                method="PATCH",
                payload={"state": "closed", "state_reason": "completed"},
            )
            existing["state"] = "closed"
    for row in reviews:
        key = review_key(sport, row)
        if key in indexed:
            # A closed debut stays reviewed; a fresh unresolved blocker does not.
            existing = indexed[key]
            if row.get("status") == "unresolved" or (row.get("queue_item_id") and row.get("status") == "canonical_pending"):
                body = (existing.get("body") or "").split("\n<!-- identity-last-seen -->", 1)[0]
                body += f"\n<!-- identity-last-seen -->\nUnresolved again: {run_url}\nReason: {row.get('reason', 'unresolved')}"
                api(f"repos/{repo}/issues/{existing['number']}", method="PATCH",
                    payload={"state": "open", "body": body})
                existing.update(state="open", body=body)
            continue
        name = row.get("fis_name") or row.get("official_name") or "Unknown athlete"
        body = "\n".join(
            [
                f"<!-- athlete-identity:{key} -->",
                f"Observed name: **{name}**",
                f"Sport / sex / source ID: `{key}`",
                f"Reason: {row.get('reason', 'unmatched')}",
                f"Canonical ID used: `{row.get('canonical_athlete_id') or row.get('local_id') or 'none'}`",
                f"First run: {run_url}",
                "",
                "Suggested historical matches (review only; never applied automatically):",
                *[
                    f"- {item['name']} — ID {item['canonical_id']}, similarity {item['score']}"
                    for item in row.get("suggestions", [])
                ],
                "",
                ("Review the shared source-qualified registry queue item; approve only an existing reviewed local binding, or reject/retry. "
                 "Identity, metadata, history and rating application are separate; no state seed or automatic alias is implied. "
                 f"Physical local binding: {row.get('canonical_local_id') or 'unknown'} / {row.get('source_role') or 'unknown'}; "
                 f"history={row.get('history_state')}; model={row.get('model_admission')}; "
                 f"source-report SHA256={row.get('evidence_report_sha256')}."
                 if row.get("queue_item_id") else
                 "Resolve by adding a reviewed source-ID alias and replaying affected ratings, "
                 "or confirm this is a real debut and close this issue. A name-only change does not repair Elo history."),
            ]
        )
        issue = api(
            f"repos/{repo}/issues",
            method="POST",
            payload={
                "title": f"[Identity review] {sport}: {name} ({key.rsplit('/', 1)[1]})",
                "body": body,
                "labels": [REVIEW_LABEL],
            },
        )
        indexed[key] = issue
    return [
        issue
        for key, issue in sorted(indexed.items())
        if key.startswith(sport + "/") and issue["state"] == "open"
    ]


def render(sport, as_of, status, run_url, reviews, reports, issues):
    lines = [
        f"Nordic Numbers daily results: {sport} through {as_of}",
        f"Run outcome: {status}",
        f"Run: {run_url}",
        "",
        f"Unmatched / automatic newcomers observed: {len(reviews)}",
    ]
    for report in reports:
        if report.get("native_counts_unknown"):
            lines += ["", "Prediction sections unavailable: dependent rating inputs are pending.",
                      "Native fields were not acquired for these sections; athlete counts and probabilities are unknown."]
            lines += [f"- {r['Sex']} {r['Distance']}: {r['reason']}" for r in report["pending_sections"]]
    for row in reviews:
        name = row.get("fis_name") or row.get("official_name", "Unknown")
        source = row.get("fis_code") or row.get("IBUId") or row.get("fis_competitor_id")
        lines += [
            f"- {name} ({row.get('sex')}, {source}): {row.get('reason', 'unmatched')}"
        ]
        lines += [
            f"  Possible history: {item['name']} / ID {item['canonical_id']}"
            for item in row.get("suggestions", [])
        ]
    lines += ["", f"Open identity reviews: {len(issues)}"]
    lines += [f"- {issue['title']}: {issue['html_url']}" for issue in issues]
    lines += ["", "Stage evidence:"] + [
        f"- {row['path']}: {row['status']}" for row in reports
    ]
    if not reports:
        lines += [
            "No evidence was produced. Do not interpret this as zero unmatched athletes."
        ]
    return "\n".join(lines) + "\n"


def validate_alpine_component_notice(report):
    # The standalone script must work from a clean repository-root invocation,
    # without an inherited PYTHONPATH or a pipelines-directory path injection.
    import sys
    repository = str(Path(__file__).resolve().parents[2])
    added = repository not in sys.path
    if added:
        sys.path.insert(0, repository)
    try:
        from pipelines.alpine_prediction_scope import validate_scope_receipt
        validate_scope_receipt(report, report["logical_date"])
    finally:
        if added:
            sys.path.remove(repository)
    if (report.get("status") != "unavailable" or report.get("selected_scheduled_events") != []
            or not report.get("pending_rating_events")):
        raise ValueError("component notice is not an honest all-held prediction product")


def validate_alpine_notification_sidecar(report, path):
    fields = ("sex", "fis_competitor_id", "fis_code", "fis_name", "fis_nation",
              "reason", "race_id", "source_url", "source_sha256")
    expected = []
    events = report.get("events")
    if not isinstance(events, list) or not events:
        raise ValueError("missing Alpine identity events")
    for event in events:
        for row in event["omitted_identities"]:
            expected.append(dict(row, race_id=event["race_id"],
                                 source_url=event["source_url"], source_sha256=event["source_sha256"]))
    def fact(row):
        candidates = row["candidate_identities"]
        if isinstance(candidates, str):
            candidates = json.loads(candidates)
        if not isinstance(candidates, list):
            raise ValueError("invalid Alpine review candidates")
        if any(key not in row for key in fields):
            raise ValueError("incomplete Alpine notification identity")
        return json.dumps({**{key: str(row[key]) for key in fields},
                           "candidate_identities": candidates}, sort_keys=True)
    def unique_event_keys(rows):
        keys = [(r["sex"], str(r["fis_competitor_id"]), str(r["race_id"])) for r in rows]
        if len(set(keys)) != len(keys):
            raise ValueError("duplicate Alpine event omission")
    sidecar = path.parent / "unresolved_identities.csv"
    with sidecar.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        if not set((*fields, "candidate_identities")) <= set(reader.fieldnames or []):
            raise ValueError("Alpine notification sidecar schema missing")
        observed = list(reader)
    unique_event_keys(expected)
    unique_event_keys(observed)
    if sorted(map(fact, expected)) != sorted(map(fact, observed)):
        raise ValueError("Alpine notification sidecar differs from omissions")


def validate_xc_daily_notification_sidecar(report, path):
    fields = ("sex", "fis_competitor_id", "fis_code", "fis_name", "fis_nation", "reason", "race_id", "source_url", "source_sha256")
    expected = []
    events = report.get("events")
    if not isinstance(events, list) or not events:
        raise ValueError("missing XC daily field evidence")
    for event in events:
        for row in event["omitted_identities"]:
            if (row.get("prediction_status") != "unknown" or row.get("omitted_from_prediction") is not True
                    or row.get("sex") != event["sex"] or row.get("race_id") != event["race_id"]
                    or row.get("source_url") != event["schedule"]["Startlist"]
                    or row.get("source_sha256") != event["source"]["sha256"]):
                raise ValueError("XC notification omission source differs")
            expected.append(row)
    def fact(row):
        candidates = row["candidate_identities"]
        if isinstance(candidates, str): candidates = json.loads(candidates)
        if not isinstance(candidates, list) or any(key not in row for key in fields):
            raise ValueError("invalid XC notification identity")
        if row["sex"] not in {"M", "L"} or not row["fis_competitor_id"] or not row["fis_name"]:
            raise ValueError("unqualified XC identity review")
        return json.dumps({**{key:str(row[key]) for key in fields},"candidate_identities":candidates},sort_keys=True)
    sidecar = path.parent / "unresolved_identities.csv"
    with sidecar.open(newline="",encoding="utf-8-sig") as handle:
        reader=csv.DictReader(handle)
        if not set((*fields,"candidate_identities")) <= set(reader.fieldnames or []):
            raise ValueError("XC notification sidecar schema missing")
        observed=list(reader)
    for rows in (expected, observed):
        keys=[(r["sex"],r["fis_competitor_id"],r["race_id"]) for r in rows]
        if len(set(keys))!=len(keys): raise ValueError("duplicate XC event omission")
    if (type(report.get("review_rows")) is not int or report["review_rows"]!=len(expected)
            or sorted(map(fact,expected))!=sorted(map(fact,observed))):
        raise ValueError("XC notification sidecar differs from event omissions")


def validate_expected_identity_evidence(paths, *, required_normalization=False, required_alpine=False, required_xc_daily=False):
    """Reconcile unique unresolved people while retaining distinct event omissions."""
    if required_xc_daily and not paths:
        raise ValueError("expected XC daily identity evidence was not declared")
    if required_alpine and not paths:
        raise ValueError("expected Alpine identity evidence was not declared")
    for path in paths:
        report = json.loads(path.read_text(encoding="utf-8"))
        if required_xc_daily and report.get("schema_version") != "nordicnumbers.cross-country-daily-field/v1":
            raise ValueError("expected XC daily field evidence schema missing")
        if report.get("schema_version") == "nordicnumbers.cross-country-daily-field/v1":
            if required_normalization or required_alpine:
                raise ValueError("unexpected XC evidence for another sport")
            validate_xc_daily_notification_sidecar(report, path)
            continue
        if report.get("schema_version") == "nordicnumbers.alpine-prediction-component-scope/v1":
            if not required_alpine:
                raise ValueError("Alpine component evidence supplied for another product")
            validate_alpine_component_notice(report)
            continue
        if required_alpine and report.get("schema_version") != "nordicnumbers.alpine-prediction-identity/v1":
            raise ValueError("expected Alpine identity evidence schema missing")
        if report.get("schema_version") == "nordicnumbers.alpine-prediction-identity/v1":
            if required_normalization:
                raise ValueError("expected NC normalization evidence schema missing")
            validate_alpine_notification_sidecar(report, path)
            continue
        if report.get("schema_version") not in {
            "nordicnumbers.nordic-combined-startlist-normalization/v1",
            "nordicnumbers.nordic-combined-startlist-normalization/v2",
        }:
            if required_normalization:
                raise ValueError("expected NC normalization evidence schema is missing")
            continue
        count = report.get("unresolved_identities")
        if type(count) is not int or count < 0:
            raise ValueError("invalid declared unresolved identity count")
        omissions = report.get("omissions", [])
        if not isinstance(omissions, list) or any(not isinstance(r, dict) for r in omissions):
            raise ValueError("invalid identity omissions")
        declared = [r for r in omissions if r.get("type") == "unresolved_identity"]
        facts, events, native_facts = set(), set(), {}
        for row in declared:
            fact = (row.get("sex"), row.get("fis_competitor_id"), row.get("fis_code"), row.get("fis_name"))
            key = (fact[0], row.get("event_kind"), row.get("race"), fact[1])
            if (fact[0] not in {"M", "L", "Mixed"} or not fact[1] or not fact[3]
                    or key in events or not row.get("event_kind") or not row.get("race")):
                raise ValueError("invalid or duplicate unresolved event omission")
            events.add(key)
            if fact[:2] in native_facts and native_facts[fact[:2]] != fact:
                raise ValueError("conflicting unresolved native identity facts")
            native_facts[fact[:2]] = fact
            facts.add(fact)
        if (declared or report.get("schema_version", "").endswith("/v2")) and len(facts) != count:
            raise ValueError("unresolved omission count mismatch")
        sidecar = path.parent / "unresolved_identities.csv"
        if count or sidecar.exists() or report.get("schema_version", "").endswith("/v2"):
            with sidecar.open(newline="", encoding="utf-8-sig") as handle:
                reader = csv.DictReader(handle)
                if (report.get("schema_version", "").endswith("/v2")
                        and not {"event_sex", "fis_competitor_id", "fis_code", "fis_name", "reason"} <= set(reader.fieldnames or [])):
                    raise ValueError("unresolved sidecar schema is missing")
                rows = list(reader)
            qualified = [(r.get("sex") or r.get("canonical_sex") or r.get("event_sex"), source_key(r)) for r in rows]
            observed = {(r.get("sex") or r.get("canonical_sex") or r.get("event_sex"),
                         r.get("fis_competitor_id"), r.get("fis_code"), r.get("fis_name")) for r in rows}
            if len(rows) != count or len(set(qualified)) != count:
                raise ValueError("unresolved sidecar count mismatch")
            if any(sex not in {"M", "L", "Mixed"} or not key for sex, key in qualified):
                raise ValueError("unresolved sidecar lacks qualified identities")
            if declared and observed != facts:
                raise ValueError("unresolved sidecar identities differ from omissions")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--sport", required=True)
    parser.add_argument("--as-of", required=True)
    parser.add_argument("--status", required=True)
    parser.add_argument("--root", action="append", type=Path, required=True)
    parser.add_argument("--history-root", type=Path)
    parser.add_argument("--aliases", type=Path)
    parser.add_argument("--ibu-aliases", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--phase", choices=("results", "predictions"), default="results")
    parser.add_argument("--expected-evidence", action="append", type=Path, default=[])
    parser.add_argument("--send", action="store_true")
    parser.add_argument("--sync-issues", action="store_true")
    args = parser.parse_args()
    repo = os.environ["GITHUB_REPOSITORY"]
    run_url = f"https://github.com/{repo}/actions/runs/{os.environ['GITHUB_RUN_ID']}"
    args.output.mkdir(parents=True, exist_ok=True)
    delivery = {"schema_version": "nordicnumbers.identity-notification/v1", "run_url": run_url,
                "phase": args.phase, "collection": "pending", "queue": "not_requested",
                "delivery": "not_requested", "complete": False}

    def record():
        target = args.output / "notification-status.json"
        temporary = target.with_suffix(".tmp")
        temporary.write_text(json.dumps(delivery, indent=2) + "\n")
        temporary.replace(target)

    record()  # A cancelled/failed notifier leaves a visible pending receipt.
    errors = []
    reviews, reports, matched = [], [], set()
    try:
        if any(not path.is_file() for path in args.expected_evidence):
            raise ValueError("expected identity evidence was not produced")
        validate_expected_identity_evidence(args.expected_evidence, required_normalization=(
            args.sport == "nordic-combined" and args.phase == "predictions"),
            required_alpine=(args.sport == "alpine" and args.phase == "predictions"),
            required_xc_daily=(args.sport == "cross-country" and args.phase == "predictions"))
        reviews, reports, matched = collect(args.root)
        accepted, reviewed = accepted_provisionals(args.history_root, args.aliases)
        matched |= reviewed
        matched = exclude_automatic_aliases(matched, args.ibu_aliases)
        by_key = {review_key(args.sport, row): row for row in accepted + reviews}
        reviews = [row for key, row in sorted(by_key.items())
                   if (row.get("sex"), source_key(row)) not in reviewed]
        delivery["collection"] = "complete"
        delivery["unresolved_or_review_rows"] = len(reviews)
    except (OSError, ValueError, KeyError, csv.Error) as error:
        delivery["collection"] = "failed"
        errors.append(f"Identity collection failed: {type(error).__name__}")
        reports.append({"path": "identity collector", "status": errors[-1]})
    record()
    issues = []
    if args.sync_issues and delivery["collection"] == "complete":
        delivery["queue"] = "pending"
        record()
        try:
            issues = sync_issues(repo, args.sport, reviews, matched, run_url)
            delivery["queue"] = "complete"
        except (subprocess.CalledProcessError, ValueError, KeyError, OSError) as error:
            delivery["queue"] = "failed"
            errors.append(f"Persistent identity queue update failed: {type(error).__name__}")
            reports.append({"path": "GitHub identity review queue", "status": errors[-1]})
        record()
    text = render(
        args.sport, args.as_of, args.status, run_url, reviews, reports, issues
    )
    if args.phase == "predictions":
        text = text.replace("daily results:", "prediction identity review:", 1)
    if delivery["collection"] != "complete":
        text = "IDENTITY EVIDENCE INCOMPLETE: counts are not a clean-field assertion.\n" + text
    (args.output / "digest.txt").write_text(text)
    (args.output / "identity-review.json").write_text(
        json.dumps(
            {"reviews": reviews, "open_issues": issues, "reports": reports}, indent=2
        )
        + "\n"
    )
    with Path(os.environ.get("GITHUB_STEP_SUMMARY", args.output / "summary.md")).open(
        "a"
    ) as handle:
        handle.write(text)
    if args.send:
        delivery["delivery"] = "pending"
        record()
        try:
            address = os.environ["FANTASYXC_EMAIL_ADDRESS"]
            send_digest(
                sender=address, recipient=address,
                password=os.environ["FANTASYXC_SMTP_PASSWORD"],
                subject=f"Nordic Numbers {args.sport} {args.phase} {args.as_of}: {args.status}; {len(reviews)} observed identity reviews",
                text_body=text, html_body="<pre>" + html.escape(text) + "</pre>",
            )
            delivery["delivery"] = "sent"
        except Exception as error:
            # Never log credentials or the SMTP exception body.
            delivery["delivery"] = "failed"
            errors.append(f"Identity notification delivery failed: {type(error).__name__}")
    delivery["complete"] = not errors
    delivery["errors"] = errors
    record()
    if errors:
        for error in errors:
            print(f"::error::{error}; see notification-status.json")
        raise RuntimeError("; ".join(errors))


if __name__ == "__main__":
    main()
