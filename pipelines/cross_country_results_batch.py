"""Order isolated XC result batches before invoking the unchanged Ski workers.

Each worker still owns acquisition, identity, Elo replay and promotion checks.
Only proven non-interleaving batches may be staged here. Interleaved gaps need
a unified chronological replay; they must never be forced through append gates.
"""
from __future__ import annotations

import argparse
import csv
from dataclasses import asdict
from datetime import date, datetime
import hashlib
import importlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


class BatchError(ValueError):
    pass


def digest(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as handle:
        for block in iter(lambda: handle.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def regular(path: Path) -> Path:
    if path.is_symlink() or not path.is_file():
        raise BatchError(f"missing/nonregular batch input: {path}")
    return path


def plan_order(individual: list[dict], team: list[dict], as_of: date) -> dict:
    """Derive a safe whole-worker order without changing either rating law."""
    by_sex = {"M": [], "L": []}
    seen = set()
    for kind, events in (("individual", individual), ("team", team)):
        for event in events:
            sex = event["sex"]
            day = date.fromisoformat(event["date"])
            season, race = event["season"], event["race"]
            if (sex not in by_sex or day > as_of or type(season) is not int
                    or type(race) is not int or race <= 0):
                raise BatchError("invalid/future missing-event identity")
            key = (sex, season, race)
            if key in seen:
                raise BatchError("duplicate/colliding individual and team event")
            seen.add(key)
            by_sex[sex].append({"kind": kind, "date": str(day), "season": season, "race": race})
    required_orders = set()
    if len({e["season"] for events in by_sex.values() for e in events}) > 1:
        raise BatchError("multiple seasons require separate verified replay")
    for sex, events in by_sex.items():
        events.sort(key=lambda e: (e["date"], e["race"]))
        if len({e["season"] for e in events}) > 1:
            raise BatchError("multiple seasons require separate verified replay")
        if any(a["race"] >= b["race"] for a, b in zip(events, events[1:])):
            raise BatchError("race numbers conflict with chronological event order")
        groups = []
        for event in events:
            if not groups or groups[-1] != event["kind"]:
                groups.append(event["kind"])
        if len(groups) > 2:
            raise BatchError(f"{sex}: interleaved gaps require unified chronological replay")
        if len(groups) == 2:
            required_orders.add(tuple(groups))
    if len(required_orders) > 1:
        raise BatchError("sex-specific batch orders conflict; unified replay required")
    order = list(next(iter(required_orders), ("individual", "team")))
    return {"schema_id": "nordicnumbers.xc-results-batch/v1", "as_of": str(as_of),
            "order": order, "events": by_sex, "rating_rules_changed": False}


def discover(source: Path, as_of: date) -> dict:
    # The workflow resolves and checks out an exact accepted Ski revision.
    sys.path.insert(0, str(source))
    individual = importlib.import_module("cross_country_results_gap")
    team = importlib.import_module("cross_country_team_event_audit")
    for module in (individual, team):
        if Path(module.__file__).resolve().parent != source:
            raise BatchError("result audit imported from another source revision")
    a = individual.audit_results(source / "excel365/races.csv",
        source / "excel365/men_chrono.csv", source / "excel365/ladies_chrono.csv", as_of)
    b = team.audit_team_events(schedule=source / "excel365/races.csv",
        men_relay_chrono=source / "relay/excel365/men_relay_chrono.csv",
        ladies_relay_chrono=source / "relay/excel365/ladies_relay_chrono.csv",
        team_sprint_chrono=source / "relay/excel365/team_sprint_chrono.csv", as_of=as_of)
    plan = plan_order([asdict(e) for e in a.missing], [asdict(e) for e in b.missing], as_of)
    plan["accepted_prefix_metadata"] = validate_prefix_order(source, plan)
    return plan


def validate_prefix_order(source: Path, plan: dict) -> dict:
    """Reject a genuinely historical gap before fetching or calculating Elo."""
    ends = {}
    for sex, name in (("M", "men_chrono.csv"), ("L", "ladies_chrono.csv")):
        events = plan["events"][sex]
        if not events:
            continue
        first = events[0]
        latest_date = None
        latest_race = 0
        with regular(source / "excel365" / name).open(newline="", encoding="utf-8-sig") as handle:
            for row in csv.DictReader(handle):
                if row.get("Event") == "Offseason" or row.get("Race") == "0":
                    continue
                season = int(row["Season"])
                if season > first["season"]:
                    raise BatchError("accepted competition is later than the replay season")
                if season != first["season"]:
                    continue
                raw = row["Date"]
                day = date.fromisoformat(raw[:10])
                if len(raw) != 10:
                    if raw[10] not in {"T", " "}:
                        raise BatchError("invalid accepted history timestamp")
                    datetime.fromisoformat(raw)
                race = int(row["Race"])
                if row.get("Sex") != sex or race <= 0:
                    raise BatchError("invalid accepted sex/race metadata")
                latest_date = max(latest_date or day, day)
                latest_race = max(latest_race, race)
        if (latest_race >= first["race"] or
                (latest_date is not None and latest_date > date.fromisoformat(first["date"]))):
            raise BatchError(f"{sex}: accepted history is already past the first gap; historical replay required")
        ends[sex] = {"season": first["season"], "latest_race": latest_race,
                     "latest_date": str(latest_date) if latest_date else None}
    return ends


def targets(source: Path, kind: str) -> dict[str, Path]:
    result = {name: source / "excel365" / name for name in ("men_chrono.csv", "ladies_chrono.csv")}
    if kind == "team":
        result.update({name: source / "relay/excel365" / name for name in
                       ("men_relay_chrono.csv", "ladies_relay_chrono.csv", "team_sprint_chrono.csv")})
    return result


def stage_promotion(source: Path, output: Path, kind: str) -> list[dict]:
    report = json.loads(regular(output / "promotion/report.json").read_text())
    schema = ("nordicnumbers.cross-country-team-results-promotion/v1" if kind == "team"
              else "nordicnumbers.cross-country-results-promotion/v1")
    if (report.get("schema_version") != schema or report.get("status") != "promotion_candidate"
            or report.get("accepted_files_modified") is not False):
        raise BatchError("worker did not produce an isolated promotion candidate")
    destinations = targets(source, kind)
    items = report.get("outputs", [])
    names = [item.get("output_file") for item in items]
    if len(names) != len(set(names)) or set(names) != set(destinations):
        raise BatchError("incomplete/duplicate promotion set")
    # Verify the entire set before touching the disposable workflow checkout.
    for item in items:
        name = item["output_file"]
        before, candidate = regular(destinations[name]), regular(output / "promotion" / name)
        if (item.get("historical_bytes_preserved") is not True
                or digest(before) != item.get("source_sha256")
                or digest(candidate) != item.get("output_sha256")):
            raise BatchError(f"promotion preimage/output changed: {name}")
        with before.open("rb") as old, candidate.open("rb") as new:
            for block in iter(lambda: old.read(1024 * 1024), b""):
                if new.read(len(block)) != block:
                    raise BatchError(f"protected history prefix changed: {name}")
    staged = []
    for item in items:
        name = item["output_file"]
        atomic_copy(output / "promotion" / name, destinations[name])
        staged.append({"file": name, "sha256": digest(destinations[name])})
    return staged


def atomic_copy(source: Path, destination: Path) -> None:
    regular(source)
    if destination.is_symlink():
        raise BatchError("symlink staging destination")
    with tempfile.NamedTemporaryFile(dir=destination.parent, delete=False) as handle:
        temporary = Path(handle.name)
    try:
        shutil.copyfile(source, temporary)
        temporary.replace(destination)
    finally:
        temporary.unlink(missing_ok=True)


def command(source: Path, output: Path, kind: str, as_of: date,
            ledger: Path | None) -> list[str]:
    common = ["--schedule", "excel365/races.csv", "--men-chrono", "excel365/men_chrono.csv",
              "--ladies-chrono", "excel365/ladies_chrono.csv"]
    if kind == "individual":
        worker = "cross_country_results_update.py"
        args = ["--men-reference-history", "relay/excel365/men_chrono.csv",
                "--ladies-reference-history", "relay/excel365/ladies_chrono.csv",
                "--archive-root", "excel365"]
        if ledger is not None:
            ledger = ledger.resolve()
            regular(ledger)
            args += ["--prediction-ledger", str(ledger)]
    else:
        worker = "cross_country_team_results_update.py"
        args = ["--men-relay-chrono", "relay/excel365/men_relay_chrono.csv",
                "--ladies-relay-chrono", "relay/excel365/ladies_relay_chrono.csv",
                "--team-sprint-chrono", "relay/excel365/team_sprint_chrono.csv"]
    regular(source / worker)
    return [sys.executable, str(source / worker), *common, *args,
            "--aliases", "excel365/fis_identity_aliases.csv", "--as-of", str(as_of),
            "--output-root", str(output), "--allow-network"]


def run(args) -> dict:
    source = args.source.resolve()
    output = args.output.resolve()
    roots = {"individual": args.individual_root.resolve(), "team": args.team_root.resolve()}
    all_roots = [output, *roots.values()]
    for path in all_roots:
        if path == source or source in path.parents:
            raise BatchError("batch outputs must be outside the source checkout")
    if any(a == b or a in b.parents or b in a.parents
           for i, a in enumerate(all_roots) for b in all_roots[i + 1:]):
        raise BatchError("batch output directories overlap")
    output.mkdir(parents=True, exist_ok=True)
    with (output / "attempt.json").open("x") as handle:
        json.dump({"source": str(source), "as_of": str(args.as_of), "no_automatic_retry": True}, handle)
    report = {"status": "planning", "workers": [], "published": False}
    try:
        plan = discover(source, args.as_of)
        (output / "plan.json").write_text(json.dumps(plan, indent=2) + "\n")
        if any(path.exists() for path in roots.values()):
            raise BatchError("worker output already exists; do not rerun accepted/failed work")
        report["plan"] = plan
        for kind in plan["order"]:
            cmd = command(source, roots[kind], kind, args.as_of, args.prediction_ledger)
            record = {"kind": kind, "command": cmd, "status": "started"}
            report["workers"].append(record)
            (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
            with (output / (kind + ".log")).open("w") as log:
                subprocess.run(cmd, cwd=source, stdout=log, stderr=subprocess.STDOUT, check=True, timeout=900)
            worker = json.loads(regular(roots[kind] / "report.json").read_text())
            schema = ("nordicnumbers.cross-country-team-results-update/v1" if kind == "team"
                      else "nordicnumbers.cross-country-results-update/v1")
            if worker.get("schema_version") != schema or worker.get("as_of") != str(args.as_of):
                raise BatchError("worker receipt has wrong source kind or results cutoff")
            status = worker.get("status")
            if status == "candidate":
                record["staged"] = stage_promotion(source, roots[kind], kind)
                if kind == "individual":
                    atomic_copy(roots[kind] / "identity/fis_identity_registry.csv",
                                source / "excel365/fis_identity_registry.csv")
                    qualification = roots[kind] / "acquisition/qualification_results.json"
                    if qualification.exists():
                        merged = output / "qualification_merged.json"
                        subprocess.run([sys.executable, str(source / "cross_country_qualification_results.py"),
                            "--merge-candidate", str(regular(qualification)), "--accepted",
                            str(source / "excel365/qualification_results.json"), "--output", str(merged)],
                            cwd=source, check=True, timeout=60)
                        atomic_copy(merged, source / "excel365/qualification_results.json")
            elif status != "no_changes":
                raise BatchError(f"unexpected {kind} worker status: {status}")
            record["status"] = status
        report["status"] = "staged"
        statuses = {r["kind"]: r["status"] for r in report["workers"]}
        if args.github_output:
            with args.github_output.open("a") as handle:
                for kind in ("individual", "team"):
                    handle.write(f"{kind}_status={statuses[kind]}\n")
        return report
    except Exception as exc:
        report.update(status="failed", error=f"{type(exc).__name__}: {exc}")
        raise
    finally:
        (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("source", "individual-root", "team-root", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--as-of", type=date.fromisoformat, required=True)
    parser.add_argument("--prediction-ledger", type=Path)
    parser.add_argument("--github-output", type=Path)
    args = parser.parse_args()
    print(json.dumps(run(args), indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
