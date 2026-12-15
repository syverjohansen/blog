"""Replay acquired NC events chronologically using the existing guarded stages."""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import subprocess
import sys
from collections import defaultdict
from datetime import date
from pathlib import Path

EVENT_FIELDS = ("date", "sex", "season", "race", "event_kind", "race_type", "championship")


def events(rows):
    grouped = defaultdict(list)
    signatures = {}
    for row in rows:
        key = tuple(row[field] for field in EVENT_FIELDS)
        day, sex, season, race, kind, race_type, championship = key
        date.fromisoformat(day)
        if int(race) < 1 or int(season) < 1900:
            raise ValueError(f"invalid event key: {key}")
        individual = sex in {"M", "L"} and kind == "individual" and race_type in {
            "Individual", "Individual Compact", "IndividualCompact", "Mass Start", "Sprint"}
        mens_team = sex in {"M", "Mixed"} and kind == "team" and race_type == "Team"
        team_sprint = sex in {"M", "Mixed"} and kind == "team_sprint" and race_type == "Team Sprint"
        if championship not in {"0", "1"} or not (individual or mens_team or team_sprint):
            raise ValueError(f"unsupported Nordic-combined hosted replay event: {key}")
        identity = key[:5]
        if identity in signatures and signatures[identity] != key:
            raise ValueError(f"inconsistent event metadata: {key}")
        signatures[identity] = key
        grouped[key].append(row)
    if not grouped or len(grouped) > 64 or len({key[2] for key in grouped}) != 1:
        raise ValueError("batch requires 1–64 supported events in one season")
    return sorted(grouped.items(), key=lambda item: (item[0][0], int(item[0][3]), item[0][1]))


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def run_batch(*, source: Path, results: Path, output: Path, receipt_dir: Path, runner=subprocess.run):
    source, output = source.resolve(), output.resolve()
    if output.exists() or source == output or source in output.parents:
        raise ValueError("batch output must be new and outside the source checkout")
    with results.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        fields, rows = list(reader.fieldnames or []), list(reader)
    batches = events(rows)  # Validate the whole batch before changing accepted data.
    output.mkdir(parents=True)
    accepted = source / "relay/excel365"
    report = {"schema_version": "nordicnumbers.nc-results-batch/v1", "status": "running",
              "input_sha256": digest(results), "event_count": len(batches), "accepted": []}
    def save():
        (output / "report.json").write_text(json.dumps(report, indent=2) + "\n")
    def run(script, *args):
        runner([sys.executable, str(source / script), *map(str, args)], cwd=source, check=True)
    common = ["--men-history", accepted / "men_chrono.csv", "--ladies-history", accepted / "ladies_chrono.csv",
              "--men-reference-history", source / "excel365/all_M.csv",
              "--ladies-reference-history", source / "excel365/all_L.csv"]
    teams = ["--team-history", accepted / "men_team_chrono.csv", "--team-sprint-history", accepted / "team_sprint_chrono.csv"]
    try:
        for index, (key, members) in enumerate(batches, 1):
            folder = output / f"event-{index:03d}"
            folder.mkdir()
            (folder / "acquired").mkdir()
            raw = folder / "acquired/results.csv"
            with raw.open("w", newline="", encoding="utf-8") as handle:
                writer = csv.DictWriter(handle, fields); writer.writeheader(); writer.writerows(members)
            season = key[2]
            event_teams = list(teams)
            if key[1] == "Mixed" and key[4] == "team":
                event_teams += ["--mixed-team-history", accepted / "mixed_team_chrono.csv"]
            run("nordic_combined_results_identity.py", "--results", raw, *common,
                "--aliases", source / "nordic_combined_results_identity_aliases.csv",
                "--athlete-registry", source / "excel365/athlete_registry.csv",
                "--output-dir", folder / "identity")
            identity_report = json.loads((folder / "identity/identity_report.json").read_text())
            if identity_report.get("status") != "mapped":
                raise ValueError(f"identity resolution blocked for event {key}; see {folder / 'identity'}")
            mapped = folder / "identity/mapped_results.csv"
            run("nordic_combined_results_replay.py", "--mapped-results", mapped, *common, *event_teams,
                "--season", season, "--output-dir", folder / "replay")
            replay = folder / "replay/replay_report.json"
            run("nordic_combined_results_promote.py", "--replay-report", replay,
                "--expected-report-sha256", digest(replay), "--mapped-results", mapped, *common, *event_teams,
                "--expected-season", season, "--output-dir", folder / "promotion")
            promotion = folder / "promotion/report.json"
            receipt = receipt_dir / f"{season}-{key[0]}-{key[1]}-{key[3]}-{key[4]}-results.json"
            run("nordic_combined_results_apply.py", "--promotion-report", promotion,
                "--expected-report-sha256", digest(promotion), "--accepted-dir", accepted,
                "--approve-season", season, "--backup-root", folder / "backups", "--receipt", receipt)
            report["accepted"].append({"event": dict(zip(EVENT_FIELDS, key)), "receipt": str(receipt)})
            save()
        report["status"] = "accepted"
    except Exception as exc:
        report["status"] = "blocked"
        report["error"] = str(exc)
        raise
    finally:
        save()
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", type=Path, required=True)
    parser.add_argument("--results", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--receipt-dir", type=Path, required=True)
    print(json.dumps(run_batch(**vars(parser.parse_args())), indent=2))


if __name__ == "__main__":
    main()
