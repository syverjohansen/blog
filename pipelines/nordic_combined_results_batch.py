"""Replay acquired NC events chronologically using the existing guarded stages."""
from __future__ import annotations

import argparse
import csv
import hashlib
import importlib.util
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


def run_batch(*, source: Path, results: Path, output: Path, receipt_dir: Path, runner=subprocess.run,
              historical_metadata_receipt: Path | None = None,
              historical_metadata_sha256: str | None = None):
    source, output = source.resolve(), output.resolve()
    if output.exists() or source == output or source in output.parents:
        raise ValueError("batch output must be new and outside the source checkout")
    with results.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        fields, rows = list(reader.fieldnames or []), list(reader)
    batches = events(rows)  # Validate the whole batch before changing accepted data.
    receipt_args = []
    historical_event = None
    if bool(historical_metadata_receipt) != bool(historical_metadata_sha256):
        raise ValueError("historical receipt and external SHA required together")
    if historical_metadata_receipt is not None:
        module_path = source / "nordic_combined_historical_metadata.py"
        spec = importlib.util.spec_from_file_location("nc_batch_metadata_authority", module_path)
        authority = importlib.util.module_from_spec(spec); spec.loader.exec_module(authority)
        historical = authority.load_receipt(historical_metadata_receipt, historical_metadata_sha256)
        historical_event = historical["event"]
        selected = [member for key, members in batches for member in members
                    if all(member.get(k) == v for k, v in historical_event.items())]
        if not selected:
            raise ValueError("historical receipt event not present in batch")
        shared = source.parents[1] / "ski/polars"
        sys.path.insert(0, str(shared))
        try:
            from cross_country_athlete_registry import load_provider_bindings
            bindings = load_provider_bindings(source / "excel365/athlete_registry.csv", sector="NK")
        finally:
            sys.path.remove(str(shared))
        seen = set()
        for member in selected:
            descriptor = authority.select(historical, member, bindings)
            if descriptor is not None:
                seen.add(descriptor["native"])
        if seen != {d["native"] for d in historical["descriptors"]}:
            raise ValueError("historical receipt descriptor missing from exact event")
        receipt_args = ["--historical-metadata-receipt", historical_metadata_receipt,
                        "--historical-metadata-sha256", historical_metadata_sha256]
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
            use_metadata = historical_event is not None and all(members[0].get(k) == v for k, v in historical_event.items())
            event_receipt = receipt_args if use_metadata else []
            replay_authority = [*event_receipt, "--athlete-registry", source / "excel365/athlete_registry.csv"] if use_metadata else []
            event_teams = list(teams)
            if key[1] == "Mixed" and key[4] == "team":
                event_teams += ["--mixed-team-history", accepted / "mixed_team_chrono.csv"]
            run("nordic_combined_results_identity.py", "--results", raw, *common,
                "--aliases", source / "nordic_combined_results_identity_aliases.csv",
                "--athlete-registry", source / "excel365/athlete_registry.csv",
                *event_receipt, "--output-dir", folder / "identity")
            identity_report = json.loads((folder / "identity/identity_report.json").read_text())
            if identity_report.get("status") != "mapped":
                raise ValueError(f"identity resolution blocked for event {key}; see {folder / 'identity'}")
            mapped = folder / "identity/mapped_results.csv"
            run("nordic_combined_results_replay.py", "--mapped-results", mapped, *common, *event_teams,
                *replay_authority, "--season", season, "--output-dir", folder / "replay")
            replay = folder / "replay/replay_report.json"
            run("nordic_combined_results_promote.py", "--replay-report", replay,
                "--expected-report-sha256", digest(replay), "--mapped-results", mapped, *common, *event_teams,
                *replay_authority, "--expected-season", season, "--output-dir", folder / "promotion")
            promotion = folder / "promotion/report.json"
            receipt = receipt_dir / f"{season}-{key[0]}-{key[1]}-{key[3]}-{key[4]}-results.json"
            run("nordic_combined_results_apply.py", "--promotion-report", promotion,
                "--expected-report-sha256", digest(promotion), "--accepted-dir", accepted,
                *replay_authority, "--approve-season", season, "--backup-root", folder / "backups", "--receipt", receipt)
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
    parser.add_argument("--historical-metadata-receipt", type=Path)
    parser.add_argument("--historical-metadata-sha256")
    print(json.dumps(run_batch(**vars(parser.parse_args())), indent=2))


if __name__ == "__main__":
    main()
