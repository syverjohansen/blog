"""Validate a ski weekend bundle and materialize isolated model inputs.

This consumer does not run the model or publish. It verifies the checksummed
``nordicnumbers.cross-country-weekend-inputs/v1`` boundary and translates the
event-level athlete rows into the per-gender participation matrix expected by
the existing weekly prediction model.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import os
import shutil
import tempfile
from collections import defaultdict
from datetime import date
from pathlib import Path
from typing import Any
from pipelines.cross_country_source_identity_curation import validate_inspection_markers, inspection_markers
from urllib.parse import parse_qs, urlparse

BUNDLE_SCHEMA = "nordicnumbers.cross-country-weekend-inputs/v1"
RUNTIME_SCHEMA = "nordicnumbers.cross-country-weekend-runtime/v1"
SCHEDULE_FIELDS = (
    "Date",
    "Race_Date",
    "Startlist",
    "Sex",
    "City",
    "Country",
    "Distance",
    "Technique",
    "MS",
    "Period",
    "Pursuit",
    "Stage",
    "Final_Climb",
    "Elevation",
    "Race",
    "Championship",
)
STARTLIST_FIELDS = (
    "group_date",
    "race_date",
    "race_id",
    "sex",
    "city",
    "country",
    "distance",
    "technique",
    "canonical_athlete_id",
    "canonical_name",
    "canonical_nation",
    "fis_competitor_id",
    "fis_code",
    "identity_match_method",
    "selection_status",
    "source_mode",
    "source_url",
    "source_sha256",
)
QUOTA_SOURCE_FIELDS = (
    "quota_contract_version",
    "base_nation_quota",
    "shared_event_quota",
    "personal_quota",
    "personal_start_right",
    "is_host_nation",
    "team_event_weekend_exception",
    "max_nation_starters",
)
QUOTA_RUNTIME_FIELDS = (
    "Quota_Contract_Version",
    "Base_Nation_Quota",
    "Shared_Event_Quota",
    "Personal_Quota",
    "Personal_Start_Right",
    "Is_Host_Nation",
    "Team_Event_Weekend_Exception",
    "Max_Nation_Starters",
)
ELO_STREAMS = (
    "Elo",
    "Distance_Elo",
    "Distance_C_Elo",
    "Distance_F_Elo",
    "Sprint_Elo",
    "Sprint_C_Elo",
    "Sprint_F_Elo",
    "Classic_Elo",
    "Freestyle_Elo",
)
SHADOW_RATING_VALUE_FIELDS = (
    "rating_source",
    "rating_as_of_date",
    "rating_k_factor",
    *ELO_STREAMS,
)
SHADOW_RATING_FIELDS = (*STARTLIST_FIELDS, *SHADOW_RATING_VALUE_FIELDS)
SHADOW_RATING_QUOTA_FIELDS = (
    *STARTLIST_FIELDS,
    *QUOTA_SOURCE_FIELDS,
    *SHADOW_RATING_VALUE_FIELDS,
)
SHADOW_RATING_SCHEMA = "nordicnumbers.cross-country-prediction-elo-shadow/v1"


class WeekendConsumerError(RuntimeError):
    """A weekend bundle cannot be safely passed to the prediction model."""


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _read_csv(path: Path) -> tuple[tuple[str, ...], list[dict[str, str]]]:
    try:
        with path.open(newline="", encoding="utf-8-sig") as handle:
            reader = csv.DictReader(handle)
            return tuple(reader.fieldnames or ()), [dict(row) for row in reader]
    except OSError as exc:
        raise WeekendConsumerError(f"cannot read bundle file {path}: {exc}") from exc


def _race_id(url: str) -> str:
    race_ids = parse_qs(urlparse(url).query).get("raceid", [])
    if len(race_ids) != 1 or not race_ids[0].isdigit():
        raise WeekendConsumerError(f"invalid schedule startlist URL: {url!r}")
    return race_ids[0]


def _load_report(bundle_dir: Path, *, participation_only: bool = False) -> dict[str, Any]:
    path = bundle_dir / "report.json"
    try:
        report = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise WeekendConsumerError(f"cannot read bundle report: {exc}") from exc
    validate_inspection_markers(report,participation_only)
    if report.get("schema_version") != BUNDLE_SCHEMA:
        raise WeekendConsumerError("unsupported weekend bundle schema")
    if report.get("status") != "candidate":
        raise WeekendConsumerError(
            f"weekend bundle is not a candidate: {report.get('status')!r}"
        )
    if report.get("publication") != {"status": "disabled"}:
        raise WeekendConsumerError("source bundle must keep publication disabled")
    return report


def _verify_outputs(bundle_dir: Path, report: dict[str, Any]) -> None:
    outputs = report.get("outputs")
    if not isinstance(outputs, dict):
        raise WeekendConsumerError("bundle report has no output checksums")
    expected_names = {"schedule.csv", "men_startlist.csv", "ladies_startlist.csv"}
    if set(outputs) != expected_names:
        raise WeekendConsumerError("bundle report output set is incomplete")
    for name in sorted(expected_names):
        metadata = outputs[name]
        path = bundle_dir / name
        try:
            content = path.read_bytes()
        except OSError as exc:
            raise WeekendConsumerError(
                f"cannot read bundle output {name}: {exc}"
            ) from exc
        if not isinstance(metadata, dict) or metadata.get("sha256") != _sha256(content):
            raise WeekendConsumerError(f"bundle checksum mismatch: {name}")
        observed_rows = max(0, content.count(b"\n") - 1)
        if metadata.get("rows") != observed_rows:
            raise WeekendConsumerError(f"bundle row count mismatch: {name}")


def _validate_schedule(
    bundle_dir: Path, logical_date: date
) -> tuple[list[dict[str, str]], dict[tuple[str, str], int]]:
    fields, rows = _read_csv(bundle_dir / "schedule.csv")
    if fields != SCHEDULE_FIELDS:
        raise WeekendConsumerError(f"unexpected schedule fields: {fields}")
    if not rows:
        raise WeekendConsumerError("candidate bundle has no normal-weekend races")
    event_order: dict[tuple[str, str], int] = {}
    sex_counts: dict[str, int] = defaultdict(int)
    for row in rows:
        if row["Date"] != logical_date.strftime("%m/%d/%Y"):
            raise WeekendConsumerError(
                "schedule group date does not match logical date"
            )
        sex = row["Sex"]
        if sex not in {"M", "L"}:
            raise WeekendConsumerError(f"unsupported schedule sex: {sex!r}")
        if row["Distance"] in {"Rel", "Ts"} or row["Stage"] == "1":
            raise WeekendConsumerError("specialized race entered normal-weekend bundle")
        race_id = _race_id(row["Startlist"])
        key = (sex, race_id)
        if key in event_order:
            raise WeekendConsumerError(f"duplicate schedule race: {sex}/{race_id}")
        sex_counts[sex] += 1
        event_order[key] = sex_counts[sex]
    return rows, event_order


def _validate_startlists(
    bundle_dir: Path,
    logical_date: date,
    event_order: dict[tuple[str, str], int],
    expected_modes: dict[tuple[str, str], str],
) -> tuple[
    dict[str, list[dict[str, str]]], dict[tuple[str, str], str], bool
]:
    by_sex: dict[str, list[dict[str, str]]] = {}
    seen: set[tuple[str, str, str]] = set()
    quota_groups: dict[tuple[str, str, str], tuple[str, ...]] = {}
    quota_contract_enabled: bool | None = None
    for sex, filename in (("M", "men_startlist.csv"), ("L", "ladies_startlist.csv")):
        fields, rows = _read_csv(bundle_dir / filename)
        has_quota_contract = fields == (*STARTLIST_FIELDS, *QUOTA_SOURCE_FIELDS)
        if fields != STARTLIST_FIELDS and not has_quota_contract:
            raise WeekendConsumerError(f"unexpected startlist fields: {filename}")
        if quota_contract_enabled is None:
            quota_contract_enabled = has_quota_contract
        elif quota_contract_enabled != has_quota_contract:
            raise WeekendConsumerError("quota contract is missing from one startlist")
        by_sex[sex] = rows
        for row in rows:
            race_id = row["race_id"]
            key = (sex, race_id)
            athlete_id = row["canonical_athlete_id"].strip()
            if row["sex"] != sex or key not in event_order:
                raise WeekendConsumerError(
                    f"startlist row does not match schedule: {sex}/{race_id}"
                )
            if row["group_date"] != logical_date.isoformat():
                raise WeekendConsumerError(
                    "startlist group date does not match logical date"
                )
            if not athlete_id or not row["canonical_name"].strip():
                raise WeekendConsumerError(
                    "startlist row has incomplete canonical identity"
                )
            identity = (sex, race_id, athlete_id)
            if identity in seen:
                raise WeekendConsumerError(f"duplicate startlist athlete: {identity}")
            seen.add(identity)
            if has_quota_contract:
                try:
                    base = int(row["base_nation_quota"])
                    shared = int(row["shared_event_quota"])
                    personal = int(row["personal_quota"])
                    host = int(row["is_host_nation"])
                    team = int(row["team_event_weekend_exception"])
                    maximum = int(row["max_nation_starters"])
                except ValueError as exc:
                    raise WeekendConsumerError(
                        f"invalid quota assignment: {sex}/{race_id}/{athlete_id}"
                    ) from exc
                if (
                    not row["quota_contract_version"].strip()
                    or base not in {2, 3, 4, 5, 6}
                    or shared < base
                    or shared > maximum
                    or personal not in {0, 1}
                    or host not in {0, 1}
                    or team not in {0, 1}
                    or maximum != 10
                    or bool(row["personal_start_right"].strip()) != bool(personal)
                ):
                    raise WeekendConsumerError(
                        f"invalid quota assignment: {sex}/{race_id}/{athlete_id}"
                    )
                quota_group = (sex, race_id, row["canonical_nation"])
                shared_assignment = tuple(
                    row[field]
                    for field in (
                        "quota_contract_version",
                        "base_nation_quota",
                        "shared_event_quota",
                        "is_host_nation",
                        "team_event_weekend_exception",
                        "max_nation_starters",
                    )
                )
                previous_assignment = quota_groups.setdefault(
                    quota_group, shared_assignment
                )
                if previous_assignment != shared_assignment:
                    raise WeekendConsumerError(
                        f"inconsistent nation quota assignment: {quota_group}"
                    )
            mode = row["source_mode"]
            status = row["selection_status"]
            expected_mode = expected_modes[key]
            if expected_mode == "official_fis_startlist":
                if mode != expected_mode:
                    raise WeekendConsumerError(
                        f"event mixes source modes: {sex}/{race_id} contains {mode!r}"
                    )
                if status != "confirmed" or not row["fis_competitor_id"].strip():
                    raise WeekendConsumerError(
                        "official startlist row is not confirmed"
                    )
            elif expected_mode == "latest_season_fallback":
                if (
                    mode != expected_mode
                    or status != "candidate_pool"
                    or row["fis_competitor_id"].strip()
                ):
                    raise WeekendConsumerError("fallback startlist row is mislabelled")
            elif expected_mode == "announced_roster_overlay":
                allowed = {
                    "latest_season_fallback": "candidate_pool",
                    "announced_weekend_pool": "candidate_pool",
                    "announced_roster_evidence": "announced",
                }
                competitor_id = row["fis_competitor_id"].strip()
                fis_code = row["fis_code"].strip()
                invalid_prediction_identity = bool(competitor_id) != bool(fis_code)
                if competitor_id and not competitor_id.isdigit():
                    invalid_prediction_identity = True
                if mode == "latest_season_fallback" and competitor_id:
                    invalid_prediction_identity = True
                if (
                    mode not in allowed
                    or status != allowed[mode]
                    or invalid_prediction_identity
                ):
                    raise WeekendConsumerError(
                        "announced roster overlay row is mislabelled"
                    )
            else:
                raise WeekendConsumerError(
                    f"unsupported event source mode: {expected_mode!r}"
                )
    observed_events = {
        (row["sex"], row["race_id"])
        for rows in by_sex.values()
        for row in rows
    }
    missing_events = sorted(set(event_order) - observed_events)
    if missing_events:
        raise WeekendConsumerError(
            f"startlist rows missing for events: {missing_events}"
        )
    return (
        by_sex,
        expected_modes,
        bool(quota_contract_enabled),
    )


def _event_modes(
    report: dict[str, Any], event_order: dict[tuple[str, str], int]
) -> dict[tuple[str, str], str]:
    events = report.get("events")
    if not isinstance(events, list):
        raise WeekendConsumerError("bundle report is missing event decisions")
    modes: dict[tuple[str, str], str] = {}
    allowed = {
        "official_fis_startlist",
        "latest_season_fallback",
        "announced_roster_overlay",
    }
    for index, event in enumerate(events, start=1):
        if not isinstance(event, dict):
            raise WeekendConsumerError(f"bundle event {index} must be an object")
        key = (str(event.get("sex", "")), str(event.get("race_id", "")))
        mode = str(event.get("source_mode", ""))
        if key not in event_order or key in modes or mode not in allowed:
            raise WeekendConsumerError(f"invalid bundle event decision: {key}/{mode}")
        modes[key] = mode
    if set(modes) != set(event_order):
        raise WeekendConsumerError("bundle event decisions do not cover the schedule")
    return modes


def _load_shadow_ratings(
    root: Path,
    by_sex: dict[str, list[dict[str, str]]],
) -> dict[tuple[str, str, str], dict[str, str]]:
    ratings: dict[tuple[str, str, str], dict[str, str]] = {}
    for sex, gender in (("M", "men"), ("L", "ladies")):
        source_rows = by_sex[sex]
        if not source_rows:
            continue
        directory = root / gender
        report_path = directory / "report.json"
        csv_path = directory / "startlist_prediction_elo_shadow.csv"
        try:
            report = json.loads(report_path.read_text(encoding="utf-8"))
            payload = csv_path.read_bytes()
        except (OSError, json.JSONDecodeError) as exc:
            raise WeekendConsumerError(
                f"cannot read {gender} shadow rating overlay: {exc}"
            ) from exc
        if report.get("schema_version") != SHADOW_RATING_SCHEMA:
            raise WeekendConsumerError("unsupported shadow rating schema")
        if report.get("publication") != {"status": "disabled"}:
            raise WeekendConsumerError("shadow ratings must keep publication disabled")
        if report.get("selected_k_factor") != 4.0:
            raise WeekendConsumerError("shadow ratings must use calibrated K=4")
        if report.get("output_sha256") != _sha256(payload):
            raise WeekendConsumerError("shadow rating checksum mismatch")
        fields, overlay_rows = _read_csv(csv_path)
        has_quota_fields = all(field in source_rows[0] for field in QUOTA_SOURCE_FIELDS)
        expected_fields = (
            SHADOW_RATING_QUOTA_FIELDS if has_quota_fields else SHADOW_RATING_FIELDS
        )
        if fields != expected_fields:
            raise WeekendConsumerError("unexpected shadow rating fields")
        identity_fields = (
            (*STARTLIST_FIELDS, *QUOTA_SOURCE_FIELDS)
            if has_quota_fields
            else STARTLIST_FIELDS
        )

        expected = {
            (row["race_id"], row["canonical_athlete_id"]): row for row in source_rows
        }
        observed: set[tuple[str, str]] = set()
        for line, row in enumerate(overlay_rows, start=2):
            key = (row["race_id"], row["canonical_athlete_id"])
            if key in observed or key not in expected:
                raise WeekendConsumerError(
                    f"{csv_path}:{line}: unexpected or duplicate shadow athlete"
                )
            observed.add(key)
            if any(row[field] != expected[key][field] for field in identity_fields):
                raise WeekendConsumerError(
                    f"{csv_path}:{line}: shadow identity differs from bundle"
                )
            athlete_id = row["canonical_athlete_id"]
            source = row["rating_source"]
            has_explicit_fis_identity = bool(
                row["fis_competitor_id"].strip() and row["fis_code"].strip()
            )
            allowed = {"accepted_official_elo"}
            if athlete_id.startswith("fis:") or has_explicit_fis_identity:
                allowed.update({"fixed_anchor_prediction_elo", "newcomer_prior"})
            if source not in allowed:
                raise WeekendConsumerError(
                    f"{csv_path}:{line}: rating source is incompatible with identity"
                )
            if source == "accepted_official_elo":
                if row["rating_k_factor"]:
                    raise WeekendConsumerError(
                        f"{csv_path}:{line}: official Elo cannot have a K factor"
                    )
            elif row["rating_k_factor"] != "4.0":
                raise WeekendConsumerError(
                    f"{csv_path}:{line}: private Elo must use K=4"
                )
            as_of = row["rating_as_of_date"]
            if as_of:
                try:
                    observed_date = date.fromisoformat(as_of)
                    race_date = date.fromisoformat(row["race_date"])
                except ValueError as exc:
                    raise WeekendConsumerError(
                        f"{csv_path}:{line}: invalid shadow rating date"
                    ) from exc
                if observed_date >= race_date:
                    raise WeekendConsumerError(
                        f"{csv_path}:{line}: shadow rating is not strictly pre-race"
                    )
            try:
                for stream in ELO_STREAMS:
                    float(row[stream])
            except ValueError as exc:
                raise WeekendConsumerError(
                    f"{csv_path}:{line}: invalid shadow rating"
                ) from exc
            ratings[(sex, *key)] = row
        if observed != set(expected):
            raise WeekendConsumerError(
                f"{gender} shadow rating overlay does not cover the bundle"
            )
    return ratings


def _runtime_rows(
    sex: str,
    source_rows: list[dict[str, str]],
    event_order: dict[tuple[str, str], int],
    event_modes: dict[tuple[str, str], str],
    shadow_ratings: dict[tuple[str, str, str], dict[str, str]] | None = None,
    quota_contract_enabled: bool = False,
    announced_exclusions: set[tuple[str, str, str]] | None = None,
) -> tuple[list[str], list[dict[str, str]]]:
    announced_exclusions = announced_exclusions or set()
    race_ids = [
        race_id
        for (event_sex, race_id), _ in sorted(
            event_order.items(), key=lambda item: item[1]
        )
        if event_sex == sex
    ]
    athletes: dict[str, dict[str, str]] = {}
    present: set[tuple[str, str]] = set()
    selections: dict[tuple[str, str], dict[str, str]] = {}
    for row in source_rows:
        athlete_id = row["canonical_athlete_id"]
        identity = {
            "ID": athlete_id,
            "FIS_Code": row["fis_code"],
            "Skier": row["canonical_name"],
            "Nation": row["canonical_nation"],
        }
        if quota_contract_enabled:
            identity.update(
                dict(
                    zip(
                        QUOTA_RUNTIME_FIELDS,
                        (row[field] for field in QUOTA_SOURCE_FIELDS),
                        strict=True,
                    )
                )
            )
        if shadow_ratings is not None:
            rating = shadow_ratings[(sex, row["race_id"], athlete_id)]
            identity.update(
                {
                    "Shadow_Rating_Source": rating["rating_source"],
                    "Shadow_Rating_As_Of_Date": rating["rating_as_of_date"],
                    "Shadow_Rating_K_Factor": rating["rating_k_factor"],
                    **{stream: rating[stream] for stream in ELO_STREAMS},
                }
            )
        previous = athletes.get(athlete_id)
        if previous:
            if any(
                previous[field] != identity[field]
                for field in (
                    "ID",
                    "Skier",
                    "Nation",
                    *(
                        (
                            "Shadow_Rating_Source",
                            "Shadow_Rating_As_Of_Date",
                            "Shadow_Rating_K_Factor",
                            *ELO_STREAMS,
                        )
                        if shadow_ratings is not None
                        else ()
                    ),
                    *(QUOTA_RUNTIME_FIELDS if quota_contract_enabled else ()),
                )
            ):
                raise WeekendConsumerError(
                    f"canonical identity changes inside bundle: {sex}/{athlete_id}"
                )
            if (
                previous["FIS_Code"]
                and identity["FIS_Code"]
                and previous["FIS_Code"] != identity["FIS_Code"]
            ):
                raise WeekendConsumerError(
                    f"FIS code changes inside bundle: {sex}/{athlete_id}"
                )
            identity["FIS_Code"] = previous["FIS_Code"] or identity["FIS_Code"]
        athletes[athlete_id] = identity
        present.add((row["race_id"], athlete_id))
        selections[(row["race_id"], athlete_id)] = row

    fields = ["ID", "FIS_Code", "Skier", "Nation"]
    if quota_contract_enabled:
        fields.extend(QUOTA_RUNTIME_FIELDS)
    if shadow_ratings is not None:
        fields.extend(
            (
                "Shadow_Rating_Source",
                "Shadow_Rating_As_Of_Date",
                "Shadow_Rating_K_Factor",
                *ELO_STREAMS,
            )
        )
    for index in range(1, len(race_ids) + 1):
        fields.extend((f"Race{index}_Prob", f"Race{index}_Official", f"Race{index}_Announced"))
    rows: list[dict[str, str]] = []
    for athlete_id in sorted(athletes, key=lambda value: (not value.isdigit(), value)):
        row = dict(athletes[athlete_id])
        has_explicit_announcement = any(
            candidate_athlete_id == athlete_id
            and selection["source_mode"] == "announced_roster_evidence"
            for (_, candidate_athlete_id), selection in selections.items()
        )
        for index, race_id in enumerate(race_ids, start=1):
            event_mode = event_modes[(sex, race_id)]
            official = event_mode == "official_fis_startlist"
            selection = selections.get((race_id, athlete_id))
            if official:
                probability = "1" if selection else "0"
            elif event_mode == "announced_roster_overlay":
                probability = (
                    "1"
                    if selection
                    and selection["source_mode"] == "announced_roster_evidence"
                    else (
                        "0"
                        if has_explicit_announcement or (sex, race_id, athlete_id) in announced_exclusions
                        else ""
                    )
                )
            else:
                probability = ""
            row[f"Race{index}_Prob"] = probability
            row[f"Race{index}_Official"] = "true" if official else "false"
            known_announcement = (not official and probability in {"0", "1"}
                                  and (has_explicit_announcement or (sex, race_id, athlete_id) in announced_exclusions))
            row[f"Race{index}_Announced"] = "true" if known_announcement else "false"
        rows.append(row)
    return fields, rows


def _csv_bytes(
    fields: list[str] | tuple[str, ...], rows: list[dict[str, str]]
) -> bytes:
    output = io.StringIO(newline="")
    writer = csv.DictWriter(output, fieldnames=fields, lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
    return output.getvalue().encode()


def materialize_weekend_runtime(
    *,
    bundle_dir: Path,
    logical_date: date,
    output_dir: Path,
    prediction_elo_root: Path | None = None,
    provider_prediction_inputs: dict[str, Any] | None = None,
    provider_metadata_only: bool = False,
) -> dict[str, Any]:
    bundle_dir = bundle_dir.expanduser().resolve()
    output_dir = output_dir.expanduser().resolve()
    if output_dir == bundle_dir or bundle_dir in output_dir.parents:
        raise WeekendConsumerError("runtime output cannot be inside the source bundle")
    report = _load_report(bundle_dir)
    if report.get("logical_date") != logical_date.isoformat():
        raise WeekendConsumerError(
            "bundle report logical date does not match invocation"
        )
    _verify_outputs(bundle_dir, report)
    schedule_rows, event_order = _validate_schedule(bundle_dir, logical_date)
    expected_modes = _event_modes(report, event_order)
    by_sex, event_modes, quota_contract_enabled = _validate_startlists(
        bundle_dir, logical_date, event_order, expected_modes
    )
    quota_version = None
    if quota_contract_enabled:
        quota_versions = {
            row["quota_contract_version"]
            for rows in by_sex.values()
            for row in rows
        }
        if len(quota_versions) != 1:
            raise WeekendConsumerError("bundle contains multiple quota contracts")
        quota_version = next(iter(quota_versions))
        quota_report = report.get("quota_contract")
        if (
            not isinstance(quota_report, dict)
            or quota_report.get("version") != quota_version
            or not quota_report.get("sha256")
        ):
            raise WeekendConsumerError("bundle quota metadata does not match rows")
    shadow_ratings = None
    if prediction_elo_root is not None:
        prediction_elo_root = prediction_elo_root.expanduser().resolve()
        if (
            prediction_elo_root == bundle_dir
            or bundle_dir in prediction_elo_root.parents
        ):
            raise WeekendConsumerError(
                "shadow rating input cannot be inside the bundle"
            )
        shadow_ratings = _load_shadow_ratings(prediction_elo_root, by_sex)

    provider_receipt = None
    if provider_prediction_inputs is not None:
        from pipelines.cross_country_provider_ledger import (
            ProviderLedgerError, apply_provider_overlay, closed, validate_provider_ledger,
        )
        try:
            closed(provider_prediction_inputs,
                   ('capture', 'observations', 'qualification', 'policy', 'ledger', 'report', 'pins'))
            validated = validate_provider_ledger(**provider_prediction_inputs)
            shadow_ratings, provider_receipt = apply_provider_overlay(validated, by_sex, shadow_ratings)
        except ProviderLedgerError as exc:
            raise WeekendConsumerError(str(exc)) from None

    documents: dict[str, bytes] = {
        "weekends.csv": _csv_bytes(SCHEDULE_FIELDS, schedule_rows),
    }
    announced_exclusions = set()
    for event in report["events"]:
        for evidence in event.get("announced_rosters", {}).get("evidence", []):
            if evidence.get("status") not in {"confirmed", "excluded"}:
                raise WeekendConsumerError("invalid announcement evidence status")
            if evidence["status"] == "excluded":
                announced_exclusions.add((event["sex"], event["race_id"], evidence["canonical_athlete_id"]))
    row_counts: dict[str, int] = {"weekends.csv": len(schedule_rows)}
    for sex, gender in (("M", "men"), ("L", "ladies")):
        fields, rows = _runtime_rows(
            sex,
            by_sex[sex],
            event_order,
            event_modes,
            shadow_ratings,
            quota_contract_enabled,
            announced_exclusions,
        )
        name = f"startlist_weekend_{gender}.csv"
        documents[name] = _csv_bytes(fields, rows)
        row_counts[name] = len(rows)

    runtime_report: dict[str, Any] = {
        "schema_version": RUNTIME_SCHEMA,
        "status": "ready_for_shadow_simulation",
        "logical_date": logical_date.isoformat(),
        "source_bundle_schema": BUNDLE_SCHEMA,
        "participation_provenance": "official-event-column+per-athlete-announced-bit/v1",
        "source_report_sha256": _sha256((bundle_dir / "report.json").read_bytes()),
        "prediction_elo_shadow": {
            "enabled": shadow_ratings is not None,
            "selected_k_factor": 4.0 if shadow_ratings is not None else None,
        },
        "quota_contract": {
            "enabled": quota_contract_enabled,
            "version": quota_version,
        },
        "event_modes": {
            f"{sex}/{race_id}": event_modes[(sex, race_id)]
            for sex, race_id in sorted(event_modes)
        },
        "publication": {"status": "disabled"},
        "outputs": {
            name: {"sha256": _sha256(content), "rows": row_counts[name]}
            for name, content in sorted(documents.items())
        },
    }
    if provider_receipt is not None:
        if provider_metadata_only:
            runtime_report["provider_prediction_overlay"] = {
                "schema_version": "nordicnumbers.xc-provider-runtime-metadata/v1",
                "pins": provider_receipt["pins"],
                "producer_revision": provider_receipt["producer_revision"],
                "producer_sha256": provider_receipt["producer_sha256"],
                "applied_count": len(provider_receipt["applied"]),
                "excluded_count": len(provider_receipt["exclusions"]),
                "accepted_history_modified": False,
                "scheduled_activation": False,
            }
        else:
            runtime_report["provider_prediction_overlay"] = provider_receipt
    documents["runtime_report.json"] = (
        json.dumps(runtime_report, indent=2, sort_keys=True) + "\n"
    ).encode()

    output_dir.parent.mkdir(parents=True, exist_ok=True)
    staging = Path(
        tempfile.mkdtemp(prefix=f".{output_dir.name}.", dir=output_dir.parent)
    )
    try:
        for name, content in documents.items():
            (staging / name).write_bytes(content)
        if output_dir.exists():
            marker = output_dir / "runtime_report.json"
            try:
                existing = json.loads(marker.read_text(encoding="utf-8"))
            except (OSError, json.JSONDecodeError) as exc:
                raise WeekendConsumerError(
                    f"refusing to replace unrecognized output directory: {output_dir}"
                ) from exc
            if existing.get("schema_version") != RUNTIME_SCHEMA:
                raise WeekendConsumerError(
                    f"refusing to replace unrecognized output directory: {output_dir}"
                )
            shutil.rmtree(output_dir)
        os.replace(staging, output_dir)
    except Exception:
        shutil.rmtree(staging, ignore_errors=True)
        raise
    return runtime_report



def inspect_source_participation_bundle(bundle_dir: Path, logical_date: date):
    """Read verified identity/event metadata only; never materialize model files."""
    report=_load_report(bundle_dir,participation_only=True)
    if report.get('logical_date')!=logical_date.isoformat():raise WeekendConsumerError('inspection date mismatch')
    _verify_outputs(bundle_dir,report)
    schedule,event_order=_validate_schedule(bundle_dir,logical_date)
    modes=_event_modes(report,event_order)
    by_sex,modes,quota=_validate_startlists(bundle_dir,logical_date,event_order,modes)
    exclusions=set()
    for event in report['events']:
        for evidence in event.get('announced_rosters',{}).get('evidence',[]):
            if evidence.get('status')=='excluded':exclusions.add((event['sex'],event['race_id'],evidence['canonical_athlete_id']))
    masks={}
    for sex in ['M','L']:
        fields,rows=_runtime_rows(sex,by_sex[sex],event_order,modes,None,quota,exclusions)
        if any('Elo' in field or field.startswith('Shadow_') for field in fields):
            raise WeekendConsumerError('inspection cannot contain ratings or features')
        masks[sex]={'fields':fields,'rows':rows}
    return {'schema_version':'nordicnumbers.xc-source-participation-masks/v1',
            'status':'source_masks_inspected','logical_date':logical_date.isoformat(),
            **inspection_markers(),'public_fantasy_blocked':True,
            'source_report_sha256':_sha256((bundle_dir/'report.json').read_bytes()),
            'masks':masks,'event_order':[{'sex':key[0],'race_id':key[1],'order':value} for key,value in sorted(event_order.items(),key=lambda item:item[1])],
            'eligibility_holds':report.get('eligibility_holds',[]),
            'actual_history_0_8':None,'GAM_feature_coverage':None,'publication':{'status':'disabled'}}

def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--bundle-dir", required=True, type=Path)
    parser.add_argument("--logical-date", required=True, type=date.fromisoformat)
    parser.add_argument("--output-dir", required=True, type=Path)
    parser.add_argument("--prediction-elo-root", type=Path)
    provider_fields = ("capture", "observations", "qualification", "policy", "ledger", "report")
    for field in provider_fields:
        parser.add_argument("--provider-" + field, type=Path)
        parser.add_argument("--provider-" + field + "-sha256")
    args = parser.parse_args()
    values = [getattr(args, "provider_" + field + suffix)
              for field in provider_fields for suffix in ("", "_sha256")]
    if any(value is not None for value in values) and not all(value is not None for value in values):
        parser.error("provider handoff requires all six files and six external SHA256 pins")
    provider_inputs = None
    if values[0] is not None:
        if args.prediction_elo_root is None:
            parser.error("provider handoff requires a recorded-history/newcomer baseline")
        provider_inputs = {field: getattr(args, "provider_" + field) for field in provider_fields}
        provider_inputs["pins"] = {field: getattr(args, "provider_" + field + "_sha256") for field in provider_fields}
    report = materialize_weekend_runtime(
        bundle_dir=args.bundle_dir,
        logical_date=args.logical_date,
        output_dir=args.output_dir,
        prediction_elo_root=args.prediction_elo_root,
        provider_prediction_inputs=provider_inputs,
        provider_metadata_only=True,
    )
    print(json.dumps(report, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
