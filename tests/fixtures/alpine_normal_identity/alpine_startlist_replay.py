#!/usr/bin/env python3
"""Build leak-free Alpine prediction inputs from an archived race date.

The replay uses the competitors visible on an archived FIS results page as a
proxy for the pre-race startlist. Result-only values are written to a separate
evaluation artifact and never enter the prediction startlist. When no usable
FIS page is available, the replay builds a clearly labelled provisional field
from the latest pre-race season in the rating history.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
from urllib.parse import urlparse, parse_qs
import json
import os
import re
import shutil
import tempfile
from collections.abc import Callable, Iterable
from pathlib import Path

import pandas as pd
import requests
from bs4 import BeautifulSoup

from alpine_results_identity import normalized_name
from startlist_common import (
    determine_discipline_from_race_type,
    extract_individual_results,
    get_race_specific_elo,
)

ELO_COLUMNS = (
    "Elo",
    "Downhill_Elo",
    "Super G_Elo",
    "Giant Slalom_Elo",
    "Slalom_Elo",
    "Combined_Elo",
    "Tech_Elo",
    "Speed_Elo",
)
RACES_COLUMNS = (
    "Date",
    "Startlist",
    "Sex",
    "City",
    "Country",
    "Distance",
    "Period",
    "Championship",
    "Race",
)
RESULT_ONLY_FIELDS = ("Rank", "Run1", "Run2", "Time", "Points")
MIN_HISTORY_MATCH_RATE = 0.8


class ReplayError(RuntimeError):
    """Raised when a replay input cannot satisfy the prediction contract."""


def validate_isolated_output(output_dir: Path, source_paths: Iterable[Path]) -> None:
    """Prevent a shadow replay from writing beside accepted source artifacts."""

    resolved_output = output_dir.expanduser().resolve()
    for source in source_paths:
        source_root = source.expanduser().resolve().parent
        if resolved_output == source_root or source_root in resolved_output.parents:
            raise ReplayError(
                f"shadow output {resolved_output} cannot be inside source directory "
                f"{source_root}"
            )


def normalize_id(value: object) -> str:
    """Return a stable string form for numeric or textual athlete IDs."""

    if pd.isna(value):
        return ""
    text = str(value).strip()
    return text[:-2] if text.endswith(".0") and text[:-2].isdigit() else text


def parse_logical_date(value: str) -> pd.Timestamp:
    parsed = pd.to_datetime(value, format="%m/%d/%Y", errors="coerce")
    if pd.isna(parsed):
        parsed = pd.to_datetime(value, format="%Y-%m-%d", errors="coerce")
    if pd.isna(parsed):
        raise ReplayError(f"invalid logical date: {value}")
    return parsed.normalize()


def race_id_from_url(url: object) -> str:
    match = re.search(r"(?:raceid|raceId)=(\d+)", str(url or ""))
    return match.group(1) if match else ""


def filter_history_before(
    history: pd.DataFrame,
    logical_date: str,
) -> pd.DataFrame:
    """Exclude the target race and all later observations from model input."""

    if "Date" not in history.columns:
        raise ReplayError("rating history is missing Date")
    cutoff = parse_logical_date(logical_date)
    dates = pd.to_datetime(history["Date"], errors="coerce")
    filtered = history.loc[dates.notna() & (dates < cutoff)].copy()
    if filtered.empty:
        raise ReplayError(f"no rating history exists before {logical_date}")
    filtered["Date"] = dates.loc[filtered.index].dt.strftime("%Y-%m-%d")
    return filtered


def parse_archived_results(html: str) -> tuple[list[dict], list[dict]]:
    """Return prediction-safe participants and isolated result evidence."""

    athletes = extract_individual_results(BeautifulSoup(html, "html.parser"))
    participants: list[dict] = []
    results: list[dict] = []
    seen: set[str] = set()
    for athlete in athletes:
        athlete_id = normalize_id(athlete.get("ID") or athlete.get("FisCode"))
        name = str(athlete.get("Name", "")).strip()
        if not athlete_id or not name or athlete_id in seen:
            continue
        seen.add(athlete_id)
        participants.append(
            {
                "ID": athlete_id,
                "FISCompetitorID": athlete_id,
                "FisCode": str(athlete.get("FisCode", "")).strip(),
                "Name": name,
                "Nation": str(athlete.get("Nation", "")).strip(),
                "Bib": str(athlete.get("Bib", "")).strip(),
                "Year": str(athlete.get("Year", "")).strip(),
            }
        )
        results.append(
            {
                "ID": athlete_id,
                "Name": name,
                **{field: athlete.get(field, "") for field in RESULT_ONLY_FIELDS},
            }
        )
    return participants, results


def load_identity_aliases(path: Path | None) -> dict[tuple[str, str], dict[str, str]]:
    if path is None:
        return {}
    if not path.is_file():
        raise ReplayError(f"identity aliases are missing: {path}")
    with path.open(newline="", encoding="utf-8-sig") as handle:
        rows = list(csv.DictReader(handle))
    aliases: dict[tuple[str, str], dict[str, str]] = {}
    required = {
        "sex",
        "fis_competitor_id",
        "fis_code",
        "fis_name",
        "canonical_id",
        "canonical_name",
    }
    for row_number, row in enumerate(rows, start=2):
        if not required.issubset(row):
            raise ReplayError(f"{path}:{row_number}: incomplete identity alias schema")
        cleaned = {key: str(row.get(key, "")).strip() for key in required}
        if cleaned["sex"] not in {"M", "L"} or not all(cleaned.values()):
            raise ReplayError(f"{path}:{row_number}: incomplete identity alias")
        key = (cleaned["sex"], cleaned["fis_competitor_id"])
        if key in aliases:
            raise ReplayError(f"{path}:{row_number}: duplicate identity alias {key}")
        aliases[key] = cleaned
    return aliases


def resolve_participant_identities(
    participants: Iterable[dict],
    history: pd.DataFrame,
    sex: str,
    aliases: dict[tuple[str, str], dict[str, str]],
    *,
    omit_unresolved: bool = False,
) -> tuple[list[dict], dict[str, object]]:
    latest = latest_pre_race_scores(history)
    canonical = {normalize_id(row["ID"]): row for _, row in latest.iterrows()}
    name_index: dict[tuple[str, ...], set[str]] = {}
    names_by_id: dict[str, set[str]] = {}
    for _, row in history.iterrows():
        athlete_id = normalize_id(row.get("ID"))
        name = str(row.get("Skier") or "").strip()
        if athlete_id and name:
            name_index.setdefault(normalized_name(name), set()).add(athlete_id)
            names_by_id.setdefault(athlete_id, set()).add(name)

    participants = list(participants)
    resolved: list[dict] = []
    omitted: list[dict] = []
    counts = {
        "reviewed_alias": 0,
        "unique_normalized_name": 0,
        "unmatched_newcomer": 0,
    }
    for participant in participants:
        fis_competitor_id = normalize_id(
            participant.get("FISCompetitorID") or participant.get("ID")
        )
        fis_code = str(participant.get("FisCode") or "").strip()
        fis_name = str(participant.get("Name") or "").strip()
        alias = aliases.get((sex, fis_competitor_id))
        if alias:
            if alias["fis_code"] != fis_code or alias["fis_name"] != fis_name:
                raise ReplayError(
                    f"FIS identity changed for reviewed alias {sex}/{fis_competitor_id}"
                )
            canonical_id = alias["canonical_id"]
            if canonical_id not in canonical:
                raise ReplayError(
                    f"reviewed alias points to missing history ID {canonical_id}"
                )
            if alias["canonical_name"] not in names_by_id[canonical_id]:
                raise ReplayError(
                    "reviewed alias canonical name does not match history for "
                    f"{sex}/{fis_competitor_id}"
                )
            method = "reviewed_alias"
        else:
            candidates = name_index.get(normalized_name(fis_name), set())
            if len(candidates) > 1:
                if omit_unresolved:
                    omitted.append(
                        {
                            "sex": sex,
                            "fis_competitor_id": fis_competitor_id,
                            "fis_code": fis_code,
                            "fis_name": fis_name,
                            "fis_nation": str(participant.get("Nation", "")),
                            "reason": "ambiguous",
                            "candidate_identities": sorted(candidates),
                        }
                    )
                    continue
                raise ReplayError(
                    f"ambiguous history identity for {sex}/{fis_competitor_id} "
                    f"{fis_name!r}: {sorted(candidates)}"
                )
            if candidates:
                canonical_id = next(iter(candidates))
                method = "unique_normalized_name"
            else:
                if omit_unresolved:
                    counts["unmatched_newcomer"] += 1
                    omitted.append(
                        {
                            "sex": sex,
                            "fis_competitor_id": fis_competitor_id,
                            "fis_code": fis_code,
                            "fis_name": fis_name,
                            "fis_nation": str(participant.get("Nation", "")),
                            "reason": "missing",
                            "candidate_identities": [],
                        }
                    )
                    continue
                canonical_id = f"fis-{sex.lower()}-{fis_competitor_id}"
                method = "unmatched_newcomer"

        counts[method] += 1
        resolved.append(
            {
                **participant,
                "ID": canonical_id,
                "FISCompetitorID": fis_competitor_id,
                "IdentityMatchMethod": method,
                "HistoryMatched": method != "unmatched_newcomer",
            }
        )

    if omit_unresolved and len({p["ID"] for p in resolved}) != len(resolved):
        raise ReplayError(
            "multiple native participants resolve to the same canonical ID"
        )
    matched = counts["reviewed_alias"] + counts["unique_normalized_name"]
    total = len(participants) if omit_unresolved else len(resolved)
    return resolved, {
        "athletes": total,
        "history_matches": matched,
        "history_match_rate": matched / total if total else 0.0,
        "identity_match_methods": (
            {
                "reviewed_alias": counts["reviewed_alias"],
                "unique_normalized_name": counts["unique_normalized_name"],
                "unresolved_missing": counts["unmatched_newcomer"],
                "unresolved_ambiguous": sum(
                    r["reason"] == "ambiguous" for r in omitted
                ),
            }
            if omit_unresolved
            else counts
        ),
        **(
            {
                "modeled_athletes": len(resolved),
                "omitted_identities": omitted,
                "omitted_athletes": len(omitted),
                "prediction_identity_policy": "omit-unresolved-v2",
            }
            if omit_unresolved
            else {}
        ),
    }


def latest_pre_race_scores(history: pd.DataFrame) -> pd.DataFrame:
    required = {"ID", "Skier", "Nation"}
    missing = sorted(required - set(history.columns))
    if missing:
        raise ReplayError(f"rating history is missing columns: {missing}")
    prepared = history.copy()
    prepared["_athlete_id"] = prepared["ID"].map(normalize_id)
    prepared["_date"] = pd.to_datetime(prepared["Date"], errors="coerce")
    prepared = prepared[prepared["_athlete_id"] != ""].sort_values("_date")
    return prepared.groupby("_athlete_id", as_index=False).tail(1)


def generated_participants(history: pd.DataFrame) -> list[dict]:
    """Build a provisional field from the latest available pre-race season."""

    active = history
    if "Season" in active.columns:
        seasons = pd.to_numeric(active["Season"], errors="coerce")
        if seasons.notna().any():
            active = active.loc[seasons == seasons.max()]
    latest = latest_pre_race_scores(active)
    return [
        {
            "ID": normalize_id(row["ID"]),
            "FISCompetitorID": "",
            "FisCode": "",
            "Name": str(row["Skier"]).strip(),
            "Nation": str(row["Nation"]).strip(),
            "Bib": "999",
            "Year": "",
        }
        for _, row in latest.iterrows()
    ]


def build_startlist(
    race: pd.Series,
    participants: Iterable[dict],
    history: pd.DataFrame,
    probability_column: str,
    source: str,
) -> pd.DataFrame:
    latest = latest_pre_race_scores(history)
    by_id = {normalize_id(row["ID"]): row for _, row in latest.iterrows()}
    discipline = determine_discipline_from_race_type(str(race["Distance"]))
    sex_name = "Men's" if race["Sex"] == "M" else "Ladies'"
    rows: list[dict] = []
    for order, participant in enumerate(participants, start=1):
        athlete_id = normalize_id(participant.get("ID"))
        if not athlete_id:
            continue
        rating = by_id.get(athlete_id)
        rating_values = rating.to_dict() if rating is not None else {}
        skier = str(rating_values.get("Skier") or participant["Name"]).strip()
        nation = str(
            participant.get("Nation") or rating_values.get("Nation") or ""
        ).strip()
        row = {
            "FISName": str(participant["Name"]).strip(),
            "Skier": skier,
            "ID": athlete_id,
            "FISCompetitorID": participant.get("FISCompetitorID", ""),
            "FisCode": participant.get("FisCode", ""),
            "IdentityMatchMethod": participant.get("IdentityMatchMethod", ""),
            "HistoryMatched": participant.get("HistoryMatched", False),
            "Nation": nation,
            "StartOrder": order,
            "Bib": participant.get("Bib") or order,
            "Is_Host_Nation": nation == str(race["Country"]),
            "In_Startlist": True,
            "Year": participant.get("Year", ""),
            "Discipline": discipline,
            "City": race["City"],
            "Country": race["Country"],
            "Race_Type": f"{sex_name} {race['Distance']}",
            "Race_Date": race["Date"],
            "Startlist_Source": source,
            probability_column: 1.0,
        }
        for column in ELO_COLUMNS:
            if column in rating_values:
                row[column] = rating_values[column]
        row["Race_Elo"] = get_race_specific_elo(rating_values, discipline)
        rows.append(row)
    if not rows:
        raise ReplayError(f"{source} produced no usable athletes")
    return pd.DataFrame(rows)


def merge_startlists(
    existing: pd.DataFrame | None,
    incoming: pd.DataFrame,
    probability_column: str,
) -> pd.DataFrame:
    if existing is None:
        return incoming
    previous_probability_columns = [
        column for column in existing.columns if re.fullmatch(r"Race\d+_Prob", column)
    ]
    merged = existing.copy().set_index("ID", drop=False)
    merged[probability_column] = 0.0
    for _, row in incoming.iterrows():
        athlete_id = normalize_id(row["ID"])
        if athlete_id in merged.index:
            merged.loc[athlete_id, probability_column] = row[probability_column]
            continue
        new_row = row.copy()
        for column in previous_probability_columns:
            new_row[column] = 0.0
        merged.loc[athlete_id] = new_row
    merged[probability_column] = merged[probability_column].fillna(0.0)
    return merged.reset_index(drop=True)


def atomic_csv(frame: pd.DataFrame, path: Path) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w",
        encoding="utf-8",
        newline="",
        dir=path.parent,
        prefix=f".{path.name}.",
        delete=False,
    ) as handle:
        temporary = Path(handle.name)
        frame.to_csv(handle, index=False)
    os.replace(temporary, path)


def fetch_html(race_id: str) -> str:
    url = (
        "https://www.fis-ski.com/DB/general/results.html"
        f"?sectorcode=AL&raceid={race_id}"
    )
    response = requests.get(
        url,
        headers={"User-Agent": "Mozilla/5.0 NordicNumbersReplay/1.0"},
        timeout=30,
    )
    response.raise_for_status()
    return response.text


def exact_alpine_discipline(value, *, source_label=False):
    text = str(value).casefold()
    names = {"slalom": "SL", "giantslalom": "GS", "superg": "SG", "downhill": "DH",
             "sl": "SL", "gs": "GS", "sg": "SG", "dh": "DH"}
    if not source_label:
        return names.get(re.sub(r"[^a-z]", "", text))
    if re.search(r"\b(?:parallel|combined|combination|cross)\b", text):
        return None
    matches = re.findall(r"\b(?:giant[\s-]*slalom|super[\s-]*g|downhill|slalom)\b", text)
    codes = {names[re.sub(r"[^a-z]", "", match)] for match in matches}
    return next(iter(codes)) if len(codes) == 1 else None


def validate_prediction_source(
    html: str, race: pd.Series, participants: list[dict]
) -> None:
    """The warning path may omit identities, never substitute for missing/corrupt source."""
    if not html or not participants:
        raise ReplayError(
            "warning-mode prediction requires a nonempty official source field"
        )
    soup = BeautifulSoup(html, "html.parser")
    selected = soup.select("select#raceid option[selected]")
    rid = race_id_from_url(race["Startlist"])
    if len(selected) != 1 or selected[0].get("value") != rid:
        raise ReplayError("official source selected event does not match schedule")
    label = selected[0].get_text(" ", strip=True)
    day = parse_logical_date(str(race["Date"])).strftime("%d.%m.%Y")
    sex_label = ("Men's",) if race["Sex"] == "M" else ("Women's", "Ladies'")
    expected_discipline = exact_alpine_discipline(race["Distance"])
    source_discipline = exact_alpine_discipline(label, source_label=True)
    if (
        day not in label
        or not any(x in label for x in sex_label)
        or expected_discipline is None
        or expected_discipline != source_discipline
    ):
        raise ReplayError("official source date/sex/discipline does not match schedule")
    body = soup.select_one("#events-info-results")
    if body is None:
        raise ReplayError("official source participant table is missing")
    section = body.find_parent("section") or body
    keys = []
    for link in section.select('a.table-row[href*="athlete-biography.html"]'):
        u = urlparse(link["href"])
        q = parse_qs(u.query, keep_blank_values=True)
        if (
            u.netloc != "www.fis-ski.com"
            or q.get("sectorcode") not in (["AL"], ["Al"], ["aL"], ["al"])
            or len(q.get("competitorid", [])) != 1
            or not q.get("competitorid", [""])[0].isdigit()
        ):
            raise ReplayError("invalid official native participant link")
        keys.append(q["competitorid"][0])
    parsed = [str(p["FISCompetitorID"]) for p in participants]
    if not keys or len(keys) != len(set(keys)) or set(keys) != set(parsed):
        raise ReplayError("official native field is duplicated or incompletely parsed")
    if len({p.get("FisCode") for p in participants}) != len(participants):
        raise ReplayError("official native codes are duplicated")
    if any(
        not str(p.get("FisCode", "")).isdigit() or not str(p.get("Name", "")).strip()
        for p in participants
    ):
        raise ReplayError("official native code/name is missing")


def write_prediction_identity_report(
    output: Path,
    logical_date: str,
    events: list[dict],
    *,
    status: str = "pending",
    error: str = "",
) -> dict:
    report = {
        "schema_version": "nordicnumbers.alpine-prediction-identity/v1",
        "logical_date": logical_date,
        "status": status,
        "error": error,
        "policy": "omit-unresolved-v2",
        "events": events,
        "accepted_histories_modified": False,
        "prediction_eligible": status in {"passed", "warning"},
    }
    reports = output / "reports"
    reports.mkdir(parents=True, exist_ok=True)
    (reports / "prediction-identity-report.json").write_text(
        json.dumps(report, indent=2, sort_keys=True) + "\n"
    )
    columns = (
        "sex",
        "fis_competitor_id",
        "fis_code",
        "fis_name",
        "fis_nation",
        "reason",
        "candidate_identities",
        "race_id",
        "source_url",
        "source_sha256",
    )
    with (reports / "unresolved_identities.csv").open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=columns)
        writer.writeheader()
        for event in events:
            for row in event["omitted_identities"]:
                writer.writerow(
                    {
                        **row,
                        "candidate_identities": json.dumps(row["candidate_identities"]),
                        "race_id": event["race_id"],
                        "source_url": event["source_url"],
                        "source_sha256": event["source_sha256"],
                    }
                )
    return report


def build_replay(
    *,
    logical_date: str,
    races_path: Path,
    men_history_path: Path,
    ladies_history_path: Path,
    output_dir: Path,
    fixture_dir: Path | None = None,
    identity_aliases_path: Path | None = None,
    min_history_match_rate: float = MIN_HISTORY_MATCH_RATE,
    omit_unresolved: bool = False,
    allow_network: bool = False,
    fetch_fn: Callable[[str], str] = fetch_html,
) -> dict:
    if not 0 <= min_history_match_rate <= 1:
        raise ReplayError("minimum history match rate must be between 0 and 1")
    races = pd.read_csv(races_path, dtype=str).fillna("")
    missing_columns = sorted(set(RACES_COLUMNS) - set(races.columns))
    if missing_columns:
        raise ReplayError(f"races file is missing columns: {missing_columns}")
    target = parse_logical_date(logical_date)
    race_dates = pd.to_datetime(races["Date"], errors="coerce").dt.normalize()
    selected = races.loc[race_dates == target].copy()
    selected = selected[selected["Sex"].isin(["M", "L"])]
    if selected.empty:
        raise ReplayError(f"no Alpine races found on {logical_date}")

    histories = {
        "M": filter_history_before(
            pd.read_csv(men_history_path, low_memory=False), logical_date
        ),
        "L": filter_history_before(
            pd.read_csv(ladies_history_path, low_memory=False), logical_date
        ),
    }
    aliases = load_identity_aliases(identity_aliases_path)
    output_dir.mkdir(parents=True, exist_ok=True)
    atomic_csv(selected[list(RACES_COLUMNS)], output_dir / "races.csv")
    atomic_csv(histories["M"], output_dir / "men_chrono.csv")
    atomic_csv(histories["L"], output_dir / "ladies_chrono.csv")

    report: dict = {
        "schema_version": "nordicnumbers.alpine-startlist-replay/v1",
        "logical_date": target.strftime("%Y-%m-%d"),
        "status": "passed",
        "publication": {"status": "disabled"},
        "races": [],
    }
    results_evidence: list[dict] = []
    identity_events: list[dict] = []

    for sex, gender in (("M", "men"), ("L", "ladies")):
        gender_races = selected[selected["Sex"] == sex]
        if gender_races.empty:
            continue
        consolidated: pd.DataFrame | None = None
        for index, (_, race) in enumerate(gender_races.iterrows(), start=1):
            race_id = race_id_from_url(race["Startlist"])
            html = ""
            fixture = (
                fixture_dir / f"{race_id}.html" if fixture_dir and race_id else None
            )
            if fixture and fixture.is_file():
                html = fixture.read_text(encoding="utf-8")
            elif allow_network and race_id:
                html = fetch_fn(race_id)

            participants, actual = parse_archived_results(html) if html else ([], [])
            source = "historical_result_proxy"
            source_participants = [dict(p) for p in participants]
            if omit_unresolved:
                validate_prediction_source(html, race, participants)
            if not participants:
                participants = generated_participants(histories[sex])
                source = "generated_pre_race_history"
            participants, identity = resolve_participant_identities(
                participants,
                histories[sex],
                sex,
                aliases,
                omit_unresolved=omit_unresolved,
            )
            if omit_unresolved:
                probability_column = f"Race{index}_Prob"
                source_path = f"reports/sources/{sex}-{race_id}.html"
                destination = output_dir / source_path
                destination.parent.mkdir(parents=True, exist_ok=True)
                destination.write_text(html, encoding="utf-8")
                mapped = {p["FISCompetitorID"]: p["ID"] for p in participants}
                identity_events.append(
                    {
                        "race_id": race_id,
                        "sex": sex,
                        "probability_column": probability_column,
                        "schedule_context": {k: str(race[k]) for k in RACES_COLUMNS},
                        "source_url": str(race["Startlist"]),
                        "source_file": source_path,
                        "source_sha256": hashlib.sha256(
                            destination.read_bytes()
                        ).hexdigest(),
                        "source_bytes": destination.stat().st_size,
                        "source_participants": [
                            {**p, "canonical_id": mapped.get(p["FISCompetitorID"])}
                            for p in source_participants
                        ],
                        "modeled_ids": sorted(mapped.values()),
                        **identity,
                    }
                )
                write_prediction_identity_report(
                    output_dir, target.strftime("%Y-%m-%d"), identity_events
                )
            if omit_unresolved and not participants:
                raise ReplayError("identified prediction pool is empty")
            # Omission mode reports original-field coverage as a warning. Its
            # nonempty accepted pool is never replaced with guessed identities.
            if not omit_unresolved and identity["history_match_rate"] < min_history_match_rate:
                raise ReplayError(
                    f"{sex} race {race_id} history match rate "
                    f"{identity['history_match_rate']:.1%} is below required "
                    f"{min_history_match_rate:.1%}"
                )
            probability_column = f"Race{index}_Prob"
            startlist = build_startlist(
                race,
                participants,
                histories[sex],
                probability_column,
                source,
            )
            consolidated = merge_startlists(
                consolidated,
                startlist,
                probability_column,
            )
            results_evidence.extend(
                {"race_id": race_id, "sex": sex, **row} for row in actual
            )
            report["races"].append(
                {
                    "race_id": race_id,
                    "sex": sex,
                    "source": source,
                    "athletes": len(startlist),
                    **identity,
                    "result_fields_in_prediction_input": False,
                }
            )
        assert consolidated is not None
        atomic_csv(
            consolidated,
            output_dir / f"startlist_races_{gender}.csv",
        )

    if omit_unresolved:
        quality = write_prediction_identity_report(
            output_dir,
            target.strftime("%Y-%m-%d"),
            identity_events,
            status="warning"
            if any(e["omitted_athletes"] for e in identity_events)
            else "passed",
        )
        report["prediction_identity_policy"] = "omit-unresolved-v2"
        report["prediction_identity_report_sha256"] = hashlib.sha256(
            (output_dir / "reports/prediction-identity-report.json").read_bytes()
        ).hexdigest()
    reports_dir = output_dir / "reports"
    reports_dir.mkdir(parents=True, exist_ok=True)
    (reports_dir / "replay.json").write_text(
        json.dumps(report, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    (reports_dir / "actual-results.json").write_text(
        json.dumps(results_evidence, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    return report


def build_replay_atomic(
    *,
    logical_date: str,
    races_path: Path,
    men_history_path: Path,
    ladies_history_path: Path,
    output_dir: Path,
    fixture_dir: Path | None = None,
    identity_aliases_path: Path | None = None,
    min_history_match_rate: float = MIN_HISTORY_MATCH_RATE,
    omit_unresolved: bool = False,
    allow_network: bool = False,
    fetch_fn: Callable[[str], str] = fetch_html,
) -> dict:
    """Build a replay off-path, then expose the completed directory at once."""

    validate_isolated_output(
        output_dir,
        tuple(
            path
            for path in (
                races_path,
                men_history_path,
                ladies_history_path,
                identity_aliases_path,
            )
            if path is not None
        ),
    )
    output_dir = output_dir.expanduser().resolve()
    if output_dir.exists():
        raise ReplayError(f"shadow output already exists: {output_dir}")
    output_dir.parent.mkdir(parents=True, exist_ok=True)
    staging = Path(
        tempfile.mkdtemp(
            prefix=f".{output_dir.name}.staging.",
            dir=output_dir.parent,
        )
    )
    try:
        report = build_replay(
            logical_date=logical_date,
            races_path=races_path,
            men_history_path=men_history_path,
            ladies_history_path=ladies_history_path,
            output_dir=staging,
            fixture_dir=fixture_dir,
            identity_aliases_path=identity_aliases_path,
            min_history_match_rate=min_history_match_rate,
            omit_unresolved=omit_unresolved,
            allow_network=allow_network,
            fetch_fn=fetch_fn,
        )
        os.replace(staging, output_dir)
        return report
    except Exception as exc:
        if omit_unresolved:
            receipt = staging / "reports/prediction-identity-report.json"
            events = (
                json.loads(receipt.read_text()).get("events", [])
                if receipt.is_file()
                else []
            )
            write_prediction_identity_report(
                staging,
                parse_logical_date(logical_date).strftime("%Y-%m-%d"),
                events,
                status="blocked",
                error=str(exc),
            )
            output_dir.mkdir(parents=True, exist_ok=True)
            shutil.copytree(
                staging / "reports", output_dir / "reports", dirs_exist_ok=True
            )
        shutil.rmtree(staging, ignore_errors=True)
        raise


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--logical-date", required=True)
    parser.add_argument("--races", type=Path, required=True)
    parser.add_argument("--men-history", type=Path, required=True)
    parser.add_argument("--ladies-history", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    parser.add_argument("--fixture-dir", type=Path)
    parser.add_argument("--identity-aliases", type=Path)
    parser.add_argument(
        "--min-history-match-rate",
        type=float,
        default=MIN_HISTORY_MATCH_RATE,
        help="Legacy non-omission threshold; omission mode reports coverage without a floor.",
    )
    parser.add_argument("--omit-unresolved-identities", action="store_true")
    parser.add_argument("--allow-network", action="store_true")
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    report = build_replay_atomic(
        logical_date=args.logical_date,
        races_path=args.races,
        men_history_path=args.men_history,
        ladies_history_path=args.ladies_history,
        output_dir=args.output_dir,
        fixture_dir=args.fixture_dir,
        identity_aliases_path=args.identity_aliases,
        min_history_match_rate=args.min_history_match_rate,
        omit_unresolved=args.omit_unresolved_identities,
        allow_network=args.allow_network,
    )
    print(json.dumps(report, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
