"""Build deterministic athlete indexes, metadata, and profile history chunks."""

from __future__ import annotations

import math
from collections import defaultdict
from decimal import Decimal, InvalidOperation
from typing import Any
from pathlib import Path
import importlib
import sys


COUNTRY_CODES = {
    "Albania": "alb",
    "Algeria": "alg",
    "Andorra": "and",
    "Argentina": "arg",
    "Armenia": "arm",
    "Australia": "aus",
    "Austria": "aut",
    "Azerbaijan": "aze",
    "Belarus": "blr",
    "Biathlon Refugee Team": "unknown",
    "Belgium": "bel",
    "Bermuda": "ber",
    "Bolivia": "bol",
    "Bosnia&Herzegovina": "bih",
    "Brazil": "bra",
    "Bulgaria": "bul",
    "Cameroon": "cmr",
    "Canada": "can",
    "Cayman Islands": "cay",
    "Chile": "chi",
    "China": "chn",
    "Colombia": "col",
    "Costa Rica": "crc",
    "Croatia": "cro",
    "Cyprus": "cyp",
    "Czechia": "cze",
    "Denmark": "den",
    "Dominica": "dma",
    "East Timor": "tls",
    "Ecuador": "ecu",
    "Egypt": "egy",
    "Eritrea": "eri",
    "Estonia": "est",
    "Eswatini": "swz",
    "Ethiopia": "eth",
    "FIS": "fis",
    "Fiji": "fij",
    "Finland": "fin",
    "France": "fra",
    "Georgia": "geo",
    "Germany": "ger",
    "Ghana": "gha",
    "Great Britain": "gbr",
    "Greece": "gre",
    "Greenland": "grl",
    "Grenada": "grn",
    "Guam": "gum",
    "Guatemala": "gua",
    "Haiti": "hai",
    "Honduras": "hon",
    "Hong Kong": "hkg",
    "Hungary": "hun",
    "Iceland": "isl",
    "India": "ind",
    "Individual Neutral Athletes": "ain",
    "Iran": "iri",
    "Ireland": "irl",
    "Israel": "isr",
    "Italy": "ita",
    "Jamaica": "jam",
    "Japan": "jpn",
    "Kazakhstan": "kaz",
    "Kenya": "ken",
    "Kosovo": "kos",
    "Kuwait": "kuw",
    "Kyrgyzstan": "kgz",
    "Latvia": "lat",
    "Lebanon": "lbn",
    "Liechtenstein": "lie",
    "Lithuania": "ltu",
    "Luxembourg": "lux",
    "Madagascar": "mad",
    "Malaysia": "mas",
    "Malta": "mlt",
    "Mexico": "mex",
    "Moldova": "mda",
    "Monaco": "mon",
    "Mongolia": "mgl",
    "Montenegro": "mne",
    "Morocco": "mar",
    "Nepal": "nep",
    "Netherlands": "ned",
    "New Zealand": "nzl",
    "Nigeria": "ngr",
    "North Korea": "prk",
    "North Macedonia": "mkd",
    "Norway": "nor",
    "Pakistan": "pak",
    "Peru": "per",
    "Philippines": "phi",
    "Poland": "pol",
    "Portugal": "por",
    "Puerto Rico": "pur",
    "Romania": "rou",
    "Russia": "rus",
    "San Marino": "smr",
    "Saudi Arabia": "ksa",
    "Senegal": "sen",
    "Serbia": "srb",
    "Singapore": "sgp",
    "Slovakia": "svk",
    "Slovenia": "slo",
    "South Africa": "rsa",
    "South Korea": "kor",
    "Soviet": "urs",
    "Spain": "esp",
    "Sweden": "swe",
    "Switzerland": "sui",
    "Taiwan": "tpe",
    "Tajikistan": "tjk",
    "Thailand": "tha",
    "Togo": "tog",
    "Tonga": "tga",
    "Trinidad & Tobago": "tto",
    "Turkey": "tur",
    "US Virgin Islands": "isv",
    "USA": "usa",
    "Ukraine": "ukr",
    "Uruguay": "uru",
    "Uzbekistan": "uzb",
    "Venezuela": "ven",
    "Yugoslavia": "yug",
    "Zimbabwe": "zim",
}
COUNTRY_NAMES_BY_CODE = {code.casefold(): name for name, code in COUNTRY_CODES.items()}


class AthleteMetadataError(RuntimeError):
    """Raised when accepted history cannot produce safe athlete metadata."""


def normalize_nation(value: str, athlete_id: int) -> tuple[str, str]:
    """Return the canonical country name and flag code for history metadata."""
    nation = value.strip()
    if nation in COUNTRY_CODES:
        return nation, COUNTRY_CODES[nation]
    canonical_name = COUNTRY_NAMES_BY_CODE.get(nation.casefold())
    if canonical_name is None:
        raise AthleteMetadataError(
            f"athlete {athlete_id} has unsupported nation: {nation!r}"
        )
    return canonical_name, COUNTRY_CODES[canonical_name]


def parse_athlete_id(value: int | float | str) -> int:
    """Normalize an exact, nonzero signed LocalID safe for browser JSON.

    Accepted histories may contain negative canonical LocalIDs. Their sign is
    identity, not a provider namespace or a request to allocate a positive ID.
    Preserve legacy integral numeric spellings without float rounding/truncation.
    """
    try:
        if isinstance(value, bool) or not isinstance(value, (str, int, float, Decimal)):
            raise ValueError("not a numeric LocalID")
        number = Decimal(str(value).strip())
        if (not number.is_finite() or number == 0 or
                number.copy_abs() > 2**53 - 1 or number != number.to_integral_value()):
            raise ValueError("not an exact browser-safe LocalID")
        return int(number)
    except (InvalidOperation, TypeError, ValueError) as error:
        raise AthleteMetadataError(f"invalid athlete ID: {value!r}") from error


def _athlete_id(row: dict[str, str]) -> int:
    return parse_athlete_id(row.get("ID"))


def _latest_rows(rows: list[dict[str, str]]) -> dict[int, dict[str, str]]:
    latest: dict[int, tuple[tuple[str, int, int, int], dict[str, str]]] = {}
    for index, row in enumerate(rows):
        athlete_id = _athlete_id(row)
        try:
            order = (
                row["Date"],
                int(float(row["Season"])),
                int(float(row["Race"])),
                index,
            )
        except (KeyError, TypeError, ValueError) as error:
            raise AthleteMetadataError(
                f"athlete {athlete_id} has invalid chronology"
            ) from error
        if athlete_id not in latest or order > latest[athlete_id][0]:
            latest[athlete_id] = (order, row)
    if not latest:
        raise AthleteMetadataError("athlete history is empty")
    return {athlete_id: value[1] for athlete_id, value in latest.items()}


def load_shared_display_names(source_root: Path, resource: Path):
    """Load the accepted shared resolver once, only for explicit export use."""
    directory = source_root.resolve() / "elo/python/ski/polars"
    expected = directory / "athlete_registry_tools.py"
    if not expected.is_file():
        raise AthleteMetadataError("shared registry display module is unavailable")
    sys.path.insert(0, str(directory))
    try:
        shared = importlib.import_module("athlete_registry_tools")
        if Path(shared.__file__).resolve() != expected:
            raise AthleteMetadataError("shared display resolver came from a different source root")
        for name in ("cross_country_athlete_registry", "cross_country_prediction_sources"):
            if Path(sys.modules[name].__file__).resolve() != directory / (name + ".py"):
                raise AthleteMetadataError("shared display dependency came from a different source root")
        return shared.DisplayNames(shared.load_store(resource))
    finally:
        sys.path.remove(str(directory))


def _export_name(row, athlete_id, *, sex, display_names, sector):
    name = row.get("Skier", "").strip()
    if not name:
        raise AthleteMetadataError(f"athlete {athlete_id} has no display name")
    if display_names is None:
        return name
    if sex not in {"M", "L"} or row.get("Sex", sex) != sex:
        raise AthleteMetadataError("explicit matching sex required for display export")
    # This receives an already admitted actor; no name or provider matching.
    from athlete_registry_tools import name_metadata
    return name_metadata(display_names, sector=sector, sex=sex,
        local_id=str(athlete_id), default_name=name)["display_name"]


def build_athlete_index(rows: list[dict[str, str]], *, display_names=None, sex=None, sector="CC") -> dict[str, str]:
    """Return every athlete ID mapped to the latest accepted display name."""
    output: dict[str, str] = {}
    for athlete_id, row in sorted(_latest_rows(rows).items()):
        name = _export_name(row, athlete_id, sex=sex, display_names=display_names, sector=sector)
        if not name:
            raise AthleteMetadataError(f"athlete {athlete_id} has no display name")
        output[str(athlete_id)] = name
    return output


def build_skier_info(rows: list[dict[str, str]], sex: str, *, display_names=None, sector="CC") -> list[dict[str, Any]]:
    """Return stable metadata records for every athlete in one accepted history."""
    if sex not in {"M", "L"}:
        raise AthleteMetadataError(f"unsupported sex: {sex}")

    output: list[dict[str, Any]] = []
    for athlete_id, row in sorted(_latest_rows(rows).items()):
        name = _export_name(row, athlete_id, sex=sex, display_names=display_names, sector=sector)
        nation = row.get("Nation", "").strip()
        if not name:
            raise AthleteMetadataError(f"athlete {athlete_id} has no display name")
        _, nation_code = normalize_nation(nation, athlete_id)
        output.append(
            {
                "id": athlete_id,
                "skier": name,
                "sex": sex,
                "nation": nation_code,
                "image": f"/img/flags/{nation_code}.svg",
            }
        )
    return output


def athlete_group_key(athlete_id: int | str) -> str:
    """Return the legacy-compatible storage bucket for an athlete ID."""
    numeric_id = parse_athlete_id(athlete_id)
    if numeric_id < 0:
        # Magnitude selects a storage shard only. JSON keys/IDs retain the sign;
        # positive buckets remain byte-compatible and cannot collide with these.
        return f"negative_{(-numeric_id) // 500 * 500}"
    if numeric_id < 500:
        return f"0_to_499_{numeric_id // 100 * 100}"
    if numeric_id < 1000:
        return f"500_to_999_{(numeric_id - 500) // 100 * 100 + 500}"
    return f"1000_plus_{numeric_id // 500 * 500}"


def build_skier_lookup(rows: list[dict[str, str]], *, display_names=None, sex=None, sector="CC") -> list[dict[str, Any]]:
    """Return the browser lookup that maps each athlete to a history bucket."""
    output: list[dict[str, Any]] = []
    for athlete_id, row in sorted(_latest_rows(rows).items()):
        name = _export_name(row, athlete_id, sex=sex, display_names=display_names, sector=sector)
        nation = row.get("Nation", "").strip()
        if not name:
            raise AthleteMetadataError(f"athlete {athlete_id} has no display name")
        nation, nation_code = normalize_nation(nation, athlete_id)
        output.append(
            {
                "id": athlete_id,
                "skier": name,
                "nation": nation,
                "nation_code": nation_code,
                "group": athlete_group_key(athlete_id),
            }
        )
    return output


def _typed_value(
    column: str,
    value: str,
    *,
    integer_columns: set[str],
    float_columns: set[str],
) -> Any:
    value = value.strip()
    if not value:
        return None
    if column == "ID":
        return parse_athlete_id(value)
    if column in integer_columns:
        return int(float(value))
    if column in float_columns:
        return float(value)
    return value


def display_offseason_ratings(rows: list[dict[str, str]]) -> list[dict[str, str]]:
    """Display each Summer regression once, without changing source/model rows.

    Some accepted generations defer regression until next-season replay; others
    already store it on the Summer row. Always derive display Elo from its Pelo.
    """
    output = []
    for source in rows:
        row = dict(source)
        if (
            row.get("Event") == "Offseason"
            or row.get("RaceType") == "Offseason"
            or row.get("City") == "Summer"
        ):
            for column in row:
                if column != "Elo" and not column.endswith("_Elo"):
                    continue
                previous = column.replace("Elo", "Pelo")
                raw = row.get(previous)
                if raw is None or str(raw).strip() == "":
                    continue
                value = float(raw)
                if not math.isfinite(value):
                    raise AthleteMetadataError("nonfinite offseason rating")
                row[column] = str(0.85 * value + 0.15 * 1300)
        output.append(row)
    return output


def build_grouped_athlete_histories(
    rows: list[dict[str, str]],
    *,
    elo_columns: list[str],
    integer_columns: set[str],
    float_columns: set[str],
) -> dict[str, dict[str, dict[str, list[Any]]]]:
    """Build legacy-compatible, column-oriented full histories by ID bucket."""
    if not rows:
        raise AthleteMetadataError("athlete history is empty")
    required = {"ID", "Date", "Season", "Race", *elo_columns}
    missing = sorted(required - set(rows[0]))
    if missing:
        raise AthleteMetadataError(f"athlete history is missing columns: {missing}")

    rows = display_offseason_ratings(rows)
    maxima: dict[tuple[int, int, str], float] = {}
    for row in rows:
        try:
            race_key = (int(float(row["Season"])), int(float(row["Race"])))
            for column in elo_columns:
                raw_value = row[column].strip()
                if raw_value:
                    value = float(raw_value)
                    key = (*race_key, column)
                    maxima[key] = max(maxima.get(key, value), value)
        except (KeyError, TypeError, ValueError) as error:
            raise AthleteMetadataError(
                "athlete history has invalid rating data"
            ) from error

    by_athlete: dict[int, list[dict[str, Any]]] = defaultdict(list)
    for row in rows:
        athlete_id = _athlete_id(row)
        record = {
            column: _typed_value(
                column,
                value,
                integer_columns=integer_columns,
                float_columns=float_columns,
            )
            for column, value in row.items()
        }
        race_key = (int(float(row["Season"])), int(float(row["Race"])))
        for column in elo_columns:
            raw_value = row[column].strip()
            value = float(raw_value) if raw_value else None
            maximum = maxima.get((*race_key, column))
            record[f"{column}_Pct"] = (
                value / maximum * 100 if value is not None and maximum else 0
            )
        by_athlete[athlete_id].append(record)

    groups: dict[str, dict[str, dict[str, list[Any]]]] = defaultdict(dict)
    for athlete_id in sorted(by_athlete):
        athlete_rows = sorted(
            by_athlete[athlete_id],
            key=lambda row: (row["Date"], row["Season"], row["Race"]),
        )
        groups[athlete_group_key(athlete_id)][str(athlete_id)] = {
            column: [row[column] for row in athlete_rows] for column in athlete_rows[0]
        }
    return dict(sorted(groups.items()))
