#!/usr/bin/env python3
"""Build current XC Elo and archives from latest actual season ratings.

Optional bounded refresh mode uses the same export once. Add --refresh-source-root
and --refresh-source-ref (an available exact Ski commit), --published-root,
--change-plan and repeated --allow-change relative.json paths to the normal CLI.
Inputs must match that commit. The JSON plan records changed allowed paths,
held drift and expected published hashes; --stage-changes creates a fresh directory
containing only those changes after checking the current target preimages.
This prepares a normal data PR; it does not push, deploy or recalculate ratings.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import os
import re
import subprocess
import json
import tempfile
from collections import defaultdict
from collections.abc import Iterable
from datetime import date
from pathlib import Path
from typing import Any

from pipelines.site_all_time import build_all_time_elo
from pipelines.site_athletes import (
    display_offseason_ratings,
    load_shared_display_names,
    build_athlete_index,
    build_grouped_athlete_histories,
    build_skier_info,
    build_skier_lookup,
)
from pipelines.site_head_to_head import build_head_to_head
from pipelines.site_rankings import (
    build_rankings,
    read_csv,
    read_finalized_standings,
    write_rankings,
)
from pipelines.site_season_snapshot import (
    SeasonSnapshotError,
    build_season_snapshot,
    current_season_rows,
)

CURRENT_RATINGS = {
    "Pelo": "Elo",
    "Distance_Pelo": "Distance_Elo",
    "Distance_C_Pelo": "Distance_C_Elo",
    "Distance_F_Pelo": "Distance_F_Elo",
    "Sprint_Pelo": "Sprint_Elo",
    "Sprint_C_Pelo": "Sprint_C_Elo",
    "Sprint_F_Pelo": "Sprint_F_Elo",
    "Classic_Pelo": "Classic_Elo",
    "Freestyle_Pelo": "Freestyle_Elo",
}

ALL_TIME_RATINGS = {
    "Elo": "Overall",
    "Distance_Elo": "Distance",
    "Distance_C_Elo": "Distance C",
    "Distance_F_Elo": "Distance F",
    "Sprint_Elo": "Sprint",
    "Sprint_C_Elo": "Sprint C",
    "Sprint_F_Elo": "Sprint F",
    "Classic_Elo": "Classic",
    "Freestyle_Elo": "Freestyle",
}

HEAD_TO_HEAD_FIELDS = {
    "Distance": "distance",
    "Technique": "technique",
    "MS": "ms",
}

ELO_COLUMNS = list(CURRENT_RATINGS.values())
INTEGER_COLUMNS = {"MS", "Place", "ID", "Season", "Race", "Exp"}
FLOAT_COLUMNS = {"Age", *ELO_COLUMNS, *CURRENT_RATINGS.keys()}


class SiteDataError(RuntimeError):
    """Raised when accepted history cannot produce safe site artifacts."""


def _atomic_text(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        "w", encoding="utf-8", dir=path.parent, delete=False
    ) as handle:
        handle.write(text)
        temporary = Path(handle.name)
    temporary.replace(path)


def _read_history(path: Path, sex: str) -> list[dict[str, str]]:
    with path.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        rows = list(reader)
        fields = set(reader.fieldnames or [])
    required = {
        "Date",
        "City",
        "Country",
        "Sex",
        "Distance",
        "Technique",
        "Event",
        "Place",
        "Skier",
        "Nation",
        "ID",
        "Season",
        "Race",
        "Birthday",
        *CURRENT_RATINGS.keys(),
        *CURRENT_RATINGS.values(),
    }
    missing = sorted(required - fields)
    if missing:
        raise SiteDataError(f"{path} is missing columns: {missing}")
    if not rows:
        raise SiteDataError(f"history is empty: {path}")
    if any(row["Sex"] != sex for row in rows):
        raise SiteDataError(f"{path} contains rows outside sex {sex}")
    return rows


def _number(value: str) -> float | None:
    value = value.strip()
    return float(value) if value else None


def _typed_value(column: str, value: str) -> Any:
    value = value.strip()
    if not value:
        return None
    if column in INTEGER_COLUMNS:
        return int(float(value))
    if column in FLOAT_COLUMNS:
        return float(value)
    return value


def build_athlete_history_updates(
    rows: list[dict[str, str]], season: int
) -> dict[str, dict[str, list[Any]]]:
    """Build the prior offseason plus current-season profile overlay."""
    rows = display_offseason_ratings(rows)
    prior_offseason = [
        row
        for row in rows
        if row["Event"] == "Offseason" and int(row["Season"]) < season
    ]
    if not prior_offseason:
        raise SiteDataError(f"no offseason ratings exist before season {season}")
    rollover_season = max(int(row["Season"]) for row in prior_offseason)
    selected = [
        row
        for row in rows
        if (
            row["Event"] == "Offseason"
            and int(row["Season"]) == rollover_season
        )
        or int(row["Season"]) == season
    ]

    maxima: dict[tuple[int, int, str], float] = {}
    for row in rows:
        race_key = (int(row["Season"]), int(row["Race"]))
        for column in ELO_COLUMNS:
            value = _number(row[column])
            if value is not None:
                key = (*race_key, column)
                maxima[key] = max(maxima.get(key, value), value)

    by_athlete: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for row in selected:
        record = {
            column: _typed_value(column, value) for column, value in row.items()
        }
        race_key = (int(row["Season"]), int(row["Race"]))
        for column in ELO_COLUMNS:
            value = _number(row[column])
            maximum = maxima.get((*race_key, column))
            record[f"{column}_Pct"] = (
                value / maximum * 100 if value is not None and maximum else 0
            )
        by_athlete[row["ID"]].append(record)

    output: dict[str, dict[str, list[Any]]] = {}
    for athlete_id, athlete_rows in by_athlete.items():
        athlete_rows.sort(key=lambda row: (row["Date"], row["Season"], row["Race"]))
        columns = list(athlete_rows[0])
        output[athlete_id] = {
            column: [row[column] for row in athlete_rows] for column in columns
        }
    return output


def _birthday(value: str) -> str | None:
    value = value.strip()
    if not value or value.startswith("1700-01-01"):
        return None
    return value.split("T", 1)[0]


def build_current_table(
    rows: list[dict[str, str]], season: int
) -> list[dict[str, Any]]:
    try:
        latest = current_season_rows(rows, season)
    except SeasonSnapshotError as exc:
        raise SiteDataError(str(exc)) from exc

    ordered = sorted(
        latest.values(),
        key=lambda row: (-float(row["Elo"]), row["Skier"], int(row["ID"])),
    )
    output: list[dict[str, Any]] = []
    for place, row in enumerate(ordered, start=1):
        record: dict[str, Any] = {
            "Place": place,
            "Skier": row["Skier"],
            "Nation": row["Nation"],
            "Birthday": _birthday(row["Birthday"]),
        }
        record.update(
            {
                published: _number(row[source])
                for published, source in CURRENT_RATINGS.items()
            }
        )
        record["ID"] = int(row["ID"])
        output.append(record)
    return output


def _podium(rows: list[dict[str, str]]) -> list[dict[str, str] | None]:
    by_place = {int(row["Place"]): row for row in rows}
    return [
        {"name": by_place[place]["Skier"], "nation": by_place[place]["Nation"]}
        if place in by_place
        else None
        for place in range(1, 4)
    ]


def build_season_archive(
    rows: list[dict[str, str]], season: int
) -> tuple[list[dict[str, Any]], dict[int, list[dict[str, Any]]]]:
    grouped: dict[int, list[dict[str, str]]] = defaultdict(list)
    try:
        grouped[0] = build_season_snapshot(
            rows,
            season,
            {"Pelo": "Elo"},
            extra_metadata={"MS": "0", "Technique": ""},
        )
    except SeasonSnapshotError as exc:
        raise SiteDataError(str(exc)) from exc
    for row in rows:
        if int(row["Season"]) == season and row["Event"] != "Offseason":
            grouped[int(row["Race"])].append(row)
    if len(grouped) == 1:
        raise SiteDataError(f"season {season} contains no race results")

    summaries: list[dict[str, Any]] = []
    races: dict[int, list[dict[str, Any]]] = {}
    for race_number in sorted(grouped):
        if race_number == 0:
            race_rows = sorted(grouped[race_number], key=lambda row: -float(row["Elo"]))
            for place, row in enumerate(race_rows, start=1):
                row["Place"] = str(place)
        else:
            race_rows = sorted(grouped[race_number], key=lambda row: int(row["Place"]))
        first = race_rows[0]
        signatures = {
            (
                row["Date"],
                row["City"],
                row["Country"],
                row["Event"],
                row["Distance"],
                row["Technique"],
            )
            for row in race_rows
        }
        if len(signatures) != 1:
            raise SiteDataError(
                f"season {season} race {race_number} has inconsistent metadata"
            )
        summaries.append(
            {
                "race_number": race_number,
                "date": first["Date"],
                "city": first["City"],
                "country": first["Country"],
                "event": first["Event"],
                "distance": first["Distance"],
                "technique": first["Technique"],
                "podium": _podium(race_rows),
            }
        )
        races[race_number] = [
            {
                "place": int(row["Place"]),
                "skier": row["Skier"],
                "nation": row["Nation"],
                "id": int(row["ID"]),
                "previous_elo": float(row["Pelo"]),
                "new_elo": float(row["Elo"]),
                "change": float(row["Elo"]) - float(row["Pelo"]),
            }
            for row in race_rows
        ]
    return summaries, races


def _season_winner(
    rows: Iterable[dict[str, str]], season: int
) -> dict[str, str] | None:
    offseason = [
        row
        for row in rows
        if int(row["Season"]) == season and row["Event"] == "Offseason"
    ]
    if not offseason:
        return None
    winner = max(offseason, key=lambda row: float(row["Elo"]))
    return {"name": winner["Skier"], "nation": winner["Nation"]}


def build_seasons_index(rows: list[dict[str, str]]) -> list[dict[str, Any]]:
    seasons = sorted({int(row["Season"]) for row in rows})
    return [
        {
            "season": season,
            "race_count": len(
                {
                    int(row["Race"])
                    for row in rows
                    if int(row["Season"]) == season and row["Event"] != "Offseason"
                }
            ),
            "winner": _season_winner(rows, season),
        }
        for season in seasons
    ]


def write_site_data(
    *,
    men_history: Path,
    ladies_history: Path,
    season: int,
    output_root: Path,
    as_of: date | None = None,
    men_ranking_history: Path | None = None,
    ladies_ranking_history: Path | None = None,
    men_relay_history: Path | None = None,
    ladies_relay_history: Path | None = None,
    team_sprint_history: Path | None = None,
    finalized_standings_root: Path | None = None,
    qualification_results: Path | None = None,
    athlete_registry: Path | None = None,
    identity_translations: Path | None = None,
    display_names: Path | None = None,
    registry_source_root: Path | None = None,
    source_ref: str | None = None,
) -> None:
    if (display_names is None) != (registry_source_root is None):
        raise ValueError("display names require their accepted registry source root")
    from pipelines.cross_country_history import base_snapshot, write_manifest
    source_snapshot = base_snapshot(men_history, ladies_history, source_ref=source_ref)
    names = load_shared_display_names(registry_source_root, display_names) if display_names is not None else None
    histories = {
        "M": _read_history(men_history, "M"),
        "L": _read_history(ladies_history, "L"),
    }
    output_root = output_root.expanduser().resolve()
    # A failed repeat may leave mixed products, but must not certify them with
    # the previous successful export's source snapshot.
    (output_root / "history-source.json").unlink(missing_ok=True)
    ranking_histories = {"M": men_ranking_history, "L": ladies_ranking_history}
    relay_histories = {"M": men_relay_history, "L": ladies_relay_history}
    team_sprint_rows = (
        read_csv(
            team_sprint_history,
            {
                "Season", "Place", "Event", "Distance", "Sex", "Nation",
                "TeamMembers", "MemberIDs",
            },
        )
        if team_sprint_history is not None
        else []
    )
    for sex, rows in histories.items():
        current = build_current_table(rows, season)
        summaries, races = build_season_archive(rows, season)
        history_groups = build_grouped_athlete_histories(
            display_offseason_ratings(rows),
            elo_columns=ELO_COLUMNS,
            integer_columns=INTEGER_COLUMNS,
            float_columns=FLOAT_COLUMNS,
        )
        _atomic_text(
            output_root / f"{sex}_chrono_current.json",
            json.dumps(current, ensure_ascii=True, separators=(",", ":")),
        )
        _atomic_text(
            output_root / f"{sex}_chrono_all_time.json",
            json.dumps(
                build_all_time_elo(rows, ALL_TIME_RATINGS),
                ensure_ascii=True,
                separators=(",", ":"),
                allow_nan=False,
            ),
        )
        season_root = output_root / sex / str(season)
        _atomic_text(
            season_root / "summary.json",
            json.dumps(summaries, ensure_ascii=True),
        )
        for race_number, results in races.items():
            _atomic_text(
                season_root / f"race_{race_number}.json",
                json.dumps(results, ensure_ascii=True),
            )
        _atomic_text(
            output_root / sex / "seasons.json",
            json.dumps(build_seasons_index(rows), ensure_ascii=True),
        )
        _atomic_text(
            output_root / f"{sex}_athlete_history_updates.json",
            json.dumps(
                build_athlete_history_updates(rows, season),
                ensure_ascii=True,
                separators=(",", ":"),
            ),
        )
        _atomic_text(
            output_root / f"{sex}_all_ids.json",
            json.dumps(
                build_athlete_index(rows, display_names=names, sex=sex),
                ensure_ascii=True,
                separators=(",", ":"),
            ),
        )
        _atomic_text(
            output_root / f"{sex}_skiers_lookup.json",
            json.dumps(
                build_skier_lookup(rows, display_names=names, sex=sex),
                ensure_ascii=True,
                separators=(",", ":"),
                allow_nan=False,
            ),
        )
        for group, histories_by_id in history_groups.items():
            _atomic_text(
                output_root / sex / f"skiers_{group}.json",
                json.dumps(
                    histories_by_id,
                    ensure_ascii=True,
                    separators=(",", ":"),
                    allow_nan=False,
                ),
            )
        del history_groups
        head_to_head, race_lookup = build_head_to_head(
            rows,
            race_fields=HEAD_TO_HEAD_FIELDS,
            athlete_defaults={"MS": "0"},
            lookup_field_names={"distance", "technique"},
        )
        head_to_head_root = output_root / "head2head"
        _atomic_text(
            head_to_head_root / f"{sex}_head2head_data.json",
            json.dumps(
                head_to_head, ensure_ascii=True, separators=(",", ":"),
                allow_nan=False,
            ),
        )
        _atomic_text(
            head_to_head_root / f"{sex}_race_lookup.json",
            json.dumps(
                race_lookup, ensure_ascii=True, separators=(",", ":"),
                allow_nan=False,
            ),
        )
        _atomic_text(
            output_root / sex / "skier_info.json",
            json.dumps(
                build_skier_info(rows, sex, display_names=names),
                ensure_ascii=True,
                separators=(",", ":"),
            ),
        )
        if ranking_histories[sex] is not None:
            historical = read_csv(
                ranking_histories[sex],
                {"Event", "Season", "Place", "ID", "Skier", "Nation", "Birthday"},
            )
            relay_rows = (
                read_csv(
                    relay_histories[sex],
                    {
                        "Season", "Place", "Event", "Distance", "Sex", "Nation",
                        "TeamMembers", "MemberIDs",
                    },
                )
                if relay_histories[sex] is not None
                else []
            )
            official = read_finalized_standings(
                finalized_standings_root, "men" if sex == "M" else "ladies"
            )
            write_rankings(
                output_root,
                sex,
                build_rankings(
                    sport="cross-country",
                    history_rows=rows,
                    historical_ranking_rows=historical,
                    target_season=season,
                    as_of=as_of or date.today(),
                    team_rows=[
                        *relay_rows,
                        *(row for row in team_sprint_rows if row["Sex"] == sex),
                    ],
                    current_standings_rows=official,
                ),
            )

    from pipelines.site_official_results import write_official_results
    write_official_results(
        qualification_results=qualification_results, athlete_registry=athlete_registry,
        identity_translations=identity_translations,
        individual_ids={sex: {str(int(float(r['ID']))) for r in rows} for sex, rows in histories.items()},
        team_rows=[*team_sprint_rows, *(r for p in relay_histories.values() if p for r in read_csv(p, {'TeamMembers', 'MemberIDs'}))],
        output=output_root / 'official_results.json',
    )
    if base_snapshot(men_history, ladies_history, source_ref=source_ref) != source_snapshot:
        raise SiteDataError("base history changed during site export")
    write_manifest(output_root / "history-source.json", {
        **source_snapshot, "product": "site_projection", "season": season,
        "display_as_of": as_of.isoformat() if as_of else None,
        "model_cutoff_exclusive": None,
    })


def _file_digest(path: Path) -> str | None:
    if not path.exists():
        return None
    if path.is_symlink() or not path.is_file():
        raise ValueError(f"not a regular artifact/input: {path}")
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1048576), b""):
            digest.update(chunk)
    return digest.hexdigest()


def verify_refresh_inputs(source_root: Path, source_ref: str, paths: list[Path], *, optional_paths: Iterable[Path] = ()) -> list[dict]:
    """Bind the existing CLI's input bytes to one local immutable Ski commit; never fetch."""
    if not re.fullmatch(r"[0-9a-f]{40}", source_ref):
        raise ValueError("refresh source must be an exact Git commit")
    root = source_root.resolve()
    env = {**os.environ, "GIT_NO_LAZY_FETCH": "1", "GIT_NO_REPLACE_OBJECTS": "1", "GIT_ALLOW_PROTOCOL": ""}
    def git(*args):
        return subprocess.check_output(["git", "--no-replace-objects", "-C", str(root),
                                        "-c", "protocol.allow=never", *args], env=env).decode().strip()
    if git("rev-parse", source_ref + "^{commit}") != source_ref:
        raise ValueError("not an available immutable source commit")
    records = []
    for path in paths:
        if path.is_symlink():
            raise ValueError("symlink input is not a pinned file")
        relative = path.resolve().relative_to(root).as_posix()
        expected = git("rev-parse", source_ref + ":" + relative)
        digest = hashlib.sha1(f"blob {path.stat().st_size}\0".encode())
        with path.open("rb") as handle:
            for chunk in iter(lambda: handle.read(1048576), b""):
                digest.update(chunk)
        if digest.hexdigest() != expected:
            raise ValueError(f"input differs from pinned source: {relative}")
        records.append({"path": relative, "blob": expected, "sha256": _file_digest(path)})
    for path in optional_paths:
        if path.is_symlink():
            raise ValueError("symlink optional input is not pinned")
        relative = path.resolve().relative_to(root).as_posix()
        entry = git("ls-tree", source_ref, "--", relative)
        if not entry:
            if path.exists():
                raise ValueError(f"optional input exists outside pinned source: {relative}")
            records.append({"path": relative, "blob": None, "sha256": None, "status": "absent_neutral"})
        else:
            if not path.is_file():
                raise ValueError(f"accepted optional input is missing: {relative}")
            records.extend(verify_refresh_inputs(root, source_ref, [path]))
    return records


def plan_refresh(generated: Path, published: Path, allowed_paths: list[str], source_ref: str) -> dict:
    """Return a bounded publish-ready delta; unapproved drift is held, never copied."""
    generated, published = generated.resolve(), published.resolve()
    if generated == published or generated in published.parents or published in generated.parents:
        raise ValueError("generation and published roots must be separate")
    allowed = set(allowed_paths)
    for path in allowed:
        if Path(path).is_absolute() or ".." in Path(path).parts or not path.endswith(".json"):
            raise ValueError("allowed changes must be relative JSON paths")
    changed, held = [], []
    for path in sorted(generated.rglob("*.json")):
        relative = path.relative_to(generated).as_posix()
        if path.is_symlink():
            raise ValueError("symlink artifact is not publishable")
        old = published / relative
        before = _file_digest(old)
        after = _file_digest(path)
        if before == after:
            continue
        # Formatting-only changes are no-ops; avoid noisy large JSON publications.
        if before is not None and json.loads(old.read_bytes()) == json.loads(path.read_bytes()):
            continue
        entry = {"path": relative, "before_sha256": before, "after_sha256": after,
                 "bytes": path.stat().st_size}
        (changed if relative in allowed else held).append(entry)
    return {"source_ref": source_ref, "changed": changed, "held": held}


def stage_refresh(plan: dict, generated: Path, fresh_published: Path, stage: Path) -> None:
    """Stage only the planned paths after checking every fresh target preimage."""
    stage_resolved = stage.resolve()
    for root in (generated.resolve(), fresh_published.resolve()):
        if stage_resolved == root or root in stage_resolved.parents or stage_resolved in root.parents:
            raise ValueError("refresh stage must be separate from generated and published roots")
    if stage.exists():
        raise ValueError("refresh stage must be fresh")
    for entry in plan["changed"]:
        relative = Path(entry["path"])
        if relative.is_absolute() or ".." in relative.parts:
            raise ValueError("unsafe changed path")
        if (_file_digest(fresh_published / relative) != entry["before_sha256"]
                or _file_digest(generated / relative) != entry["after_sha256"]):
            raise ValueError(f"refresh preimage changed: {relative}")
    stage.mkdir(parents=True)
    for entry in plan["changed"]:
        relative = Path(entry["path"])
        destination = stage / relative
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.write_bytes((generated / relative).read_bytes())


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--men-history", required=True, type=Path)
    parser.add_argument("--ladies-history", required=True, type=Path)
    parser.add_argument("--season", required=True, type=int)
    parser.add_argument("--output-root", required=True, type=Path)
    parser.add_argument("--as-of", required=True, type=date.fromisoformat)
    parser.add_argument("--men-ranking-history", required=True, type=Path)
    parser.add_argument("--ladies-ranking-history", required=True, type=Path)
    parser.add_argument("--men-relay-history", required=True, type=Path)
    parser.add_argument("--ladies-relay-history", required=True, type=Path)
    parser.add_argument("--team-sprint-history", required=True, type=Path)
    parser.add_argument("--finalized-standings-root", type=Path)
    parser.add_argument("--qualification-results", type=Path)
    parser.add_argument("--athlete-registry", type=Path)
    parser.add_argument("--identity-translations", type=Path)
    parser.add_argument("--display-names", type=Path)
    parser.add_argument("--registry-source-root", type=Path)
    parser.add_argument("--refresh-source-root", type=Path)
    parser.add_argument("--refresh-source-ref")
    parser.add_argument("--published-root", type=Path)
    parser.add_argument("--change-plan", type=Path)
    parser.add_argument("--input-receipt", type=Path, help="Pin normal export inputs without staging/publishing a refresh")
    parser.add_argument("--allow-change", action="append", default=[])
    parser.add_argument("--stage-changes", type=Path)
    args = parser.parse_args()
    if (args.display_names is None) != (args.registry_source_root is None):
        parser.error("--display-names requires --registry-source-root and vice versa")
    refresh = [args.refresh_source_root, args.refresh_source_ref, args.published_root, args.change_plan]
    pin_only = args.input_receipt is not None and args.published_root is None and args.change_plan is None
    if pin_only:
        if not args.refresh_source_root or not args.refresh_source_ref:
            parser.error("--input-receipt requires an exact source root/ref")
    elif any(refresh) and (not all(refresh) or not args.allow_change):
        parser.error("refresh requires source root/ref, published root, change plan and explicit allowed paths")
    if args.allow_change and not all(refresh):
        parser.error("--allow-change requires refresh mode")
    if args.stage_changes and not all(refresh):
        parser.error("--stage-changes requires refresh mode")
    return args


def main() -> int:
    args = parse_args()
    inputs = [value for key, value in vars(args).items() if isinstance(value, Path)
              and (key.endswith("_history") or key in {"qualification_results", "athlete_registry", "identity_translations"})]
    if args.finalized_standings_root and args.finalized_standings_root.exists():
        inputs.extend(sorted(args.finalized_standings_root.rglob("*.csv")))
    pin_inputs = bool(args.change_plan or args.input_receipt)
    if args.input_receipt:
        receipt = args.input_receipt.resolve()
        source = args.refresh_source_root.resolve()
        if args.input_receipt.exists() or args.input_receipt.is_symlink() or receipt == source or source in receipt.parents:
            raise ValueError("input receipt must be new and outside the accepted source checkout")
    optional = [args.display_names] if args.display_names else []
    if pin_inputs and args.display_names:
        if args.registry_source_root.resolve() != args.refresh_source_root.resolve():
            raise ValueError("display resolver and refresh inputs must use the same accepted source root")
        # Executable label policy and its core dependencies are accepted inputs,
        # not just a trusted directory name. Check again after export below.
        shared = args.registry_source_root / "elo/python/ski/polars"
        inputs.extend(shared / name for name in (
            "athlete_registry_tools.py", "cross_country_athlete_registry.py",
            "cross_country_prediction_sources.py",
        ))
    pinned = verify_refresh_inputs(args.refresh_source_root, args.refresh_source_ref, inputs, optional_paths=optional) if pin_inputs else []
    if args.change_plan:
        generated, published = args.output_root.resolve(), args.published_root.resolve()
        if generated == published or generated in published.parents or published in generated.parents:
            raise ValueError("generation and published roots must be separate")
        if args.output_root.exists():
            raise ValueError("refresh output root must be fresh")
    write_site_data(
        men_history=args.men_history,
        ladies_history=args.ladies_history,
        season=args.season,
        output_root=args.output_root,
        as_of=args.as_of,
        men_ranking_history=args.men_ranking_history,
        ladies_ranking_history=args.ladies_ranking_history,
        men_relay_history=args.men_relay_history,
        ladies_relay_history=args.ladies_relay_history,
        team_sprint_history=args.team_sprint_history,
        finalized_standings_root=args.finalized_standings_root,
        qualification_results=args.qualification_results,
        athlete_registry=args.athlete_registry,
        identity_translations=args.identity_translations,
        display_names=args.display_names,
        registry_source_root=args.registry_source_root,
        source_ref=args.refresh_source_ref,
    )
    if pin_inputs:
        if verify_refresh_inputs(args.refresh_source_root, args.refresh_source_ref, inputs, optional_paths=optional) != pinned:
            raise ValueError("source inputs changed during export")
    if args.input_receipt:
        _atomic_text(args.input_receipt, json.dumps({
            "status": "exported", "source_ref": args.refresh_source_ref,
            "inputs": pinned, "generator_sha256": _file_digest(Path(__file__)),
            "display_resource_absent_neutral": any(row.get("status") == "absent_neutral" for row in pinned),
            "identity_adoption": False,
        }, indent=2) + "\n")
    if args.change_plan:
        plan = plan_refresh(args.output_root, args.published_root, args.allow_change, args.refresh_source_ref)
        plan["inputs"] = pinned
        if args.stage_changes:
            stage_refresh(plan, args.output_root, args.published_root, args.stage_changes)
        _atomic_text(args.change_plan, json.dumps(plan, indent=2) + "\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
