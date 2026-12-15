"""Date-bounded archive identities, independent of World Cup rating eligibility.

Raw archives provide identity evidence only. They never supply Elo values.
"""

from __future__ import annotations
import csv
import hashlib
from difflib import SequenceMatcher
from pathlib import Path
from datetime import date, datetime, timezone
from functools import lru_cache

ARCHIVES = (
    "combined_{gender}_scrape.csv",
    "all_{gender}_scrape.csv",
    "russia_{gender}_scrape.csv",
)
REGISTRY = "fis_identity_registry.csv"
# The configured results-update catalog is also required before archive-based
# prediction resolution. all_* archives remain supplemental, not substitutes.
REQUIRED_ARCHIVES = tuple(
    f"{kind}_{gender}_scrape.csv"
    for kind in ("combined", "russia")
    for gender in ("men", "ladies")
)


def archive_reader(handle, path: Path) -> csv.DictReader:
    """Validate field names before DictReader can overwrite ambiguous cells."""
    from cross_country_results_identity import IdentityError

    reader = csv.DictReader(handle, strict=True)
    fields = reader.fieldnames or []
    if (
        not {"ID", "Skier", "Date", "Nation"} <= set(fields)
        or len(fields) != len(set(fields))
        or any(not field or field != field.strip() for field in fields)
    ):
        raise IdentityError(f"Invalid or duplicate identity archive header: {path}")
    return reader


def archive_date(value: str, path: Path) -> date:
    """Require a YYYY-MM-DD calendar day, including real leap-day rules."""
    try:
        day = date.fromisoformat(value)
        if day.isoformat() != value:
            raise ValueError("expected YYYY-MM-DD")
        return day
    except (TypeError, ValueError) as error:
        raise ValueError(f"Invalid identity archive date {value!r} in {path}") from error


def require_archive_catalog(root: Path) -> tuple[Path, ...]:
    """Require the shared four-file catalog, allowing valid empty CSVs."""
    from cross_country_results_identity import IdentityError

    try:
        missing = [
            str(root / name) for name in REQUIRED_ARCHIVES
            if not (root / name).is_file()
        ]
        if missing:
            raise IdentityError(
                f"Configured identity archive catalog is incomplete: {missing}"
            )
        paths = tuple(path for sex in ("M", "L") for path in archive_paths(root, sex))
        for path in paths:
            with path.open(newline="", encoding="utf-8-sig") as handle:
                archive_reader(handle, path)
        return paths
    except (OSError, UnicodeError, csv.Error) as error:
        raise IdentityError(f"Cannot read identity archive catalog: {error}") from error


def archive_paths(root: Path, sex: str) -> list[Path]:
    gender = "men" if sex == "M" else "ladies"
    return [
        root / pattern.format(gender=gender)
        for pattern in ARCHIVES
        if (root / pattern.format(gender=gender)).is_file()
    ]


class ArchiveIndex:
    def __init__(self, root: Path, cutoff: str):
        # Imported here to keep normalization exactly the same as results mapping.
        from cross_country_results_identity import normalized_name

        require_archive_catalog(root)
        cutoff_day = archive_date(cutoff, root)
        self.names = {}
        self.metadata = {}
        self.sources = {}
        for sex in ("M", "L"):
            for path in archive_paths(root, sex):
                self.sources[str(path)] = hashlib.sha256(path.read_bytes()).hexdigest()
                with path.open(newline="", encoding="utf-8-sig") as handle:
                    reader = archive_reader(handle, path)
                    for row in reader:
                        if None in row or any(row.get(field) is None
                                              for field in ("ID", "Skier", "Date", "Nation")):
                            raise ValueError(f"Malformed identity archive row in {path}")
                        observed_day = archive_date(row["Date"], path)
                        aid, name = row["ID"].strip(), row["Skier"].strip()
                        if not aid or not name:
                            raise ValueError(f"Blank archive identity in {path}")
                        # Unknown/malformed rows must not masquerade as an
                        # empty or future-only catalog proving no prior match.
                        if observed_day >= cutoff_day:
                            continue
                        key = (sex, aid)
                        self.names.setdefault((sex, normalized_name(name)), set()).add(
                            aid
                        )
                        old = self.metadata.get(key)
                        if old is None or row["Date"] > old["Date"]:
                            self.metadata[key] = dict(
                                row, identity_archive_source=path.name
                            )

    def nearby(self, sex: str, name: str) -> list[dict]:
        from cross_country_results_identity import normalized_name

        observed = " ".join(normalized_name(name))
        candidates = []
        for (candidate_sex, aid), row in self.metadata.items():
            if candidate_sex != sex:
                continue
            score = SequenceMatcher(
                None, observed, " ".join(normalized_name(row["Skier"]))
            ).ratio()
            if score >= 0.88:
                candidates.append(
                    {
                        "canonical_id": aid,
                        "name": row["Skier"],
                        "score": round(score, 3),
                        "source": row["identity_archive_source"],
                    }
                )
        return sorted(
            candidates, key=lambda item: (-item["score"], item["canonical_id"])
        )[:5]

    def candidates(self, sex: str, name: str) -> set[str]:
        from cross_country_results_identity import normalized_name

        return self.names.get((sex, normalized_name(name)), set())


def _reconcile_registry_bindings(legacy, current):
    """Retain legacy evidence and reconcile reviewed bindings with exact indexes.

    Preserve original ordering/dictionaries. Indexing avoids a full growing-list
    scan per athlete when the unified registry contains the complete directory.
    """
    from cross_country_athlete_registry import reviewed_fis_binding, RegistryConflict

    merged, active = [], set()
    people, codes, pages = {}, {}, {}

    def append(row):
        index = len(merged)
        merged.append(row)
        active.add(index)
        people.setdefault((row["sex"], row["canonical_athlete_id"]), set()).add(index)
        codes.setdefault(row["fis_code"], set()).add(index)
        if row["fis_competitor_id"]:
            pages.setdefault(row["fis_competitor_id"], set()).add(index)

    def identity(row):
        return (row["sex"], row["canonical_athlete_id"], row["fis_competitor_id"], row["fis_code"])

    for row in legacy:
        append(row)
    for incoming in current:
        same_person = people.get((incoming["sex"], incoming["canonical_athlete_id"]), set()) & active
        for index in same_person:
            previous = merged[index]
            if identity(previous)[2:] == identity(incoming)[2:]:
                continue
            reviewed = reviewed_fis_binding([incoming], sex=incoming["sex"],
                fis_competitor_id=previous["fis_competitor_id"], fis_code=previous["fis_code"])
            if reviewed is not None:
                active.remove(index)
        overlaps = (codes.get(incoming["fis_code"], set()) |
                    pages.get(incoming["fis_competitor_id"], set())) & active
        if any(identity(merged[index]) != identity(incoming) for index in overlaps):
            raise RegistryConflict("current and legacy registry source bindings disagree")
        if not overlaps:
            append(dict(incoming))
    return [row for index, row in enumerate(merged) if index in active]


def read_registry(path: Path) -> list[dict[str, str]]:
    path = Path(path).resolve()
    files = [path]
    if path.name == REGISTRY:
        files.append(path.with_name("athlete_registry.csv"))
    signature = tuple((str(p), *(getattr(p.stat(), k) for k in
        ("st_dev", "st_ino", "st_size", "st_mtime_ns", "st_ctime_ns")))
        if p.is_file() else (str(p), None) for p in files)
    # A fresh defensive copy preserves the existing mutable-list API. File
    # changes invalidate the cache; forecasts need not reparse it per athlete.
    return [dict(row) for row in _read_registry_snapshot(str(path), signature)]


@lru_cache(maxsize=8)
def _read_registry_snapshot(path_string, signature):
    from cross_country_athlete_registry import canonical_view, load_registry
    path = Path(path_string)

    # Runtime callers still request the legacy filename. The sibling unified
    # registry is the reviewed enrichment source, not a replacement that drops
    # older reviewed bindings absent from the new file.
    rows = canonical_view(load_registry(path)) if path.is_file() else []
    unified = path.with_name("athlete_registry.csv")
    if path.name == REGISTRY and unified.is_file():
        rows = _reconcile_registry_bindings(rows, canonical_view(load_registry(unified)))
    seen, pages = {}, {}
    for row in rows:
        sex, code, aid = row["sex"], row["fis_code"], row["canonical_athlete_id"]
        if sex not in {"M", "L"} or not code.isdigit() or not aid:
            raise ValueError(f"Invalid persisted identity in {path}")
        if (sex, code) in seen:
            raise ValueError(f"Duplicate persisted FIS code in {path}: {sex}/{code}")
        seen[(sex, code)] = aid
        page = (sex, row["fis_competitor_id"])
        if page in pages and pages[page] != code:
            raise ValueError(f"Conflicting persisted FIS page in {path}: {page}")
        pages[page] = code
    return rows


@lru_cache(maxsize=8)
def prediction_archive(root: str, cutoff: str, signature: tuple = ()) -> ArchiveIndex:
    # signature invalidates the cache when catalog files change in one process.
    return load_archive_index(Path(root), cutoff)


def load_archive_index(root: Path, cutoff: str) -> ArchiveIndex:
    """Expose catalog/parse failures as the callers' non-fallback error type."""
    from cross_country_results_identity import IdentityError

    try:
        return ArchiveIndex(root, cutoff)
    except (OSError, UnicodeError, csv.Error, ValueError, KeyError) as error:
        raise IdentityError(f"Invalid identity archive catalog: {error}") from error


class PredictionIdentityHold(RuntimeError):
    """One daily official athlete has no unambiguous usable accepted identity."""


def prediction_identity(
    athlete,
    scores,
    gender: str,
    root: Path,
    cutoff: str,
    processed_name: str | None = None,
    *, allow_unrated: bool = True,
) -> dict:
    """The same exact archive and stable-ID policy used for daily results.

    Missing rating history is distinct from missing identity: archive-only athletes
    retain their canonical ID and receive an explicit 1300 rating prior.
    """
    from cross_country_results_identity import normalized_name, IdentityError

    def identity_hold(message):
        if not allow_unrated:
            raise PredictionIdentityHold(message)
        raise IdentityError(message)

    name, nation = athlete
    sex = "L" if gender.lower() in {"ladies", "women", "l"} else "M"
    code = getattr(athlete, "fis_code", "")
    page = getattr(athlete, "fis_competitor_id", "")
    registry = read_registry(root / REGISTRY)
    from cross_country_athlete_registry import (reviewed_fis_binding, RegistryConflict,
        resolve_local_id, latest_resolved_state)
    try:
        reviewed = reviewed_fis_binding(registry, sex=sex, fis_competitor_id=page, fis_code=code)
    except RegistryConflict as error:
        identity_hold(str(error))
    stable = [reviewed] if reviewed is not None else [
        r
        for r in registry
        if r["sex"] == sex
        and (
            (code and r["fis_code"] == code)
            or (page and r["fis_competitor_id"] == page)
        )
    ]
    aliases_path = root / "fis_identity_aliases.csv"
    with aliases_path.open(newline="", encoding="utf-8-sig") as handle:
        aliases = [
            r
            for r in csv.DictReader(handle)
            if r["sex"] == sex
            and (
                (code and r["fis_code"] == code)
                or (page and r["fis_competitor_id"] == page)
                or r["fis_name"] == name
            )
        ]
    bound_ids = {r["canonical_athlete_id"] for r in stable} | {
        r["canonical_id"] for r in aliases
    }
    bound_ids = {resolve_local_id(aid, sex=sex) for aid in bound_ids}
    if len(bound_ids) > 1:
        identity_hold(f"Conflicting prediction bindings: {sex}/{name}")
    if code and (any(r["fis_code"] != code for r in stable if reviewed is None)
                 or any(r["fis_code"] != code and not (
                     reviewed is not None and resolve_local_id(r["canonical_id"], sex=sex) == reviewed["canonical_athlete_id"])
                        for r in aliases)):
        identity_hold(f"Prediction FIS code changed: {sex}/{name}")
    records = scores.to_dict("records")
    by_id = {str(r["ID"]).removesuffix(".0"): r for r in records}
    if bound_ids:
        aid = next(iter(bound_ids))
        try:
            row = latest_resolved_state(records, sex=sex, local_id=aid)
        except RegistryConflict as error:
            identity_hold(str(error))
        if row is None:
            identity_hold(
                f"Persisted prediction identity lacks accepted ratings: {sex}/{aid}"
            )
        display = next(
            (
                r.get("prediction_display_name")
                for r in aliases
                if r.get("prediction_display_name")
            ),
            None,
        )
        if display:
            row["Skier"] = display
        return row
    accepted_names = {normalized_name(name)}
    if processed_name:
        accepted_names.add(normalized_name(processed_name))
    matches = {
        aid for aid, r in by_id.items() if normalized_name(r["Skier"]) in accepted_names
    }
    if len(matches) > 1:
        identity_hold(f"Ambiguous accepted prediction identity: {name}")
    if matches:
        return dict(by_id[next(iter(matches))])
    cutoff = min(cutoff, datetime.now(timezone.utc).date().isoformat())
    if not allow_unrated and any(not (root / name).is_file() for name in REQUIRED_ARCHIVES):
        identity_hold(f"Unresolved official identity; archive evidence is unavailable: {sex}/{name}")
    paths = require_archive_catalog(root)
    try:
        signature = tuple((str(path), path.stat().st_size, path.stat().st_mtime_ns,
                           path.stat().st_ctime_ns) for path in paths)
    except OSError as error:
        raise IdentityError(f"Cannot read identity archive catalog: {error}") from error
    archive = prediction_archive(str(root.resolve()), cutoff, signature)
    matches = archive.candidates(sex, name)
    if len(matches) > 1:
        identity_hold(
            f"Ambiguous archive prediction identity: {name}: {sorted(matches)}"
        )
    if matches:
        aid = next(iter(matches))
        if aid in by_id:
            return dict(by_id[aid])
        canonical_name = archive.metadata[(sex, aid)]["Skier"]
    elif archive.nearby(sex, name):
        identity_hold(
            f"Possible archive duplicate requires review: {sex}/{name}: {archive.nearby(sex, name)}"
        )
    elif code.isdigit():
        aid, canonical_name = code, name
    else:
        identity_hold(
            f"Official prediction athlete lacks stable FIS identity: {name}"
        )
    if not allow_unrated:
        identity_hold(f"No accepted rating input for official prediction identity: {sex}/{name}")
    return {
        "ID": int(aid),
        "Skier": canonical_name,
        "Nation": nation,
        **{
            column: 1300.0
            for column in (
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
        },
        "identity_match_method": "archive_unique_name"
        if matches
        else "newcomer_fis_identity",
    }
