"""Detect, validate, and render hosted Nordic Numbers weekly recaps."""

from __future__ import annotations

import argparse
import base64
import csv
import hashlib
import io
import json
import math
import os
import re
import shutil
import subprocess
import tempfile
from dataclasses import dataclass
from datetime import date, datetime, timedelta
from pathlib import Path

SUPPORTED_SPORTS = {
    "alpine": "alpine",
    "cross-country": "ski",
    "skijump": "skijump",
    "biathlon": "biathlon",
}
SPORT_LABELS = {
    "alpine": "Alpine",
    "cross-country": "Cross Country",
    "skijump": "Ski Jumping",
    "biathlon": "Biathlon",
}
GENDERS = ("men", "ladies")
ARTIFACT_TYPES = ("elo_change", "standings_predictions", "magic_numbers")
# Raw CSV spellings consumed by alpine_feature_state.R before R's make.names.
ALPINE_RATINGS = tuple(stream + suffix for suffix in ("Elo", "Pelo")
                       for stream in ("", "Downhill_", "Super G_", "Giant Slalom_", "Slalom_", "Combined_", "Tech_", "Speed_"))


def _classified_numeric(value):
    text = str(value).strip()
    if not re.fullmatch(r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?", text):
        raise ValueError("invalid classified numeric value")
    return float(text)


class WeeklyRecapError(RuntimeError):
    """Raised when weekly recap inputs or outputs are unsafe to publish."""


@dataclass(frozen=True, order=True)
class RecapSport:
    content_name: str
    ski_name: str


def _parse_schedule_date(value: str) -> date:
    for format_string in ("%m/%d/%Y", "%Y-%m-%d"):
        try:
            return datetime.strptime(value.strip(), format_string).date()
        except ValueError:
            continue
    raise WeeklyRecapError(f"unsupported schedule date: {value!r}")


def _history_date(value):
    try:
        parsed = date.fromisoformat(value[:10])
        if len(value) != 10:
            if value[10] not in {"T", " "}:
                raise ValueError("invalid suffix")
            datetime.fromisoformat(value)
        return parsed
    except (TypeError, ValueError, IndexError) as exc:
        raise WeeklyRecapError("invalid accepted history date") from exc


def _has_recent_race(schedule: Path, logical_date: date) -> bool:
    start = logical_date - timedelta(days=7)
    end = logical_date - timedelta(days=1)
    try:
        with schedule.open(newline="", encoding="utf-8-sig") as handle:
            rows = list(csv.DictReader(handle))
    except OSError as exc:
        raise WeeklyRecapError(f"cannot read schedule {schedule}: {exc}") from exc
    return any(
        start <= _parse_schedule_date(row.get("Date", "")) <= end for row in rows
    )


def detect_recap_sports(ski_root: Path, logical_date: date) -> tuple[RecapSport, ...]:
    if logical_date.weekday() != 0:
        return ()
    eligible = []
    for content_name, ski_name in SUPPORTED_SPORTS.items():
        schedule = ski_root / ski_name / "polars" / "excel365" / "races.csv"
        if _has_recent_race(schedule, logical_date):
            eligible.append(RecapSport(content_name, ski_name))
    return tuple(sorted(eligible))


RESULTS_RECEIPTS = {
    "alpine": ("alpine-site-data-update.yml", "alpine-daily-pipeline"),
    "cross-country": ("cross-country-site-data-update.yml", "cross-country-daily-pipeline"),
    "skijump": ("ski-jumping-results-update.yml", "ski-jumping-results"),
    "biathlon": ("biathlon-site-data-update.yml", "biathlon-results"),
}


def verify_results_receipts(repo: str, logical_date: date, sports: tuple[str, ...], report: Path, *, event_projector=None) -> None:
    cutoff = str(logical_date - timedelta(days=1))
    def get(endpoint):
        result = subprocess.run(["gh", "api", f"repos/{repo}/{endpoint}"], text=True, capture_output=True, check=True, timeout=45)
        return json.loads(result.stdout)
    receipts = {}
    for sport in sports:
        workflow, prefix = RESULTS_RECEIPTS[sport]
        # Examine the newest matching attempt, never an older successful attempt
        # behind a newer failure for the same cutoff.
        for page in range(1, 11):
            runs = get(f"actions/workflows/{workflow}/runs?per_page=100&page={page}")["workflow_runs"]
            for run in runs:
                artifacts = get(f"actions/runs/{run['id']}/artifacts?per_page=100")["artifacts"]
                matching = [a for a in artifacts if a["name"] == f"{prefix}-{cutoff}-{run['id']}"]
                if not matching:
                    continue
                if len(matching) != 1:
                    raise WeeklyRecapError("normal results artifact is ambiguous")
                receipts[sport] = {"status": run["conclusion"], "run_url": run["html_url"]}
                if event_projector is not None and run["conclusion"] == "success":
                    projected = event_projector(sport, run, matching[0])
                    if projected is not None:
                        if set(projected) == {"identity_coverage"}:
                            receipts[sport]["identity_coverage"] = projected["identity_coverage"]
                        else:
                            receipts[sport]["event_projection"] = projected
                if run["conclusion"] == "failure" and sport == "alpine":
                    try:
                        receipts[sport] = _quarantined_results(repo, sport, run, logical_date)
                    except (ValueError, KeyError, TypeError, OSError, subprocess.SubprocessError) as exc:
                        receipts[sport]["quarantine_error"] = str(exc)
                        try:
                            from pipelines.recap_migration_deferral import verify_migration_deferral
                            receipts[sport] = verify_migration_deferral(repo, run, logical_date)
                        except (ValueError, KeyError, TypeError, OSError, subprocess.SubprocessError) as migration_exc:
                            receipts[sport]["migration_error"] = str(migration_exc)
                break
            if sport in receipts or len(runs) < 100:
                break
    report.parent.mkdir(parents=True, exist_ok=True)
    report.write_text(json.dumps({"schema_id": "nordicnumbers.weekly-recap-results/v1",
                                 "logical_date": str(logical_date), "cutoff": cutoff,
                                 "receipts": receipts}, indent=2)+"\n")
    missing = [sport for sport in sports if receipts.get(sport, {}).get("status") not in {"success", "partial"}]
    if missing:
        raise WeeklyRecapError(f"completed results receipts missing or failed through {cutoff}: {missing}; see {report}")


def _quarantined_results(repo, sport, run, logical_date):
    """Reuse the merged controller's authenticated identity-only proof, not its failure label."""
    from pipelines import results_identity_continuation as identity
    attempt = str(run["run_attempt"])
    proof = identity._artifact_json(repo, run, f"identity-quarantine-{run['id']}-{attempt}", "continuation-proof.json")
    saved = json.loads(base64.b64decode(proof["snapshot"]["base64"], validate=True))
    cutoff = logical_date - timedelta(days=1)
    if saved.get("as_of") != str(cutoff) or saved.get("logical_date") not in {str(cutoff), str(logical_date)}:
        raise ValueError("quarantine does not cover this recap cutoff/week")
    verified = identity.verify_quarantine(repo, sport, str(run["id"]), attempt,
                                          saved["logical_date"], saved["ski_commit"])
    if verified != proof:
        raise ValueError("quarantine evidence changed during verification")
    decision = json.loads(base64.b64decode(proof["decision"]["base64"], validate=True))
    return {"status": "partial", "run_url": run["html_url"],
            "run_id": str(run["id"]), "attempt": attempt,
            "accepted_histories": saved["histories"],
            "accepted_schedule_sha256": saved["schedule_sha256"],
            "unresolved_identity_rows": decision["unresolved_count"],
            "proof_sha256": hashlib.sha256(json.dumps(proof, sort_keys=True).encode()).hexdigest()}


def _coverage(path, logical_date, sports):
    value = json.loads(path.read_text())
    if (value.get("schema_id") != "nordicnumbers.weekly-recap-results/v1"
            or value.get("logical_date") != str(logical_date)
            or value.get("cutoff") != str(logical_date - timedelta(days=1))
            or set(value.get("receipts", {})) != set(sports)
            or any(r.get("status") not in {"success", "partial"} for r in value["receipts"].values())):
        raise WeeklyRecapError("invalid recap results coverage")
    return value


def model_sports(inputs, intended, *, allow_empty=False):
    """Derive model scope without fabricating ratings for accepted raw intake."""
    from pipelines.recap_identity_coverage import pending
    if not inputs or inputs.get("intended_sports", list(intended)) != list(intended):
        raise WeeklyRecapError("recap intended coverage differs")
    weekly = inputs.get("weekly_coverage", {})
    modeled = []
    for sport in intended:
        item = weekly.get(sport, {})
        if item.get("status", "available") == "unavailable":
            receipt = inputs["results_coverage"]["receipts"][sport]
            migration = (sport == "alpine" and receipt.get("status") == "partial"
                         and receipt.get("partial_reason") == "migration_deferred"
                         and item.get("reason") == "migration_deferred_no_usable_week_results")
            gap = pending(receipt)
            identity = (sport in {'alpine', 'skijump'} and receipt.get("status") == "success" and gap is not None
                        and gap['logical_date'] == inputs['logical_date']
                        and gap.get('sport', 'skijump') == sport)
            empty_week = (item.get("reason") == "identity_pending_no_usable_week_results"
                          and item.get("accepted_rows") == 0)
            missing = item.get("missing_required_gender_histories", [])
            missing_evidence = {e['gender'] for e in inputs.get('histories', [])
                                if e.get('sport') == sport and e.get('rows') == 0}
            missing_gender = (item.get("reason") == "identity_pending_required_gender_history_unavailable"
                              and isinstance(missing, list) and bool(missing)
                              and set(missing) <= set(GENDERS) and set(missing) == missing_evidence
                              and type(item.get('accepted_rows')) is int and item['accepted_rows'] >= 0)
            if not ((migration and item.get("accepted_rows") == 0)
                    or (identity and (empty_week or missing_gender))):
                raise WeeklyRecapError("unsupported unavailable recap sport")
        elif item.get("status", "available") == "available" and item.get("accepted_rows", 0) > 0:
            if any(e.get('sport') == sport and e.get('rows') == 0 for e in inputs.get('histories', [])):
                raise WeeklyRecapError("modeled sport lacks a required gender history")
            modeled.append(sport)
        else:
            raise WeeklyRecapError("no usable accepted results in the recap week")
    if (not modeled and not allow_empty) or inputs.get("model_sports", modeled) != modeled:
        raise WeeklyRecapError("invalid or empty recap model scope")
    return tuple(modeled)


def prepare_recap_histories(ski_root: Path, logical_date: date, sports: tuple[str, ...], report: Path, output_root: Path,
                            results_report: Path | None = None) -> None:
    """Use accepted results, excluding Monday and later rows, in an isolated checkout."""
    if output_root.resolve() == ski_root.resolve() or ski_root.resolve() in output_root.resolve().parents:
        raise WeeklyRecapError("prepared histories must be outside the source checkout")
    from pipelines.recap_identity_coverage import pending, validate
    evidence = []
    prepared = {}
    coverage = _coverage(results_report, logical_date, sports) if results_report else None
    weekly = {}
    for sport in sports:
        if sport not in SUPPORTED_SPORTS:
            raise WeeklyRecapError(f"unsupported recap sport: {sport}")
        root = ski_root / SUPPORTED_SPORTS[sport] / "polars"
        destination = output_root / sport
        destination.mkdir(parents=True, exist_ok=True)
        weekly[sport] = {"accepted_rows": 0, "accepted_through": {}, "status": "available"}
        missing_required_gender_histories = []
        if coverage and coverage["receipts"][sport]["status"] == "partial":
            schedule = root / "excel365/races.csv"
            if hashlib.sha256(schedule.read_bytes()).hexdigest() != coverage["receipts"][sport]["accepted_schedule_sha256"]:
                raise WeeklyRecapError("quarantine accepted schedule differs from consumed source")
        for name in ("races.csv", "elevation.csv", "fis_identity_aliases.csv"):
            if (root / "excel365" / name).is_file():
                shutil.copy2(root / "excel365" / name, destination / name)
            else:
                (destination / name).unlink(missing_ok=True)
        for name in ("races.csv", "elevation.csv", "fis_identity_aliases.csv"):
            p = destination / name
            prepared[f"{sport}/{name}"] = {"sha256": hashlib.sha256(p.read_bytes()).hexdigest()} if p.is_file() else {"status": "absent"}
        for gender in GENDERS:
            source = root / ("relay/excel365" if sport == "skijump" else "excel365") / f"{gender}_chrono.csv"
            target = destination / f"{gender}_chrono.csv"
            original = None
            if coverage and coverage["receipts"][sport].get("identity_coverage") is not None:
                identity = validate(coverage["receipts"][sport]["identity_coverage"])
                if identity['logical_date'] != str(logical_date) or identity.get('sport', 'skijump') != sport:
                    raise WeeklyRecapError("accepted identity coverage week differs")
                repository = ski_root.resolve().parents[1]
                relative = str(source.resolve().relative_to(repository))
                products = identity['accepted_history_products']
                matches = [v for v in products if v['path'] == relative]
                if source.is_symlink() or len(matches) != 1:
                    raise WeeklyRecapError("accepted identity rating history role differs")
                product = matches[0]
                git_env = dict(os.environ, GIT_NO_LAZY_FETCH='1', GIT_ALLOW_PROTOCOL='',
                               GIT_NO_REPLACE_OBJECTS='1', GIT_TERMINAL_PROMPT='0')
                head = subprocess.check_output(['git','-C',str(repository),'rev-parse','HEAD'],
                    env=git_env, text=True).strip()
                if head != identity['accepted_ski_commit']:
                    raise WeeklyRecapError("accepted identity rating history checkout differs")
                if sport == 'alpine' and product.get('sha256') is None and product.get('git_blob') is None:
                    listed = subprocess.check_output(['git','-C',str(repository),'ls-tree',head,'--',relative],
                        env=git_env, text=True)
                    if listed or source.exists() or pending(coverage['receipts'][sport]) is None:
                        raise WeeklyRecapError("unproven absent Alpine rating history")
                    # No placeholder history or rows: this sport cannot enter the
                    # unchanged two-gender model contract. Bind absence explicitly.
                    if target.exists() or target.is_symlink():
                        raise WeeklyRecapError("unexpected prepared absent history")
                    missing_required_gender_histories.append(gender)
                    weekly[sport]['accepted_through'][gender] = None
                    evidence.append(dict(sport=sport, gender=gender, source=str(source),
                        source_sha256=None, source_state='absent_in_bound_commit', rows=0,
                        latest_result_date=None, cutoff=str(logical_date-timedelta(days=1))))
                    continue
                original = source.read_bytes()
                expected_size = product.get('bytes') if sport == 'skijump' else int(subprocess.check_output(
                    ['git','-C',str(repository),'cat-file','-s',head+':'+relative], env=git_env, text=True))
                blob = hashlib.sha1(b'blob '+str(len(original)).encode()+b'\0'+original).hexdigest()
                pins = subprocess.check_output(['git','-C',str(repository),'rev-parse',head+':'+relative],
                    env=git_env, text=True).strip()
                if (hashlib.sha256(original).hexdigest() != product['sha256']
                        or len(original) != expected_size or pins != product['git_blob']
                        or blob != product['git_blob']):
                    raise WeeklyRecapError("accepted identity rating product Git binding differs")
            if original is None:
                original = source.read_bytes()
            if coverage and coverage["receipts"][sport]["status"] == "partial":
                declared = coverage["receipts"][sport]["accepted_histories"][gender]
                if hashlib.sha256(original).hexdigest() != declared["sha256"]:
                    raise WeeklyRecapError("quarantine accepted history differs from consumed source")
            with io.TextIOWrapper(io.BytesIO(original), newline="", encoding="utf-8-sig") as handle:
                reader = csv.DictReader(handle)
                fields = reader.fieldnames
                if not fields or len(set(fields)) != len(fields) or not {"Date", "ID"} <= set(fields):
                    raise WeeklyRecapError("invalid accepted history schema")
                rows = []
                for row in reader:
                    if None in row or not row.get("ID"):
                        raise WeeklyRecapError("invalid accepted history row")
                    if coverage and sport == "alpine" and coverage["receipts"][sport]["status"] == "partial":
                        # Mirror alpine_classified_history's minimum result contract.
                        if not {"Event", "Place"} <= set(fields) or not row.get("Event"):
                            raise WeeklyRecapError("classified accepted history schema missing")
                        if not set(ALPINE_RATINGS) <= set(fields):
                            raise WeeklyRecapError("Alpine recap rating columns missing")
                        if row["Event"] != "Offseason":
                            try:
                                place = _classified_numeric(row["Place"])
                                valid_place = place >= 1 and place.is_integer()
                            except (ValueError, TypeError):
                                valid_place = False
                            if not valid_place or ("result_status" in fields and row["result_status"] != "FINISHED"):
                                raise WeeklyRecapError("nonclassified accepted result in partial recap")
                            # Weekly Elo change directly consumes Elo; the recap
                            # feature builder consumes Pelo and discipline lags.
                            # Preserve legacy blank discipline values for the
                            # existing R imputation; never synthesize a rating.
                            try:
                                valid_rating = all(math.isfinite(_classified_numeric(row[key])) for key in ("Elo", "Pelo"))
                                valid_rating = valid_rating and all(not row[key].strip() or math.isfinite(_classified_numeric(row[key])) for key in ALPINE_RATINGS)
                            except (ValueError, TypeError, AttributeError):
                                valid_rating = False
                            if not valid_rating:
                                raise WeeklyRecapError("invalid usable Alpine recap rating")
                    if _history_date(row["Date"]) < logical_date:
                        rows.append(row)
            if not fields or (not rows and not (coverage and pending(coverage['receipts'][sport]) is not None)):
                raise WeeklyRecapError(f"empty accepted recap history: {source}")
            if not rows:
                missing_required_gender_histories.append(gender)
            with tempfile.NamedTemporaryFile(mode="w", newline="", encoding="utf-8", dir=target.parent, delete=False) as handle:
                writer = csv.DictWriter(handle, fields); writer.writeheader(); writer.writerows(rows)
                temporary = Path(handle.name)
            temporary.replace(target)
            real_dates = [row["Date"][:10] for row in rows if row.get("Event") != "Offseason"]
            weekly[sport]["accepted_rows"] += sum(str(logical_date - timedelta(days=7)) <= d < str(logical_date) for d in real_dates)
            weekly[sport]["accepted_through"][gender] = max(real_dates, default=None)
            evidence.append({"sport": sport, "gender": gender, "source": str(source),
                             "source_sha256": hashlib.sha256(original).hexdigest(), "rows": len(rows),
                             "latest_result_date": max(real_dates, default=None), "cutoff": str(logical_date - timedelta(days=1))})
        if missing_required_gender_histories:
            # The existing R/standings/product contract requires both genders.
            # Retain any usable rows; never mislabel a positive count as zero.
            weekly[sport].update(status='unavailable',
                reason='identity_pending_required_gender_history_unavailable',
                missing_required_gender_histories=missing_required_gender_histories)
        elif coverage and not weekly[sport]["accepted_rows"]:
            if pending(coverage["receipts"][sport]) is not None:
                weekly[sport]["reason"] = "identity_pending_no_usable_week_results"
            elif coverage["receipts"][sport].get("partial_reason") == "migration_deferred":
                weekly[sport]["reason"] = "migration_deferred_no_usable_week_results"
            else:
                raise WeeklyRecapError("no usable accepted results in the recap week")
            weekly[sport]["status"] = "unavailable"
    modeled = [sport for sport in sports if weekly[sport]["status"] == "available"]
    if not modeled and not (coverage and any(pending(coverage["receipts"][sport]) is not None for sport in sports)
                            and all(w['status'] == 'unavailable' for w in weekly.values())):
        raise WeeklyRecapError("no usable accepted results in the recap week")
    report.parent.mkdir(parents=True, exist_ok=True)
    report.write_text(json.dumps({"logical_date": str(logical_date), "histories": evidence, "prepared_metadata": prepared,
                                 "results_coverage": coverage, "weekly_coverage": weekly, "intended_sports": list(sports), "model_sports": modeled}, indent=2)+"\n")
    (output_root / "recap-scope.json").write_text(json.dumps({"intended_sports": list(sports), "model_sports": modeled,
        "weekly_coverage": weekly, "results_coverage": coverage}, sort_keys=True)+"\n")
    if results_report:
        shutil.copyfile(results_report, output_root / "results-receipts.json")


def prepare_elevation_history(data_root: Path) -> None:
    elevations_path = data_root / "elevation.csv"
    try:
        with elevations_path.open(newline="", encoding="utf-8-sig") as handle:
            elevations = {
                row["City"].strip().casefold(): row["Elevation"].strip()
                for row in csv.DictReader(handle)
                if row.get("City", "").strip()
            }
        for gender in GENDERS:
            source = data_root / f"{gender}_chrono.csv"
            output = data_root / f"{gender}_chrono_elevation.csv"
            with source.open(newline="", encoding="utf-8-sig") as source_handle:
                reader = csv.DictReader(source_handle)
                if not reader.fieldnames:
                    raise WeeklyRecapError(f"history has no header: {source}")
                fieldnames = [*reader.fieldnames]
                if "Elevation" not in fieldnames:
                    fieldnames.append("Elevation")
                with tempfile.NamedTemporaryFile(
                    mode="w",
                    newline="",
                    encoding="utf-8",
                    dir=data_root,
                    delete=False,
                ) as output_handle:
                    writer = csv.DictWriter(output_handle, fieldnames=fieldnames)
                    writer.writeheader()
                    for row in reader:
                        row["Elevation"] = elevations.get(
                            row.get("City", "").strip().casefold(), "0"
                        )
                        writer.writerow(row)
                    temporary = Path(output_handle.name)
            temporary.replace(output)
    except OSError as exc:
        raise WeeklyRecapError(
            f"cannot prepare elevation history: {exc}"
        ) from exc


def _load_artifact(path: Path, *, allow_empty: bool = False) -> dict:
    try:
        document = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise WeeklyRecapError(f"cannot read recap artifact {path}: {exc}") from exc
    headers = document.get("headers")
    rows = document.get("rows")
    if not isinstance(headers, list) or not headers:
        raise WeeklyRecapError(f"recap artifact has no headers: {path}")
    if not isinstance(rows, list) or (not rows and not allow_empty):
        raise WeeklyRecapError(f"recap artifact has no rows: {path}")
    if any(not isinstance(row, list) or len(row) != len(headers) for row in rows):
        raise WeeklyRecapError(f"recap rows do not match headers: {path}")
    return document


def validate_sport_artifacts(data_root: Path, sport: str) -> tuple[Path, ...]:
    sport_root = data_root / sport
    from pipelines.weekly_recap_standings import artifact_types, read_availability, RECEIPT
    kinds = artifact_types(sport_root) if sport == "alpine" else ARTIFACT_TYPES
    if kinds != ARTIFACT_TYPES:
        stale = [sport_root / f"{g}_{k}.json" for g in GENDERS for k in ARTIFACT_TYPES if k not in kinds]
        if any(p.exists() for p in stale):
            raise WeeklyRecapError("unavailable standings artifacts must be absent")
    expected = tuple(
        sport_root / f"{gender}_{artifact_type}.json"
        for gender in GENDERS
        for artifact_type in kinds
    )
    for path in expected:
        _load_artifact(path, allow_empty=path.name.endswith("_elo_change.json"))
    return expected + ((sport_root / RECEIPT,) if sport == "alpine" and read_availability(sport_root) else ())


def _weekly_elo_preview(
    sports: tuple[str, ...], data_root: Path
) -> dict[str, list[dict[str, object]]]:
    preview: dict[str, list[dict[str, object]]] = {"men": [], "women": []}
    required = {"Skier", "Nation", "Change"}
    for sport in sports:
        for gender in GENDERS:
            path = data_root / sport / f"{gender}_elo_change.json"
            document = _load_artifact(path, allow_empty=True)
            headers = document["headers"]
            if missing := sorted(required - set(headers)):
                raise WeeklyRecapError(
                    f"Elo preview artifact is missing columns {missing}: {path}"
                )
            indexes = {name: headers.index(name) for name in required}
            preview_gender = "men" if gender == "men" else "women"
            for row in document["rows"]:
                try:
                    change = float(row[indexes["Change"]])
                except (TypeError, ValueError) as exc:
                    raise WeeklyRecapError(
                        f"invalid Elo change in recap artifact: {path}"
                    ) from exc
                if change <= 0:
                    continue
                preview[preview_gender].append(
                    {
                        "athlete": str(row[indexes["Skier"]]),
                        "nation": str(row[indexes["Nation"]]),
                        "sport": SPORT_LABELS[sport],
                        "elo_change": round(change, 1),
                    }
                )
    for gender in preview:
        preview[gender] = sorted(
            preview[gender],
            key=lambda athlete: (
                -float(athlete["elo_change"]),
                str(athlete["athlete"]),
                str(athlete["sport"]),
            ),
        )[:3]
    return preview


def _preview_front_matter(
    preview: dict[str, list[dict[str, object]]]
) -> list[str]:
    lines = [
        'description: "The biggest men\'s and women\'s Elo gains across Nordic Numbers this week."',
        "weekly_recap_preview:",
    ]
    for gender in ("men", "women"):
        lines.append(f"  {gender}:")
        for athlete in preview[gender]:
            lines.extend(
                (
                    f"    - athlete: {json.dumps(athlete['athlete'], ensure_ascii=False)}",
                    f"      nation: {json.dumps(athlete['nation'], ensure_ascii=False)}",
                    f"      sport: {json.dumps(athlete['sport'], ensure_ascii=False)}",
                    f"      elo_change: {athlete['elo_change']:.1f}",
                )
            )
    return lines


def render_post(logical_date: date, sports: tuple[str, ...], data_root: Path,
                results_report: Path | None = None, input_report: Path | None = None) -> str:
    # Detect runs as a pinned standalone temp script before the Blog checkout.
    # Only rendering needs the package-backed disclosure.
    from pipelines.recap_event_coverage import NC_DISCLOSURE

    if logical_date.weekday() != 0:
        raise WeeklyRecapError("weekly recap date must be a Monday")
    if not sports:
        raise WeeklyRecapError("cannot render a weekly recap without sports")
    unknown = set(sports) - set(SUPPORTED_SPORTS)
    if unknown:
        raise WeeklyRecapError(f"unsupported recap sports: {sorted(unknown)}")
    coverage = _coverage(results_report, logical_date, sports) if results_report else None
    inputs = json.loads(input_report.read_text()) if input_report else None
    if coverage and (not inputs or inputs.get("results_coverage") != coverage or inputs.get("logical_date") != str(logical_date)):
        raise WeeklyRecapError("recap coverage does not match consumed input receipt")
    modeled = model_sports(inputs, sports) if coverage else sports
    for sport in modeled:
        validate_sport_artifacts(data_root, sport)
    from pipelines.recap_identity_coverage import pending
    partial = coverage and any(r["status"] == "partial" or pending(r) is not None
                               for r in coverage["receipts"].values())

    start = logical_date - timedelta(days=7)
    end = logical_date - timedelta(days=1)
    date_key = logical_date.strftime("%Y%m%d")
    preview = _weekly_elo_preview(modeled, data_root)
    lines = [
        "---",
        f'title: "Weekly Recap for week of {start.strftime("%m/%d/%Y")} to {end.strftime("%m/%d/%Y")}"',
        f"date: {logical_date.isoformat()}T02:00:00+00:00",
        "draft: false",
        'tags: ["recap", "skiing", "weekly-recap", "standings", "elo"]',
        *_preview_front_matter(preview),
        "---",
        "",
    ]
    lines += [NC_DISCLOSURE, ""]
    if partial:
        lines = [line.replace("The biggest men's and women's Elo gains across Nordic Numbers this week.",
                              "Weekly Elo changes and projections from accepted results; some results are unavailable.") for line in lines]
        lines += ["**Partial recap — accepted results only.** Missing results are not counted and are not treated as zero results.", ""]
    headings = {
        "elo_change": "Elo Change",
        "standings_predictions": "Standings Predictions",
        "magic_numbers": "Magic Numbers",
    }
    for sport in sports:
        lines.extend([f"## {SPORT_LABELS[sport]}", ""])
        from pipelines.recap_identity_coverage import pending
        identity_evidence = coverage['receipts'][sport].get('identity_coverage') if coverage else None
        if identity_evidence is not None:
            from pipelines.recap_identity_coverage import validate
            unsupported = [e for e in validate(identity_evidence)['events'] if e['support'] == 'unsupported']
            if unsupported:
                lines += [f"**Unsupported source contexts:** {len(unsupported)} Mixed/team contexts are retained in the intake evidence; "
                          "this recap adapter does not certify their physical-phase completeness.", ""]
        identity = pending(coverage['receipts'][sport]) if coverage else None
        if identity is not None:
            withheld = [e for e in identity['events'] if e['withheld_reason'] is not None]
            counts = {}
            for event in withheld:
                counts[event['withheld_reason']] = counts.get(event['withheld_reason'], 0) + 1
            labels = {'result_observation_conflict':'conflicting source results', 'identity_pending':'identity review', 'canonical_metadata_pending':'canonical metadata review',
                      'canonical_consumer_namespace_pending':'canonical namespace review',
                      'coupled_rating_season_pending':'dependent season rating component',
                      'canonical_state_authority_pending':'canonical state authority review',
                      'unsupported_zero_rating_cohort':'unsupported zero-rating cohort',
                      'rating_season_boundary_pending':'rating season boundary review',
                      'source_context_conflict':'retained source-context conflict review'}
            reasons = '; '.join(f"{labels[k]}: {v} event contexts" for k,v in sorted(counts.items()))
            through = '; '.join(f"{gender}: {inputs['weekly_coverage'][sport]['accepted_through'][gender] or 'none'}" for gender in GENDERS)
            lines += [f"**Partial rating coverage.** Accepted raw results are retained; {len(withheld)} source event contexts "
                      f"({sum(e['raw_count'] for e in withheld)} source appearances) are withheld from ratings: {reasons}. "
                      "Unresolved entrants are not removed to rate a smaller field. Missing ratings are not zero results. "
                      f"Accepted rated results through {through}; cutoff: {end}. "
                      "Physical phase completeness is not certified by this intake receipt.", ""]
            if sport not in modeled:
                week = inputs['weekly_coverage'][sport]
                if week.get('reason') == 'identity_pending_required_gender_history_unavailable':
                    missing = ', '.join(week['missing_required_gender_histories'])
                    lines += [f"**Unavailable for {start}–{end}.** The normal two-gender recap lacks a required accepted history ({missing}). "
                              f"The {week['accepted_rows']} accepted rated week rows remain retained; "
                              "no Elo changes, standings or projections were calculated for this section.", ""]
                    continue
                lines += [f"**Unavailable for {start}–{end}.** No usable accepted rated rows exist for this sport in the week. "
                          "No Elo changes, standings or projections were calculated for this section.", ""]
                continue
        if coverage and coverage["receipts"][sport]["status"] == "partial":
            weekly = inputs["weekly_coverage"][sport]
            receipt = coverage["receipts"][sport]
            if receipt.get("partial_reason") == "migration_deferred":
                affected = "; ".join(f"{event['date']} {event['sex']} {event['distance']}" for event in receipt["deferred_events"])
                lines += [f"Results withheld pending the rating-state/performance-view migration: {affected}. "
                          "These acquired results have not been promoted to accepted history. Standings and projections using accepted results may be incomplete.", ""]
            if sport not in modeled:
                through = "; ".join(f"{gender}: {weekly['accepted_through'][gender] or 'none'}" for gender in GENDERS)
                lines += [f"**Unavailable for {start}–{end}.** Alpine result promotion is deferred pending the reviewed rating-state/performance-view migration. "
                          f"Accepted results have no usable rows in this week (last accepted result dates: {through}; cutoff: {end}). "
                          "No Alpine Elo changes, standings or projections were calculated. Missing results are not zero results. "
                          f"[Results update and retained migration evidence]({coverage['receipts'][sport]['run_url']}).", ""]
                continue
            through = "; ".join(f"{gender}: {weekly['accepted_through'][gender] or 'none'}" for gender in GENDERS)
            lines += [f"Results coverage for {start}–{end} is incomplete. This section uses accepted results only "
                      f"(last accepted result dates: {through}; cutoff: {end}). Latest standings and projections may be incomplete. "
                      "Missing results remain unknown and are not counted as zero. "
                      f"[Results update and retained deferral evidence]({coverage['receipts'][sport]['run_url']}).", ""]
        from pipelines.weekly_recap_standings import artifact_types, read_availability
        availability = read_availability(data_root / sport) if sport == "alpine" else None
        kinds = artifact_types(data_root / sport) if sport == "alpine" else ARTIFACT_TYPES
        if availability and availability["logical_date"] != str(logical_date):
            raise WeeklyRecapError("standings coverage logical date differs")
        if availability and availability["mode"] == "elo-only":
            lines += ["Standings and standings-dependent projections are unavailable for this recap. "
                      "Accepted weekly Elo changes remain available; missing standings are not zero points.", ""]
            for sex, item in availability["genders"].items():
                state = "identity pending" if item["status"] == "identity_pending" else "source identity validated; projections withheld with incomplete standings inputs"
                lines += [f"- {sex.title()}: {state}. Source captured {item['captured_at']}; provider standings as-of unknown. "
                          f"[Official standings]({item['source_url']}).", ""]
        for gender in GENDERS:
            lines.extend([f"### {'Men' if gender == 'men' else 'Ladies'}", ""])
            for artifact_type in kinds:
                lines.extend(
                    [
                        f"#### {headings[artifact_type]}",
                        "",
                        f'{{{{< {sport}/datatable "{sport}/drafts/weekly-recap/{date_key}/{gender}_{artifact_type}" >}}}}',
                        "",
                    ]
                )
    from pipelines.weekly_market_recap import render_market_section
    lines.extend(render_market_section(logical_date, Path(__file__).resolve().parents[1]))
    return "\n".join(lines)


def write_post(output: Path, rendered: str) -> None:
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", dir=output.parent, delete=False
    ) as handle:
        handle.write(rendered)
        temporary = Path(handle.name)
    temporary.replace(output)


def _logical_date(value: str) -> date:
    try:
        return date.fromisoformat(value)
    except ValueError as exc:
        raise argparse.ArgumentTypeError("logical date must be YYYY-MM-DD") from exc


def _write_github_output(values: dict[str, str]) -> None:
    output = os.getenv("GITHUB_OUTPUT")
    if not output:
        return
    with Path(output).open("a", encoding="utf-8") as handle:
        handle.writelines(f"{key}={value}\n" for key, value in values.items())


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    subparsers = parser.add_subparsers(dest="command", required=True)
    detect = subparsers.add_parser("detect")
    detect.add_argument("--ski-root", required=True, type=Path)
    detect.add_argument("--logical-date", required=True, type=_logical_date)
    verify = subparsers.add_parser("verify-results")
    verify.add_argument("--repo", required=True)
    verify.add_argument("--logical-date", required=True, type=_logical_date)
    verify.add_argument("--sports", required=True)
    verify.add_argument("--report", required=True, type=Path)
    verify.add_argument("--ski-root", type=Path)
    verify.add_argument("--ski-revision")
    histories = subparsers.add_parser("prepare-histories")
    histories.add_argument("--ski-root", required=True, type=Path)
    histories.add_argument("--logical-date", required=True, type=_logical_date)
    histories.add_argument("--sports", required=True)
    histories.add_argument("--report", required=True, type=Path)
    histories.add_argument("--output-root", required=True, type=Path)
    histories.add_argument("--results-report", required=True, type=Path)
    prepare = subparsers.add_parser("prepare-elevation")
    prepare.add_argument("--data-root", required=True, type=Path)
    build = subparsers.add_parser("build")
    build.add_argument("--logical-date", required=True, type=_logical_date)
    build.add_argument("--sports", required=True)
    build.add_argument("--data-root", required=True, type=Path)
    build.add_argument("--output", required=True, type=Path)
    build.add_argument("--results-report", required=True, type=Path)
    build.add_argument("--input-report", required=True, type=Path)
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    if args.command == "detect":
        sports = detect_recap_sports(args.ski_root, args.logical_date)
        values = {
            "should_run": str(bool(sports)).lower(),
            "date_key": args.logical_date.strftime("%Y%m%d"),
            "sports": ",".join(sport.content_name for sport in sports),
        }
        _write_github_output(values)
        print(json.dumps(values, sort_keys=True))
        return 0
    if args.command == "verify-results":
        projector = None
        if args.ski_root is not None:
            from pipelines.weekly_recap_readiness import GitHub, normal_event_projector
            projector = normal_event_projector(GitHub(), args.ski_revision, args.logical_date, args.ski_root)
        verify_results_receipts(args.repo, args.logical_date, tuple(args.sports.split(",")), args.report, event_projector=projector)
        return 0
    if args.command == "prepare-histories":
        prepare_recap_histories(args.ski_root, args.logical_date, tuple(args.sports.split(",")), args.report, args.output_root, args.results_report)
        prepared = json.loads(args.report.read_text())
        _write_github_output({"sports": ",".join(prepared["model_sports"])})
        return 0
    if args.command == "prepare-elevation":
        prepare_elevation_history(args.data_root)
        return 0
    sports = tuple(sport for sport in args.sports.split(",") if sport)
    rendered = render_post(args.logical_date, sports, args.data_root, args.results_report, args.input_report)
    write_post(args.output, rendered)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
