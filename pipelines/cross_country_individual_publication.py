"""Prepare and publish validated cross-country individual predictions."""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import math
import html
import os
import shutil
import tempfile
from dataclasses import dataclass
from datetime import date, datetime
from pathlib import Path


TEAM_DISTANCES = {"Rel", "Ts"}
GENDERS = {"M": "men", "L": "ladies"}
PROBABILITY_COLUMNS = (
    "Win",
    "Podium",
    "Top-5",
    "Final",
    "Top-10",
    "Semifinal",
    "Top-30",
    "Quarterfinal",
)


class IndividualPublicationError(RuntimeError):
    """Raised when an individual prediction artifact is unsafe to publish."""


def _verify_field(*args, **kwargs):
    # detect runs as an early standalone stdlib-only script before checkout/pip.
    from pipelines.cross_country_daily_field import verify_field
    try:
        return verify_field(*args, **kwargs)
    except (OSError, ValueError, KeyError, TypeError) as error:
        raise IndividualPublicationError(f"daily field proof failed: {error}") from error


@dataclass(frozen=True, order=True)
class IndividualEvent:
    gender: str
    distance: str
    technique: str


def _parse_schedule_date(value: str) -> date:
    for format_string in ("%m/%d/%Y", "%Y-%m-%d"):
        try:
            return datetime.strptime(value.strip(), format_string).date()
        except ValueError:
            continue
    raise IndividualPublicationError(f"unsupported schedule date: {value!r}")


def _read_schedule(schedule: Path) -> tuple[list[str], list[dict[str, str]]]:
    try:
        with schedule.open(newline="", encoding="utf-8-sig") as handle:
            reader = csv.DictReader(handle)
            fieldnames = reader.fieldnames
            rows = list(reader)
    except OSError as exc:
        raise IndividualPublicationError(
            f"cannot read cross-country schedule: {exc}"
        ) from exc
    if not fieldnames:
        raise IndividualPublicationError("cross-country schedule has no header")
    return fieldnames, rows


def _event_rows(schedule: Path, logical_date: date) -> list[dict[str, str]]:
    _, rows = _read_schedule(schedule)
    return [
        row
        for row in rows
        if _parse_schedule_date(row.get("Date", "")) == logical_date
        and row.get("Sex", "").strip() in GENDERS
        and row.get("Distance", "").strip() not in TEAM_DISTANCES
    ]


def detect_individual_events(
    schedule: Path, logical_date: date
) -> tuple[IndividualEvent, ...]:
    events = {
        IndividualEvent(
            gender=GENDERS[row["Sex"].strip()],
            distance=row.get("Distance", "").strip(),
            technique=row.get("Technique", "").strip(),
        )
        for row in _event_rows(schedule, logical_date)
    }
    return tuple(sorted(events))


def _atomic_csv(path: Path, fieldnames: list[str], rows: list[dict[str, str]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w", newline="", encoding="utf-8", dir=path.parent, delete=False
    ) as handle:
        writer = csv.DictWriter(handle, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)
        temporary = Path(handle.name)
    temporary.replace(path)


def _materialize_elevation_history(
    history: Path, elevations_path: Path, output: Path, *, cutoff: date | None = None
) -> dict:
    retained = excluded = 0
    latest: date | None = None
    temporary: Path | None = None
    try:
        with elevations_path.open(newline="", encoding="utf-8-sig") as handle:
            elevations = {
                row["City"].strip().casefold(): row["Elevation"].strip()
                for row in csv.DictReader(handle)
                if row.get("City", "").strip()
            }
        with history.open(newline="", encoding="utf-8-sig") as source:
            reader = csv.DictReader(source)
            if not reader.fieldnames:
                raise IndividualPublicationError(f"history has no header: {history}")
            fieldnames = [*reader.fieldnames]
            if "Elevation" not in fieldnames:
                fieldnames.append("Elevation")
            output.parent.mkdir(parents=True, exist_ok=True)
            with tempfile.NamedTemporaryFile(
                mode="w",
                newline="",
                encoding="utf-8",
                dir=output.parent,
                delete=False,
            ) as handle:
                temporary = Path(handle.name)
                writer = csv.DictWriter(handle, fieldnames=fieldnames)
                writer.writeheader()
                for row in reader:
                    if cutoff is not None:
                        value = row.get("Date", "")
                        try:
                            row_date = date.fromisoformat(value[:10])
                            if len(value) > 10:
                                if value[10] not in {"T", " "}:
                                    raise ValueError("unsupported date separator")
                                datetime.fromisoformat(value)
                            if len(value) < 10:
                                raise ValueError("incomplete history date")
                        except (TypeError, ValueError) as exc:
                            raise IndividualPublicationError(
                                f"invalid history Date in {history.name}: {value!r}"
                            ) from exc
                        if row_date >= cutoff:
                            excluded += 1
                            continue
                        latest = max(latest, row_date) if latest else row_date
                    retained += 1
                    row["Elevation"] = elevations.get(
                        row.get("City", "").strip().casefold(), "0"
                    )
                    writer.writerow(row)
                temporary = Path(handle.name)
                if cutoff is not None and not retained:
                    raise IndividualPublicationError("no history rows before cutoff")
    except (OSError, IndividualPublicationError) as exc:
        if temporary is not None:
            temporary.unlink(missing_ok=True)
        raise IndividualPublicationError(
            f"cannot materialize elevation history: {exc}"
        ) from exc
    temporary.replace(output)
    return {"retained_rows": retained, "excluded_target_or_future_rows": excluded,
            "latest_date": latest.isoformat() if latest else None}


def _history_sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def prepare_elevation_histories(data_root: Path, cutoff: date, receipt_path: Path) -> dict:
    """Prepare a strict-prior runtime prefix; do not rewrite primary or schedule files."""
    from pipelines.cross_country_history import resolve_histories, write_manifest
    if type(cutoff) is not date:
        raise IndividualPublicationError("history cutoff must be a date")
    # The legacy helper can be loaded by file under a runtime-specific module
    # name. Preserve its public exception class across the shared-module call.
    from pipelines.cross_country_individual_publication import IndividualPublicationError as SharedPublicationError
    try:
        resolved = resolve_histories(data_root, data_root, receipt_path, cutoff=cutoff)
    except SharedPublicationError as error:
        raise IndividualPublicationError(str(error)) from error
    document = {**resolved, "schema_id": "nordicnumbers.xc-runtime-history-prefix/v1",
                "source_resolution": resolved}
    write_manifest(receipt_path, document)
    return document


def verify_elevation_histories(data_root: Path, receipt_path: Path, cutoff: date) -> None:
    """Bind each downstream consumer to the prepared files and explicit cutoff."""
    receipt = json.loads(receipt_path.read_text())
    if receipt.get("schema_id") != "nordicnumbers.xc-runtime-history-prefix/v1" or \
            receipt.get("cutoff_exclusive") != cutoff.isoformat():
        raise IndividualPublicationError("history preparation cutoff mismatch")
    for gender in ("men", "ladies"):
        actual = _history_sha256(data_root / f"{gender}_chrono_elevation.csv")
        if actual != receipt["histories"][gender]["runtime_sha256"]:
            raise IndividualPublicationError("prepared runtime history changed")
        if _history_sha256(data_root / f"{gender}_chrono.csv") != receipt["histories"][gender]["primary_sha256"]:
            raise IndividualPublicationError("prepared base history changed")
    if _history_sha256(data_root / "elevation.csv") != receipt["elevation_sha256"]:
        raise IndividualPublicationError("prepared elevation lookup changed")


def prepare_runtime(schedule: Path, logical_date: date, data_root: Path, *,
                    source_root: Path | None = None, source_ref: str | None = None) -> None:
    fieldnames, _ = _read_schedule(schedule)
    rows = _event_rows(schedule, logical_date)
    if not rows:
        raise IndividualPublicationError("no individual events to prepare")
    _atomic_csv(data_root / "races.csv", fieldnames, rows)
    from pipelines.cross_country_history import resolve_histories
    resolve_histories(data_root, data_root, data_root / "history-source.json",
                      cutoff=logical_date, source_root=source_root, source_ref=source_ref)
    for gender in ("men", "ladies"):
        history = data_root / f"{gender}_chrono.csv"
        if not history.is_file():
            raise IndividualPublicationError(f"missing accepted history: {history}")
        shutil.copyfile(history, data_root / f"{gender}_chrono_pred.csv")


def _load_prediction(path: Path, consumed: bytes | None = None) -> dict:
    try:
        document = json.loads(path.read_bytes() if consumed is None else consumed)
    except (OSError, json.JSONDecodeError) as exc:
        raise IndividualPublicationError(
            f"cannot read prediction artifact {path}: {exc}"
        ) from exc
    headers = document.get("headers")
    rows = document.get("rows")
    if not isinstance(headers, list) or any(not isinstance(name, str) for name in headers) or len(set(headers)) != len(headers) or not isinstance(rows, list) or not rows:
        raise IndividualPublicationError(f"prediction artifact has no rows: {path}")
    if any(not isinstance(row, list) or len(row) != len(headers) for row in rows):
        raise IndividualPublicationError(
            f"prediction rows do not match headers: {path}"
        )
    required = {"Skier", "ID", "Nation", "Win", "Podium"}
    missing = required - set(headers)
    if missing:
        raise IndividualPublicationError(
            f"prediction artifact is missing headers {sorted(missing)}: {path}"
        )
    indexes = [headers.index(name) for name in PROBABILITY_COLUMNS if name in headers]
    athlete_ids: set[str] = set()
    for row in rows:
        athlete_id = str(row[headers.index("ID")]).strip()
        if not athlete_id or athlete_id in athlete_ids:
            raise IndividualPublicationError(
                f"prediction artifact has blank or duplicate athlete ID: {athlete_id!r}"
            )
        athlete_ids.add(athlete_id)
        try:
            values = [float(row[index]) for index in indexes]
        except (TypeError, ValueError) as exc:
            raise IndividualPublicationError(
                f"prediction artifact has non-numeric probabilities for {athlete_id}"
            ) from exc
        if any(not math.isfinite(value) or value < 0 or value > 100 for value in values):
            raise IndividualPublicationError(
                f"prediction artifact has out-of-range probabilities for {athlete_id}"
            )
        if values != sorted(values):
            raise IndividualPublicationError(
                f"prediction artifact has non-monotonic probabilities for {athlete_id}"
            )
    return document


def _gender_artifacts(data_root: Path, gender: str, snapshots=None) -> tuple[Path, ...]:
    paths = tuple(sorted(data_root.glob(f"{gender}_position_probabilities*.json")))
    if not paths:
        raise IndividualPublicationError(
            f"no {gender} individual prediction artifacts were generated"
        )
    for path in paths:
        if path.is_symlink() or not path.is_file():
            raise IndividualPublicationError("prediction output must be a regular file")
        data = path.read_bytes()
        document = _load_prediction(path, data)
        if snapshots is not None: snapshots[path] = (data, document)
    return paths


def render_post(logical_date: date, events: tuple[IndividualEvent, ...], data_root: Path, *, field_report: Path) -> str:
    proof = _verify_field(field_report, logical_date)
    return _render_verified(logical_date, events, data_root, proof)[0]


def _render_verified(logical_date, events, data_root, proof):
    if not events:
        raise IndividualPublicationError("cannot render a post without usable events")
    declared_types = tuple(sorted({IndividualEvent("men" if e["sex"]=="M" else "ladies",
                            e["schedule"]["Distance"],e["schedule"]["Technique"]) for e in proof["active_events"]}))
    if events != declared_types:
        raise IndividualPublicationError("publication event types differ from the usable official field")
    date_key = logical_date.strftime("%Y%m%d")
    expected_genders = sorted(proof["candidate_ids"])
    snapshots = {}
    artifacts = {gender: _gender_artifacts(data_root, gender, snapshots) for gender in expected_genders}
    if set(data_root.glob("*_position_probabilities*.json")) != set(snapshots):
        raise IndividualPublicationError("unexpected or stale prediction output outside the usable field")
    for gender, paths in artifacts.items():
        selected = [e for e in proof["active_events"] if ("men" if e["sex"]=="M" else "ladies")==gender]
        expected_sheets = {e["model_sheet"] for e in selected}
        if len(paths) != len(selected):
            raise IndividualPublicationError("prediction event output count differs from usable source")
        observed_sheets = set()
        for path in paths:
            document = snapshots[path][1]
            sheet = document.get("sheet_name")
            if sheet in observed_sheets: raise IndividualPublicationError("duplicate prediction event sheet")
            observed_sheets.add(sheet)
            index = document["headers"].index("ID")
            ids = {str(row[index]).removesuffix(".0") for row in document["rows"]}
            if ids != proof["event_candidate_ids"].get(sheet):
                raise IndividualPublicationError("prediction IDs differ from the exact event candidate pool")
            for row in document["rows"]:
                aid = str(row[index]).removesuffix(".0")
                for label in ("Skier", "Nation"):
                    if str(row[document["headers"].index(label)] or "") != proof["candidate_identities"][gender][aid][label]:
                        raise IndividualPublicationError("prediction identity labels differ from the accepted candidate")
        if observed_sheets != expected_sheets:
            raise IndividualPublicationError("prediction sheets differ from exact source event order")
    lines = [
        "---",
        f'title: "Cross-Country Race Picks for {logical_date.strftime("%m/%d/%Y")}"',
        f"date: {logical_date.isoformat()}T06:00:00+00:00",
        "draft: false",
        'tags: ["predictions", "skiing", "race-picks", "cross-country"]',
        "---",
        "",
        "*See [Race Picks Methodology](/post/methods/race-picks/) for details on how these predictions are generated.*",
        "",
        "## Cross-Country",
        "",
    ]
    omitted = [row for event in proof["report"]["events"] for row in event["omitted_identities"]]
    if omitted:
        official = sum(e["official_rows"] for e in proof["report"]["events"])
        modeled = sum(e["modeled_rows"] for e in proof["report"]["events"])
        names = "; ".join(html.escape(row["fis_name"]) for row in omitted)
        lines += [f"**Incomplete official field: {modeled} of {official} entrant rows modeled.** "
                  "Probabilities are conditional on the usable accepted pool. Omitted athletes have unknown predictions; "
                  "omission does not mean OUT or zero probability.", "", f"Identity omissions: {names}.", ""]
    for gender in expected_genders:
        lines.extend([f"### {'Men' if gender == 'men' else 'Ladies'}", ""])
        for index, path in enumerate(artifacts[gender], start=1):
            document = snapshots[path][1]
            label = str(document.get("sheet_name") or f"Race {index}")
            if len(artifacts[gender]) > 1:
                lines.extend([f"#### {label}", ""])
            lines.extend(
                [
                    "#### Position Probabilities"
                    if len(artifacts[gender]) == 1
                    else "##### Position Probabilities",
                    "",
                    f'{{{{< cross-country/datatable "cross-country/drafts/race-picks/{date_key}/{path.stem}" >}}}}',
                    "",
                ]
            )
    return "\n".join(lines), snapshots


def write_post(output: Path, rendered: str) -> None:
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", dir=output.parent, delete=False
    ) as handle:
        handle.write(rendered)
        temporary = Path(handle.name)
    temporary.replace(output)


def prepare_field_scope(*, field_report: Path, schedule: Path, data_root: Path,
                        logical_date: date, evidence_root: Path, run_id: str) -> Path:
    proof = _verify_field(field_report, logical_date, model_data_root=data_root, model_schedule=schedule)
    from pipelines.model_run_evidence import begin, read_plan
    original = read_plan(evidence_root, run_id)
    all_events = [{"event_id": "fis:CC:"+e["race_id"]+":final", "source_event_id": e["race_id"]}
                  for e in proof["report"]["events"]]
    # The original intent can also contain other dates/team rows. Bind the full
    # consumed snapshot, then compare every selected event field, not IDs alone.
    initial = (evidence_root / "initial-schedule.csv").read_bytes()
    if hashlib.sha256(initial).hexdigest() != original["schedule_sha256"]:
        raise IndividualPublicationError("original intent schedule snapshot changed")
    initial_rows = list(csv.DictReader(io.StringIO(initial.decode("utf-8-sig"), newline="")))
    selected_rows = [row for row in initial_rows
                     if _parse_schedule_date(row.get("Date", "")) == logical_date
                     and row.get("Sex", "").strip() in GENDERS
                     and row.get("Distance", "").strip() not in TEAM_DISTANCES]
    if (original["planned_events"] != all_events
            or original["logical_date"] != logical_date.isoformat()
            or selected_rows != [event["schedule"] for event in proof["report"]["events"]]):
        raise IndividualPublicationError("original intent plan differs from official field events")
    active = {e["race_id"] for e in proof["active_events"]}
    omitted = [e["race_id"] for e in proof["report"]["events"] if e["race_id"] not in active]
    selected = evidence_root
    if omitted:
        selected = evidence_root / "usable-pool"
        if selected.exists(): raise IndividualPublicationError("usable model plan already exists")
        begin(selected, schedule, logical_date.isoformat(), run_id)
    receipt = {"schema_version": "nordicnumbers.xc-daily-model-field-scope/v1", "run_id": run_id,
               "field_report_sha256": proof["report_sha256"], "official_event_ids": [e["source_event_id"] for e in all_events],
               "usable_event_ids": [e["race_id"] for e in proof["active_events"]], "omitted_event_ids": omitted,
               "original_plan_sha256": _history_sha256(evidence_root / "plan-receipt.json"),
               "model_plan_sha256": _history_sha256(selected / "plan-receipt.json"),
               "model_evidence_root": str(selected.resolve()), "original_intent_plan_preserved": True,
               "phase": "pre_model_scope", "model_execution_performed_by_scope_step": False}
    target = evidence_root / "field-scope.json"
    if target.exists(): raise IndividualPublicationError("field scope already sealed")
    write_post(target, json.dumps(receipt, indent=2, sort_keys=True)+"\n")
    return selected


def _logical_date(value: str) -> date:
    try:
        return date.fromisoformat(value)
    except ValueError as exc:
        raise argparse.ArgumentTypeError("logical date must be YYYY-MM-DD") from exc


def _write_github_output(values: dict[str, str]) -> None:
    path = os.getenv("GITHUB_OUTPUT")
    if not path:
        return
    with Path(path).open("a", encoding="utf-8") as handle:
        handle.writelines(f"{key}={value}\n" for key, value in values.items())


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    subparsers = parser.add_subparsers(dest="command", required=True)
    for name in ("detect", "prepare", "build", "field-scope"):
        command = subparsers.add_parser(name)
        command.add_argument("--schedule", required=True, type=Path)
        command.add_argument("--logical-date", required=True, type=_logical_date)
        if name in {"prepare", "field-scope"}:
            command.add_argument("--data-root", required=True, type=Path)
        if name == "prepare":
            command.add_argument("--source-root", type=Path)
            command.add_argument("--source-ref")
        if name in {"build", "field-scope"}:
            command.add_argument("--field-report", required=True, type=Path)
        if name == "field-scope":
            command.add_argument("--evidence-root", required=True, type=Path)
            command.add_argument("--run-id", required=True)
            command.add_argument("--github-env", type=Path)
        if name == "build":
            command.add_argument("--data-root", required=True, type=Path)
            command.add_argument("--public-data-root", required=True, type=Path)
            command.add_argument("--model-data-root", required=True, type=Path)
            command.add_argument("--output", required=True, type=Path)
    return parser.parse_args()


def main() -> int:
    args = parse_args()
    events = detect_individual_events(args.schedule, args.logical_date)
    if args.command == "detect":
        values = {
            "has_individual_event": str(bool(events)).lower(),
            "date_key": args.logical_date.strftime("%Y%m%d"),
            "events": ",".join(
                f"{event.gender}:{event.distance}:{event.technique}" for event in events
            ),
        }
        _write_github_output(values)
        print(json.dumps(values, sort_keys=True))
        return 0
    if args.command == "prepare":
        prepare_runtime(args.schedule, args.logical_date, args.data_root,
                        source_root=args.source_root, source_ref=args.source_ref)
        return 0
    if args.command == "field-scope":
        selected = prepare_field_scope(field_report=args.field_report, schedule=args.schedule, data_root=args.data_root,
                                       logical_date=args.logical_date, evidence_root=args.evidence_root, run_id=args.run_id)
        if args.github_env:
            with args.github_env.open("a") as handle: handle.write("NORDIC_MODEL_EVIDENCE_ROOT="+str(selected.resolve())+"\n")
        return 0
    proof = _verify_field(args.field_report, args.logical_date, model_data_root=args.model_data_root, model_schedule=args.schedule)
    rendered, snapshots = _render_verified(args.logical_date, events, args.data_root, proof)
    # Copy exactly the consumed and validated JSON snapshots, never a second open.
    candidates = {path.name: value[0] for path, value in snapshots.items()}
    if not candidates: raise IndividualPublicationError("no usable individual prediction output")
    args.public_data_root.mkdir(parents=True, exist_ok=True)
    for name, data in candidates.items(): write_post(args.public_data_root / name, data.decode("utf-8"))
    for gender in ("men", "ladies"):
        for stale in args.public_data_root.glob(f"{gender}_position_probabilities*.json"):
            if stale.name not in candidates: stale.unlink()
    write_post(args.output, rendered)
    receipt = {"schema_version": "nordicnumbers.xc-daily-field-publication/v1", "field_report_sha256": proof["report_sha256"],
               "source_bindings": proof["source_bindings"], "events": proof["report"]["events"],
               "outputs": [{"file": name, "sha256": hashlib.sha256(data).hexdigest()} for name,data in sorted(candidates.items())]}
    write_post(args.field_report.parent / "publication-report.json", json.dumps(receipt, indent=2, sort_keys=True)+"\n")
    if os.environ.get('NORDIC_PUBLICATION_RECEIPT'):
        from pipelines.artifact_publication_retry import seal
        target = Path(os.environ['NORDIC_PUBLICATION_RECEIPT'])
        sha = seal(Path.cwd(), args.logical_date.strftime('%Y%m%d'), os.environ['MODEL_EVIDENCE_RUN_ID'], os.environ['SKI_SHA'], target, os.environ['BLOG_SHA'], receipt, rendered)
        with Path(os.environ['GITHUB_ENV']).open('a') as handle:
            handle.write('NORDIC_PUBLICATION_RECEIPT_SHA256='+sha+'\n')
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
