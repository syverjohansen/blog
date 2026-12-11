"""Isolate official ski-jumping events and retain their first accepted forecasts."""

from __future__ import annotations

import argparse
import csv
from dataclasses import asdict
from datetime import UTC, date, datetime
import hashlib
import importlib
import json
from pathlib import Path
import re
import shutil
import sys
import tempfile
from urllib.parse import parse_qs, urlparse

from pipelines.skijump_prediction_contract import CATEGORY_CONTRACTS, read_events
from pipelines.skijump_prediction_history import prepare_histories
from pipelines.skijump_prediction_publication import prepare_publication, _write_atomic
from pipelines.skijump_prediction_shadow import run_shadow

SCHEDULE = "elo/python/skijump/polars/excel365/races.csv"
MODEL = "content/post/skijump/drafts/race-picks-simulation.R"
SCHEMA = "nordicnumbers.skijump-events/v1"


def dump(path, value):
    _write_atomic(
        path, (json.dumps(value, indent=2, ensure_ascii=False) + "\n").encode()
    )


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def csv_write(path, fields, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fields)
        writer.writeheader()
        writer.writerows(rows)


def csv_read(path):
    with path.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        return list(reader.fieldnames or []), list(reader)


def parse_date(value):
    for pattern in ("%m/%d/%Y", "%m/%d/%y", "%Y-%m-%d"):
        try:
            return datetime.strptime(value.strip(), pattern).date()
        except ValueError:
            pass
    raise ValueError("unsupported event date")


def race_id(url):
    parsed = urlparse(url)
    query = parse_qs(parsed.query)
    if (
        parsed.scheme != "https"
        or parsed.netloc != "www.fis-ski.com"
        or parsed.path != "/DB/general/results.html"
        or parsed.fragment
        or query.get("sectorcode") != ["JP"]
        or len(query.get("raceid", [])) != 1
        or not re.fullmatch(r"[0-9]+", query["raceid"][0])
    ):
        raise ValueError("expected an unambiguous official FIS JP event URL")
    return query["raceid"][0]


def bound(root, relative):
    if not isinstance(relative, str) or Path(relative).is_absolute():
        raise ValueError("evidence path must be artifact-relative")
    path = (root / relative).resolve()
    if not path.is_relative_to(root.resolve()):
        raise ValueError("evidence path escapes root")
    return path


def event_root(repository, day):
    return (
        repository
        / "race-picks/fragments"
        / day.strftime("%Y%m%d")
        / "ski-jumping-events"
    )


def retained_event(repository, day, identity):
    """Retention relies on explicit hash-bound metadata, never rendered wording."""
    root = event_root(repository, day)
    metadata_path = root / (identity["race_id"] + ".json")
    fragment = root / (identity["race_id"] + ".md")
    if not metadata_path.exists():
        if fragment.exists():
            raise ValueError("event fragment has no accepted metadata")
        return None
    metadata = json.loads(metadata_path.read_text())
    if metadata.get("identity") != identity or metadata.get("entry_basis") not in (
        "official",
        "projected_lineup",
    ):
        raise ValueError("existing event identity or entry basis differs")
    files = metadata.get("files", {})
    data_prefix = f"data/skijump/drafts/race-picks/{day.strftime('%Y%m%d')}/fis-{identity['race_id']}-"
    if (
        not files
        or str(fragment.relative_to(repository)) not in files
        or not any(
            name.startswith(data_prefix) and name.endswith(".json") for name in files
        )
        or not re.fullmatch(r"[0-9a-f]{64}", metadata.get("model_sha256", ""))
        or any(
            not re.fullmatch(
                r"[0-9a-f]{40}", metadata.get("source_commits", {}).get(k, "")
            )
            for k in ("blog_commit", "ski_commit")
        )
    ):
        raise ValueError("existing event proof is incomplete")
    for relative, digest in files.items():
        path = bound(repository, relative)
        if not path.is_file() or sha(path) != digest:
            raise ValueError("existing event forecast failed retention proof")
    return metadata


def scoped_ski(source, target, fields, row, category):
    # Only the selected category's declared inputs are visible to the model.
    for relative in CATEGORY_CONTRACTS[category]["inputs"]:
        path = source / relative
        if path.is_file():
            destination = target / relative
            destination.parent.mkdir(parents=True, exist_ok=True)
            destination.symlink_to(path.resolve())
    csv_write(target / SCHEDULE, fields, [row])


def run_events(
    *,
    blog_root,
    ski_root,
    output_root,
    logical_date,
    run_id,
    n_simulations,
    random_seed,
    blog_commit,
    ski_commit,
    projection=None,
):
    blog_root, ski_root, output_root = (
        p.resolve() for p in (blog_root, ski_root, output_root)
    )
    if any(output_root == p or p in output_root.parents for p in (blog_root, ski_root)):
        raise ValueError("event output must be outside source repositories")
    if output_root.exists():
        raise ValueError("event output root already exists")
    if not re.fullmatch(r"[A-Za-z0-9_-]+", run_id) or n_simulations < 1:
        raise ValueError("invalid run parameters")
    code = {"blog_commit": blog_commit, "ski_commit": ski_commit}
    if any(not re.fullmatch(r"[0-9a-f]{40}", value) for value in code.values()):
        raise ValueError("source commits must be full SHAs")
    fields, all_rows = csv_read(ski_root / SCHEDULE)
    events = read_events(ski_root / SCHEDULE, logical_date)
    native_ids = [race_id(e.startlist) for e in events]
    if len(native_ids) != len(set(native_ids)):
        raise ValueError("duplicate FIS event identity")
    output_root.mkdir(parents=True)
    records = []
    summary = {
        "schema_version": SCHEMA,
        "logical_date": logical_date.isoformat(),
        "run_id": run_id,
        "code": code,
        "schedule_sha256": sha(ski_root / SCHEDULE),
        "events": records,
        "publication": {"status": "disabled"},
    }
    if events:
        summary["model_sha256"] = sha(blog_root / MODEL)
        shutil.copy2(blog_root / MODEL, output_root / "model.R")
    history = output_root / "accepted-history"
    acquire = normalizer = None
    for event, native in zip(events, native_ids):
        matching = [
            r
            for r in all_rows
            if r["Startlist"].strip() == event.startlist
            and r["Sex"].strip() == event.sex
            and int(r["Race"]) == event.race
            and parse_date(r["Date"]) == logical_date
        ]
        if len(matching) != 1:
            raise ValueError("event schedule row is ambiguous")
        row = matching[0]
        final_date = parse_date(row.get("Final_Date") or row["Date"]).isoformat()
        identity = {
            **asdict(event),
            "race_id": native,
            "logical_date": logical_date.isoformat(),
            "final_date": final_date,
        }
        work = output_root / "events" / native
        record = {"identity": identity, "race_id": native, "status": "pending"}
        records.append(record)
        scope = work / "ski"
        try:
            previous = retained_event(blog_root, logical_date, identity)
            if previous:
                record.update(status="retained", entry_basis=previous["entry_basis"])
                continue
            # A legacy aggregate cannot be safely assigned to native FIS IDs automatically.
            aggregate = event_root(blog_root, logical_date).parent / "ski-jumping.md"
            if aggregate.exists() and not event_root(blog_root, logical_date).exists():
                raise ValueError("legacy forecast requires reviewed event migration")
            if logical_date < datetime.now(UTC).date():
                raise ValueError("past events cannot acquire new forecasts")
            if acquire is None:
                sys.path.insert(0, str(ski_root / "elo/python/skijump/polars"))
                acquire = importlib.import_module("skijump_startlist_acquire")
                normalizer = importlib.import_module("skijump_startlist_normalize")
            scoped_ski(ski_root, scope, fields, row, event.category)
            acquisition = acquire.acquire_startlists(
                schedule=scope / SCHEDULE,
                logical_date=logical_date,
                output_dir=work / "acquired",
            )
            if not acquisition["prediction_eligible"] and not (
                projection and event.category.endswith("_team")
            ):
                record["reason"] = "official startlist unavailable"
                continue
            if not history.exists():
                # Prepare once, only when at least one event has an entry source.
                try:
                    prepare_histories(ski_root, history, logical_date)
                except Exception:
                    shutil.rmtree(history, ignore_errors=True)
                    raise
            if acquisition["prediction_eligible"]:
                normalization = normalizer.normalize_startlists(
                    acquired_startlists=work / "acquired/startlists.csv",
                    acquisition_report=work / "acquired/report.json",
                    men_history=history / "men_chrono_elevation.csv",
                    ladies_history=history / "ladies_chrono_elevation.csv",
                    aliases_path=ski_root
                    / "elo/python/skijump/polars/excel365/fis_identity_aliases.csv",
                    logical_date=logical_date,
                    output_dir=work / "normalized",
                )
                if not normalization["prediction_eligible"]:
                    raise ValueError("event has unresolved identities")
                record["entry_basis"] = "official"
            else:
                projected = importlib.import_module("pipelines.skijump_projected_teams")
                config = (
                    projected.projection_for(row, all_rows)
                    if projection is True
                    else projection
                )
                if config["target_race_id"] != native:
                    raise ValueError("projection target race mismatch")
                projected.projected_normalization(
                    acquire,
                    normalizer,
                    row,
                    work / "projected-source",
                    history,
                    ski_root
                    / "elo/python/skijump/polars/excel365/fis_identity_aliases.csv",
                    config,
                    work / "normalized",
                )
                record["entry_basis"] = "projected_lineup"
            shadow = run_shadow(
                blog_root=blog_root,
                ski_root=scope,
                output_root=work / "shadow",
                logical_date=logical_date.isoformat(),
                run_id=run_id + "-" + native,
                n_simulations=n_simulations,
                random_seed=random_seed,
                blog_commit=blog_commit,
                ski_commit=ski_commit,
                startlist_root=work / "normalized/candidates",
                startlist_report=work / "normalized/report.json",
                history_root=history,
            )
            record.update(
                status="passed",
                shadow_report=str(shadow.relative_to(output_root)),
                normalization_report=str(
                    (work / "normalized/report.json").relative_to(output_root)
                ),
            )
            csv_write(work / "schedule.csv", fields, [row])
            record["schedule"] = str((work / "schedule.csv").relative_to(output_root))
            record["schedule_sha256"] = sha(work / "schedule.csv")
        except Exception as error:
            work.mkdir(parents=True, exist_ok=True)
            dump(
                work / "failure.json",
                {"error": str(error), "type": type(error).__name__},
            )
            record.update(
                status="blocked",
                reason="event inputs or model validation failed",
                failure_report=str((work / "failure.json").relative_to(output_root)),
            )
        finally:
            # upload-artifact follows symlinks: remove only the disposable source view.
            shutil.rmtree(scope, ignore_errors=True)
            dump(output_root / "events.json", summary)
    summary.update(
        passed=sum(e["status"] == "passed" for e in records),
        retained=sum(e["status"] == "retained" for e in records),
        pending=sum(e["status"] not in ("passed", "retained") for e in records),
    )
    dump(output_root / "events.json", summary)
    return summary


def validate_event(artifact, summary, event):
    identity = event["identity"]
    native = race_id(identity["startlist"])
    if (
        native != event["race_id"]
        or identity["race_id"] != native
        or identity["logical_date"] != summary["logical_date"]
    ):
        raise ValueError("event source/date identity mismatch")
    shadow_path = bound(artifact, event["shadow_report"])
    norm_path = bound(artifact, event["normalization_report"])
    schedule = bound(artifact, event["schedule"])
    if sha(schedule) != event["schedule_sha256"]:
        raise ValueError("event schedule hash mismatch")
    parsed = read_events(schedule, date.fromisoformat(summary["logical_date"]))
    if len(parsed) != 1 or asdict(parsed[0]) != {
        k: identity[k] for k in asdict(parsed[0])
    }:
        raise ValueError("event schedule identity mismatch")
    shadow = json.loads(shadow_path.read_text())
    run_root = shadow_path.parents[1]
    plan = json.loads(bound(run_root, shadow["plan"]).read_text())
    if (
        shadow.get("code") != summary["code"]
        or shadow.get("logical_date") != summary["logical_date"]
        or shadow.get("run_id") != summary["run_id"] + "-" + native
        or plan.get("events") != [asdict(parsed[0])]
        or {k: v for k, v in plan.get("categories", {}).items() if v}
        != {identity["category"]: 1}
    ):
        raise ValueError("event code/date/category/model plan mismatch")
    inputs = shadow.get("inputs", [])
    if not any(
        i.get("role") == SCHEDULE and i.get("sha256") == sha(schedule) for i in inputs
    ):
        raise ValueError("shadow is not bound to isolated schedule")
    if sha(artifact / "model.R") != summary["model_sha256"]:
        raise ValueError("event model hash mismatch")
    _, schedule_rows = csv_read(schedule)
    raw_final = schedule_rows[0].get("Final_Date") or schedule_rows[0]["Date"]
    if parse_date(raw_final).isoformat() != identity["final_date"]:
        raise ValueError("event final date mismatch")
    normalization = json.loads(norm_path.read_text())
    if set(normalization.get("outputs", {})) != {identity["category"]}:
        raise ValueError("normalization category mismatch")
    basis = event.get("entry_basis")
    if (
        basis not in ("official", "projected_lineup")
        or normalization.get("entry_basis", "official") != basis
    ):
        raise ValueError("event entry basis mismatch")
    if basis == "official":
        acquired = norm_path.parent.parent / "acquired"
        acquisition = json.loads((acquired / "report.json").read_text())
        _, entrants = csv_read(acquired / "startlists.csv")
        digest = sha(acquired / "startlists.csv")
        if (
            acquisition.get("startlists_sha256") != digest
            or normalization.get("input_sha256") != digest
            or len(acquisition.get("events", [])) != 1
            or normalization.get("entrant_rows") != len(entrants)
            or normalization.get("mapped_rows") != len(entrants)
            or normalization.get("unresolved_identities") != 0
            or not entrants
        ):
            raise ValueError("official entrant evidence is incomplete")
        source = acquisition["events"][0]
        if (
            source.get("source_url") != identity["startlist"]
            or str(source.get("fis_race_id")) != native
            or source.get("status") != "official"
            or source.get("entrant_rows") != len(entrants)
            or sha(bound(acquired, source["source_file"]))
            != source.get("source_sha256")
        ):
            raise ValueError("official event source evidence mismatch")
        expected = {
            "source_url": identity["startlist"],
            "source_sha256": source["source_sha256"],
            "logical_date": summary["logical_date"],
            "sex": identity["sex"],
            "race": str(identity["race"]),
            "city": identity["city"],
            "country": identity["country"],
            "hill_size": identity["hill_size"],
            "race_type": identity["race_type"],
        }
        if any(any(row.get(k) != v for k, v in expected.items()) for row in entrants):
            raise ValueError("official entrants do not belong to the event")
        category = identity["category"]
        expected_rows = (
            len({(row.get("team_nation"), row.get("team_name")) for row in entrants})
            if category.endswith("_team")
            else len(entrants)
        )
        workbook = str(CATEGORY_CONTRACTS[category]["workbook"])
        declared = next(
            (
                item
                for item in shadow.get("outputs", [])
                if item.get("file") == workbook
            ),
            {},
        )
        if (
            normalization["outputs"][category].get("rows") != expected_rows
            or sum(declared.get("sheets", {}).values()) != expected_rows
        ):
            raise ValueError("official event entrant rows were dropped")
    return shadow_path, norm_path


def stage_events(artifact, repository, report_path, *, evaluation_date=None):
    """Validate in scratch space; preserve accepted events and isolate bad candidates."""
    artifact, repository = artifact.resolve(), repository.resolve()
    summary = json.loads((artifact / "events.json").read_text())
    if summary.get("schema_version") != SCHEMA or summary.get("publication") != {
        "status": "disabled"
    }:
        raise ValueError("invalid event completion proof")
    day = date.fromisoformat(summary["logical_date"])
    root = event_root(repository, day)
    aggregate = root.parent / "ski-jumping.md"
    if aggregate.exists() and not root.exists():
        raise ValueError("legacy forecast requires reviewed event migration")
    staged, retained, failures = [], [], []
    writes = {}
    seen = set()
    with tempfile.TemporaryDirectory(prefix="sj-publication-") as temporary:
        for event in summary["events"]:
            native = event["race_id"]
            if not re.fullmatch(r"[0-9]+", native) or native in seen:
                raise ValueError("invalid or duplicate event ID")
            seen.add(native)
            try:
                previous = retained_event(repository, day, event["identity"])
                if previous:
                    retained.append(native)
                    continue
                if event["status"] == "retained":
                    raise ValueError("retained forecast missing at publication base")
                if event["status"] != "passed":
                    continue
                shadow, norm = validate_event(artifact, summary, event)
                work = Path(temporary) / native
                proof = prepare_publication(
                    shadow_report_path=shadow,
                    normalization_report_path=norm,
                    workbook_root=shadow.parents[1]
                    / "workbooks"
                    / day.strftime("%Y%m%d"),
                    repository_root=work,
                    report_path=work / "parity.json",
                    evaluation_date=evaluation_date or datetime.now(UTC).date(),
                )
                body = (
                    (
                        work
                        / "race-picks/fragments"
                        / day.strftime("%Y%m%d")
                        / "ski-jumping.md"
                    )
                    .read_text()
                    .split("## Ski Jumping\n", 1)[1]
                    .strip()
                )
                planned = {}
                for item in proof["artifacts"]:
                    source = work / item["file"]
                    name = "fis-" + native + "-" + source.name
                    target = repository / Path(item["file"]).with_name(name)
                    planned[target] = source.read_bytes()
                    body = body.replace(
                        "/" + source.stem + '"', "/" + Path(name).stem + '"'
                    )
                identity = event["identity"]
                body = (
                    f"### {identity['city']} — FIS {native}\n\n"
                    f"Final scheduled: {identity['final_date']}. "
                    f"[Official event]({identity['startlist']}).\n\n" + body + "\n"
                )
                fragment = root / (native + ".md")
                planned[fragment] = body.encode()
                metadata = {
                    "schema_version": SCHEMA,
                    "identity": identity,
                    "entry_basis": event["entry_basis"],
                    "source_run_id": summary["run_id"],
                    "source_commits": summary["code"],
                    "model_sha256": summary["model_sha256"],
                    "files": {
                        str(p.relative_to(repository)): hashlib.sha256(b).hexdigest()
                        for p, b in planned.items()
                    },
                }
                planned[root / (native + ".json")] = (
                    json.dumps(metadata, indent=2) + "\n"
                ).encode()
                if any(
                    p.exists() and p.read_bytes() != payload
                    for p, payload in planned.items()
                ):
                    raise ValueError("existing event files differ; retain original")
                writes.update(planned)
                staged.append(native)
            except Exception as error:
                failures.append({"race_id": native, "reason": str(error)})
    if staged or retained:
        sections = {p.name: p.read_bytes() for p in root.glob("*.md")}
        sections.update(
            {
                p.name: payload
                for p, payload in writes.items()
                if p.parent == root and p.suffix == ".md"
            }
        )
        ready = set(staged + retained)
        pending = [e["race_id"] for e in summary["events"] if e["race_id"] not in ready]
        text = "---\ntitle: Ski Jumping Race Picks\ndraft: false\n---\n\n## Ski Jumping\n\n"
        if pending:
            text += (
                "Pending events: "
                + "; ".join(
                    "FIS " + n + ": awaiting an entry list or usable forecast inputs"
                    for n in pending
                )
                + ".\n\n"
            )
        text += (
            "\n\n".join(sections[n].decode().strip() for n in sorted(sections)) + "\n"
        )
        writes[aggregate] = text.encode()
    # All conflicts and parity checks finish before the first repository write.
    for path, payload in writes.items():
        _write_atomic(path, payload)
    result = {
        "status": "prepared" if staged else "retained" if retained else "waiting",
        "events": staged,
        "retained": retained,
        "failures": failures,
        "pending": len(summary["events"]) - len(staged) - len(retained),
    }
    dump(report_path, result)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="command", required=True)
    run = sub.add_parser("run")
    for name in ("blog-root", "ski-root", "output-root"):
        run.add_argument("--" + name, type=Path, required=True)
    for name in ("logical-date", "run-id", "blog-commit", "ski-commit"):
        run.add_argument("--" + name, required=True)
    run.add_argument("--n-simulations", type=int, default=10000)
    run.add_argument("--random-seed", type=int, default=20260210)
    run.add_argument("--project-teams", action="store_true")
    stage = sub.add_parser("stage")
    for name in ("artifact", "repository", "report"):
        stage.add_argument("--" + name, type=Path, required=True)
    args = vars(parser.parse_args())
    command = args.pop("command")
    if command == "run":
        args["logical_date"] = date.fromisoformat(args["logical_date"])
        args["projection"] = args.pop("project_teams")
        result = run_events(**args)
    else:
        result = stage_events(args["artifact"], args["repository"], args["report"])
    print(json.dumps(result))


if __name__ == "__main__":
    main()
