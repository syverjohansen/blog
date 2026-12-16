"""XC producer evidence staging. A producer clock never proves pre-race retention."""

from __future__ import annotations

import argparse
import csv
import hashlib
import itertools
import json
import math
import os
import re
import shutil
import subprocess
import tempfile
from datetime import UTC, date, datetime
from pathlib import Path

SCHEMA_ID = "nordicnumbers.model-run-evidence/v1"
ENTRY = "content/post/cross-country/drafts/race-picks-simulation.R"
WORKFLOW = ".github/workflows/cross-country-individual-predictions.yml"


class EvidenceError(ValueError):
    pass


def digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def canonical(value) -> bytes:
    return json.dumps(
        value,
        sort_keys=True,
        separators=(",", ":"),
        ensure_ascii=False,
        allow_nan=False,
    ).encode()


def hash_value(value) -> str:
    return hashlib.sha256(canonical(value)).hexdigest()


def write(path: Path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    data = json.dumps(value, indent=2, ensure_ascii=False, allow_nan=False) + "\n"
    fd, temporary = tempfile.mkstemp(dir=path.parent, prefix=".evidence-")
    try:
        with os.fdopen(fd, "w") as handle:
            handle.write(data)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def utc_now():
    return datetime.now(UTC).isoformat()


def missing(reason):
    return {"value": None, "status": "not_recorded", "reason": reason}


def require(ok, message):
    if not ok:
        raise EvidenceError(message)


def listify(x):
    return x if isinstance(x, list) else [x]


def _snapshot_inputs(
    root: Path,
    blog_root: Path,
    data_root: Path,
    run_id: str,
    blog_revision: str,
    ski_revision: str,
    workflow_revision: str,
    workflow_file: Path,
    synthetic=False,
    logical_date=None,
    workflow_path=WORKFLOW,
):
    if not (root / "plan-receipt.json").exists():
        begin(root, data_root / "races.csv", logical_date, run_id)
    require(
        not (root / "context.json").exists(),
        "Run context already exists; use a new attempt directory",
    )
    require(bool(re.fullmatch(r"[A-Za-z0-9:._-]+", run_id)), "Invalid run_id")
    for revision in (blog_revision, ski_revision, workflow_revision):
        require(
            bool(re.fullmatch("[0-9a-f]{40}", revision)),
            "Exact full source revisions required",
        )
    require(
        workflow_path in (WORKFLOW, ".github/workflows/xc-model-capture.yml"),
        "Unknown invoked workflow route",
    )
    paths = {
        "code/" + ENTRY: blog_root / ENTRY,
        "code/pipelines/model_run_evidence.R": blog_root
        / "pipelines/model_run_evidence.R",
        "code/pipelines/model_run_evidence.py": blog_root
        / "pipelines/model_run_evidence.py",
        "code/pipelines/model_run_evidence.schema.json": blog_root
        / "pipelines/model_run_evidence.schema.json",
        "code/content/post/shared/sport_params.R": blog_root
        / "content/post/shared/sport_params.R",
        "invoked_workflow/" + workflow_path: workflow_file,
    }
    if "content/post/shared/prediction_csv.R" in (blog_root / ENTRY).read_text():
        paths["code/content/post/shared/prediction_csv.R"] = (
            blog_root / "content/post/shared/prediction_csv.R"
        )
    if workflow_path != WORKFLOW:
        for relative in (
            "pipelines/xc_model_capture.py",
            "pipelines/model_capture_crypto.py",
            ".github/model-capture-recipient.pem",
        ):
            paths["code/" + relative] = blog_root / relative
    if not synthetic and workflow_path != WORKFLOW:
        workflow_blob = subprocess.check_output(
            [
                "git",
                "-C",
                str(blog_root),
                "show",
                workflow_revision + ":" + workflow_path,
            ]
        )
        require(
            hashlib.sha256(workflow_blob).hexdigest() == digest(workflow_file),
            "Invoked workflow differs from pinned revision",
        )
    for filename in [
        "races.csv",
        "men_chrono_elevation.csv",
        "ladies_chrono_elevation.csv",
        "startlist_races_men.csv",
        "startlist_races_ladies.csv",
    ]:
        p = data_root / filename
        if filename.startswith("startlist") and not p.exists():
            continue
        paths["inputs/" + filename] = p
    inputs = []
    for name, path in paths.items():
        require(path.is_file(), f"Missing invocation input: {name}")
        if not synthetic and name.startswith("code/"):
            relative = name[len("code/") :]
            blob = subprocess.check_output(
                ["git", "-C", str(blog_root), "show", blog_revision + ":" + relative]
            )
            require(
                hashlib.sha256(blob).hexdigest() == digest(path),
                f"Code does not match declared revision: {relative}",
            )
        archived = root / "snapshots" / name
        archived.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(path, archived)
        inputs.append(
            {
                "logical_name": name,
                "source_path": str(path.resolve()),
                "archive_path": str(archived.relative_to(root)),
                "sha256": digest(archived),
            }
        )
    require(logical_date is not None, "Explicit logical date required")
    plan = []
    for row in csv.DictReader((data_root / "races.csv").read_text().splitlines()):
        raw_date = row.get("Date", "")
        parsed_date = None
        for fmt in ["%m/%d/%Y", "%Y-%m-%d"]:
            try:
                parsed_date = datetime.strptime(raw_date, fmt).date()
                break
            except ValueError:
                pass
        require(
            parsed_date == date.fromisoformat(logical_date),
            "Prepared schedule contains a different logical date",
        )
        if row.get("Distance") in ["Rel", "Ts"]:
            continue
        hits = re.search(r"[?&]raceid=([0-9]+)", row.get("Startlist", ""))
        require(hits is not None, "Schedule event lacks source raceid")
        plan.append(
            {
                "event_id": "fis:CC:" + hits.group(1) + ":final",
                "source_event_id": hits.group(1),
            }
        )
    require(plan, "No individual events in prepared schedule")
    require(
        len({x["event_id"] for x in plan}) == len(plan),
        "Duplicate planned event identity",
    )
    write(
        root / "context.json",
        {
            "plan_receipt_sha256": digest(root / "plan-receipt.json"),
            "logical_date": logical_date,
            "schedule_plan": plan,
            "run_id": run_id,
            "blog_revision": blog_revision,
            "ski_revision": ski_revision,
            "workflow_revision": workflow_revision,
            "workflow_path": workflow_path,
            "entry_path": ENTRY,
            "snapshot_at": utc_now(),
            "source_mode": "synthetic_fixture"
            if synthetic
            else "commit_verified_runtime",
            "inputs": inputs,
        },
    )


def snapshot(*args, **kwargs):
    root = kwargs.get("root", args[0] if args else None)
    run_id = kwargs.get("run_id", args[3] if len(args) > 3 else None)
    try:
        return _snapshot_inputs(*args, **kwargs)
    except Exception as ex:
        reconcile(Path(root), run_id, "failure", "snapshot_failed:" + type(ex).__name__)
        raise EvidenceError("Snapshot failed; attempt ledger/index retained") from ex


def artifact(root: Path, relative: str):
    p = root / relative
    require(
        p.resolve().is_relative_to(root.resolve()),
        "Artifact path escapes evidence directory",
    )
    require(p.is_file(), f"Missing artifact {relative}")
    return {"path": relative, "sha256": digest(p)}


def _validate_v1(m, expected_run_id=None, require_independent=False):
    import jsonschema

    schema = json.loads(Path(__file__).with_suffix(".schema.json").read_text())
    try:
        jsonschema.Draft202012Validator(schema).validate(m)
    except jsonschema.ValidationError as ex:
        raise EvidenceError("Public evidence schema violation") from ex
    require(m.get("schema_id") == SCHEMA_ID, "Wrong evidence schema")
    require(bool(m.get("run_id")), "Missing run ID")
    if expected_run_id:
        require(m["run_id"] == expected_run_id, "Mismatched run ID")
    require(
        m.get("status") == "unverified_producer_export",
        "Producer export must remain unverified",
    )
    require(
        m.get("independent_retention", {}).get("value") is None,
        "Producer cannot attest independent retention",
    )
    if require_independent:
        raise EvidenceError(
            "Missing independently verified retention receipt; producer clock/Git dates are insufficient"
        )
    require(m.get("events"), "No event evidence")
    require(
        m["environment_sha256"] == hash_value(m["environment"]),
        "Environment receipt mismatch",
    )
    require(
        m["forecast_snapshot_id"] == hash_value(m["events"]),
        "Forecast snapshot digest mismatch",
    )
    keys = set()
    ledger = m["attempt_ledger"]
    require(
        all(x["run_id"] == m["run_id"] for x in ledger), "Attempt ledger/run mismatch"
    )
    require(
        {x["event_id"] for x in ledger if x["status"] == "captured"}
        == {x["event_id"] for x in m["events"]},
        "Attempt ledger/event mismatch",
    )
    require(
        len({x["event_id"] for x in ledger}) == len(ledger),
        "Duplicate attempt ledger event",
    )
    for e in m["events"]:
        require(e["event_id"] not in keys, "Duplicate event identity")
        keys.add(e["event_id"])
        require(e["run_id"] == m["run_id"], "Mismatched event/run identity")
        require(e["model_version"] == m["model_version"], "Mismatched model version")
        require(
            e["model_artifact"]["run_id"] == m["run_id"],
            "Mismatched fitted model/run identity",
        )
        require(
            e["model_artifact"]["artifact"]["sha256"]
            == e["model_artifact"]["fit_receipt"]["serialized_model_sha256"],
            "Model artifact receipt mismatch",
        )
        require(
            e["input_snapshot_sha256"] == hash_value(m["input_artifacts"]),
            "Event input snapshot mismatch",
        )
        require(
            e["event_id"] == "fis:CC:" + e["source_event_id"] + ":final",
            "Event source identity mismatch",
        )
        require(e["roster_sha256"] == hash_value(e["roster"]), "Roster hash mismatch")
        require(
            e["model_artifact"]["fit_receipt"]["training_rows_sha256"]
            == hash_value(e["model_artifact"]["training_rows"]),
            "Training receipt mismatch",
        )
        N = e["simulation"]["simulations"]
        require(isinstance(N, int) and N > 0, "Invalid simulation count")
        required = [a["athlete_id"] for a in e["athletes"]]
        require(len(required) == len(set(required)), "Duplicate forecast participant")
        require(
            e["simulation"]["participant_order"] == e["included_athlete_ids"],
            "Participant order mismatch",
        )
        require(
            set(required) == set(e["included_athlete_ids"]),
            "Forecast participant mismatch",
        )
        for a in e["athletes"]:
            require(
                a["run_id"] == m["run_id"] and a["event_id"] == e["event_id"],
                "Mismatched athlete binding",
            )
            require(
                a["model_artifact_sha256"] == e["model_artifact"]["artifact"]["sha256"],
                "Athlete/model receipt mismatch",
            )
            for k, c in a["rank_counts"].items():
                require(isinstance(c, int) and 0 <= c <= N, "Invalid rank count")
                require(
                    math.isclose(a["probabilities"][k], c / N, abs_tol=1e-15),
                    "Count/probability mismatch",
                )
            require(
                a["probabilities"]["top_1"] <= a["probabilities"]["top_3"],
                "Probability nesting mismatch",
            )
            vals = [c["value"] for c in a["distribution"]["components"]]
            rec = a["distribution"]["reconciliation"]
            if rec["status"] == "reconciled":
                require(
                    all(v is not None and math.isfinite(v) for v in vals),
                    "Missing reconciled component",
                )
                require(
                    abs(sum(vals) - a["distribution"]["mean"]) <= rec["tolerance"],
                    "Component reconciliation mismatch",
                )
        n = len(e["athletes"])
        for k in e["simulation"]["thresholds"]:
            require(
                sum(a["rank_counts"][f"top_{k}"] for a in e["athletes"])
                == min(k, n) * N,
                "Rank total mismatch",
            )
    return m


def public_roster(rows):
    """Canonicalize CSV boolean spelling on the evidence copy, never runtime input."""
    result = []
    for source in rows:
        row = dict(source)
        value = row.get("In_FIS_List")
        if isinstance(value, str):
            require(
                value.strip().lower() in ("true", "false"),
                "Explicit roster boolean required",
            )
            value = value.strip().lower() == "true"
        require(type(value) is bool, "Explicit roster boolean required")
        row["In_FIS_List"] = value
        result.append(row)
    return result


def prediction_scalar(value):
    """R/jsonlite may retain a one-element array dimension on predict.gam output."""
    if isinstance(value, list):
        require(len(value) == 1, "One scalar GAM prediction required")
        value = value[0]
    require(
        type(value) in (int, float) and math.isfinite(value),
        "Finite scalar GAM prediction required",
    )
    return value


def _finalize_success(root: Path, expected_run_id: str):
    context = json.loads((root / "context.json").read_text())
    require(context["run_id"] == expected_run_id, "Mismatched run context")
    for x in context["inputs"]:
        require(
            digest(root / x["archive_path"]) == x["sha256"],
            "Archived input hash mismatch",
        )
        require(
            digest(Path(x["source_path"])) == x["sha256"],
            "Input mutated during calculation",
        )
    capture = json.loads((root / "capture-status.json").read_text())
    if capture["errors"]:
        write(
            root / "attempt-ledger.json",
            {
                "run_id": expected_run_id,
                "attempts": [
                    {**x, "status": "failed_capture"} for x in context["schedule_plan"]
                ],
                "capture_errors": capture["errors"],
            },
        )
    require(not capture["errors"], "Capture errors: " + str(capture["errors"]))
    public_inputs = []
    for x in context["inputs"]:
        role, _, relative = x["logical_name"].partition("/")
        item = {
            "input_id": relative if role == "code" else Path(relative).name,
            "role": role,
            "sha256": x["sha256"],
        }
        if role in ["code", "invoked_workflow"]:
            revision = (
                context["blog_revision"]
                if role == "code"
                else context["workflow_revision"]
            )
            item["source_url"] = (
                "https://github.com/syverjohansen/blog/blob/"
                + revision
                + "/"
                + relative
            )
        public_inputs.append(item)
    codehash = hash_value([x for x in public_inputs if x["role"] == "code"])
    version = "xc-individual:" + context["blog_revision"] + ":code-sha256:" + codehash
    events = []
    for path in sorted((root / "events").glob("*.json")):
        raw = json.loads(path.read_text())
        sim = raw["simulation"]
        require(
            raw["fit_id"] == raw["model"]["fit_id"],
            "Raw event/model fit identity mismatch",
        )
        model = {k: raw["model"][k] for k in MODEL_FIELDS}
        require(
            set(raw["model"]) == set(MODEL_FIELDS), "Unexpected private model field"
        )
        require(
            type(sim["simulations"]) is int and sim["simulations"] > 0,
            "Raw N must be a positive integer",
        )
        N = sim["simulations"]
        ids = listify(sim["participant_order"])
        thresholds = listify(sim["thresholds"])
        require(
            len(ids)
            == len(sim["counts"])
            == len(listify(sim["means"]))
            == len(listify(sim["simulation_sds"])),
            "Raw simulation vector cardinality mismatch",
        )
        model["selected_features"] = listify(model["selected_features"])
        model["candidate_features"] = listify(model["candidate_features"])
        model["coefficients"] = listify(model["coefficients"])
        model["smooths"] = model["smooths"] or []
        private_model = artifact(root, model.pop("serialized_path"))
        require(
            private_model["sha256"] == model.pop("serialized_sha256"),
            "Serialized model differs from capture-time SHA256",
        )
        model["artifact"] = {
            "sha256": private_model["sha256"],
            "status": "captured_private_artifact_not_public_download",
        }
        model["run_id"] = expected_run_id
        model["fit_receipt"] = {
            "status": "producer_captured_not_independently_retained",
            "training_rows_sha256": hash_value(model["training_rows"]),
            "selection_rows_sha256": hash_value(model["selection_rows"]),
            "maximum_training_label_date": max(
                (
                    x["Date"]
                    for x in model["training_rows"]
                    if isinstance(x.get("Date"), str)
                ),
                default=None,
            ),
            "rating_chronology": missing(
                "Supplied rating/state bytes and source versions captured; historical K construction may depend on full-history season maxima. Row dates do not establish causal availability."
            ),
            "chronological_isolation": missing(
                "Runtime fits supplied history; no frozen train/validation/calibration separation is asserted."
            ),
            "serialized_model_sha256": model["artifact"]["sha256"],
        }
        e = {
            k: raw[k]
            for k in [
                "event_id",
                "source_namespace",
                "source_event_id",
                "stage",
                "variant_id",
                "race_type",
                "gender",
                "source_url",
                "schedule",
                "active_parameters",
                "roster",
            ]
        }
        e["roster"] = public_roster(e["roster"])
        e.update(
            run_id=expected_run_id,
            model_id="xc-individual",
            model_version=version,
            model_artifact=model,
            roster_sha256=hash_value(e["roster"]),
            input_snapshot_sha256=hash_value(public_inputs),
            actual_start_receipt=missing(
                "No independent actual-start receipt captured by this exporter."
            ),
            information_cutoff_receipt=missing(
                "Source-byte snapshot captured; source availability/forecast cutoff not independently attested."
            ),
            simulation={
                k: sim[k] for k in ["seed", "rng_kind", "tie_rule", "score_bounds"]
            },
            included_athlete_ids=ids,
            athletes=[],
        )
        e["simulation"]["rng_state_before_sha256"] = hash_value(sim["rng_state_before"])
        e["simulation"]["rng_state_after_sha256"] = hash_value(sim["rng_state_after"])
        e["simulation"].update(
            participant_order=ids, thresholds=thresholds, simulations=N
        )
        for i, count in enumerate(raw["simulation"]["counts"]):
            aid = count["athlete_id"]
            dist = {k: raw["distributions"][str(aid)][k] for k in DISTRIBUTION_FIELDS}
            inp = {k: raw["athlete_inputs"][str(aid)][k] for k in INPUT_FIELDS}
            inp["gam_prediction"] = prediction_scalar(inp["gam_prediction"])
            close(
                dist["mean"],
                listify(sim["means"])[i],
                "Distribution/simulation mean mismatch",
            )
            vals = listify(count["counts"])
            require(
                len(vals) == len(thresholds) and all(type(v) is int for v in vals),
                "Raw rank counts must exactly match thresholds",
            )
            require(aid == ids[i], "Raw count participant order mismatch")
            counts = {f"top_{k}": v for k, v in zip(thresholds, vals)}
            components = [
                {
                    "key": k,
                    "value": v,
                    "status": "observed" if v is not None else "not_recorded",
                    "unit": "placing_points",
                    "reason": None
                    if v is not None
                    else "Nonfinite weighted source samples; fallback is recorded separately.",
                }
                for k, v in dist.pop("components").items()
            ]
            rec_ok = all(c["value"] is not None for c in components)
            dist["components"] = components
            dist["simulation_sd"] = listify(sim["simulation_sds"])[i]
            dist["reconciliation"] = {
                "status": "reconciled" if rec_ok else "incomplete",
                "tolerance": 1e-8,
                "unit": "placing_points",
                "residual": sum(c["value"] for c in components) - dist["mean"]
                if rec_ok
                else None,
            }
            e["athletes"].append(
                {
                    "athlete_id": aid,
                    "run_id": expected_run_id,
                    "event_id": e["event_id"],
                    "model_artifact_sha256": model["artifact"]["sha256"],
                    "source_athlete_id": next(
                        (
                            r.get("FIS_Code") or r.get("FISCode")
                            for r in raw["roster"]
                            if r["ID"] == aid
                        ),
                        None,
                    ),
                    "source_athlete_id_status": "observed"
                    if any(
                        (r.get("FIS_Code") or r.get("FISCode"))
                        for r in raw["roster"]
                        if r["ID"] == aid
                    )
                    else "not_recorded",
                    "inputs": inp,
                    "distribution": dist,
                    "rank_counts": counts,
                    "simulations": N,
                    "probabilities": {k: v / N for k, v in counts.items()},
                    "probability_unit": "probability_0_1",
                }
            )
        intended = {r["ID"] for r in raw["roster"]}
        included = set(ids)
        e["coverage"] = {
            "status": "complete" if intended == included else "incomplete_field",
            "expected_athlete_ids": sorted(intended),
            "excluded_athlete_ids": sorted(intended - included),
            "reason": None
            if intended == included
            else "Simulation excluded roster athletes; no silent field intersection.",
        }
        events.append(e)
    captured = {x["event_id"] for x in events}
    ledger = [
        {
            **x,
            "run_id": expected_run_id,
            "status": "captured"
            if x["event_id"] in captured
            else "failed_no_event_export",
        }
        for x in context["schedule_plan"]
    ]
    write(
        root / "attempt-ledger.json",
        {
            "run_id": expected_run_id,
            "attempts": ledger,
            "capture_errors": capture["errors"],
        },
    )
    require(bool(events), "No captured events; see retained attempt ledger")
    m = {
        "schema_id": SCHEMA_ID,
        "schema_version": "1.1.1",
        "status": "unverified_producer_export",
        "run_id": expected_run_id,
        "model_id": "xc-individual",
        "model_version": version,
        "forecast_snapshot_id": hash_value(events),
        "input_snapshot_at": {
            "value": context["snapshot_at"],
            "status": "producer_clock",
        },
        "generated_at": {"value": utc_now(), "status": "producer_clock"},
        "independent_retention": missing(
            "No independent retention receipt. Generated time and Git dates do not prove pre-race availability."
        ),
        "invocation": {
            k: context[k]
            for k in [
                "logical_date",
                "blog_revision",
                "ski_revision",
                "workflow_revision",
                "workflow_path",
                "entry_path",
                "source_mode",
            ]
        },
        "attempt_ledger": ledger,
        "coverage_status": "complete"
        if all(x["status"] == "captured" for x in ledger)
        else "incomplete_attempts",
        "planned_events": context["schedule_plan"],
        "planned_events_sha256": hash_value(context["schedule_plan"]),
        "plan_receipt_sha256": context["plan_receipt_sha256"],
        "attempt_ledger_sha256": hash_value(ledger),
        "environment_sha256": hash_value(public_environment(capture["environment"])),
        "input_artifacts": public_inputs,
        "environment": public_environment(capture["environment"]),
        "events": events,
        "limitations": [
            "Producer evidence only; not trusted/latest/pre-race verified and no accuracy attached.",
            "Raw model/RDS and training/input receipts staged for retention; website ingestion must apply an independent receipt gate.",
        ],
    }
    validate_manifest(m, expected_run_id, evidence_root=root)
    # Public envelope exposes repository-relative logical names only, never local source paths.
    require(
        "/Users/" not in json.dumps(m) and "/home/" not in json.dumps(m),
        "Local path leaked into public manifest",
    )
    write(root / "model-run-evidence.json", m)
    write(
        root / "artifact-index.json",
        {
            "run_id": expected_run_id,
            "producer_manifest": artifact(root, "model-run-evidence.json"),
            "files": [
                artifact(root, str(p.relative_to(root)))
                for p in sorted(root.rglob("*"))
                if p.is_file() and p.name not in ["artifact-index.json", "context.json"]
            ],
        },
    )
    return m


# Integrity helpers for the unverified producer format. These do not confer trust.
TOLERANCE = 1e-8
MODEL_FIELDS = (
    "fit_id",
    "serialized_path",
    "serialized_sha256",
    "model_class",
    "selected_features",
    "candidate_features",
    "coefficient_representation",
    "response_scale",
    "coefficients",
    "formula",
    "smooths",
    "training_rows",
    "training_rows_scope",
    "selection_rows",
)
DISTRIBUTION_FIELDS = (
    "athlete_id",
    "history",
    "weighted_samples",
    "history_count",
    "gam_fill_count",
    "gam_variance_count",
    "base_mean",
    "mean",
    "raw_sd",
    "adjustment",
    "component_status",
    "unit",
    "condition_context",
    "condition_tests",
    "components",
)
INPUT_FIELDS = (
    "raw_transformed_input",
    "gam_prediction",
    "gam_residual_sd",
    "input_scope",
    "feature_input_status",
    "feature_input_reason",
)


def safe_run_id(value):
    require(
        isinstance(value, str)
        and value not in (".", "..")
        and re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9:._-]*", value),
        "Unsafe run ID",
    )
    return value


def parse_plan(schedule, logical_date):
    target = date.fromisoformat(logical_date)
    plan = []
    for row in csv.DictReader(schedule.read_text().splitlines()):
        day = None
        for fmt in ("%m/%d/%Y", "%Y-%m-%d"):
            try:
                day = datetime.strptime(row.get("Date", ""), fmt).date()
                break
            except ValueError:
                pass
        if (
            day != target
            or row.get("Distance", "").strip() in ("Rel", "Ts")
            or row.get("Sex", "").strip() not in ("M", "L")
        ):
            continue
        match = re.search(r"[?&]raceid=([0-9]+)", row.get("Startlist", ""))
        require(match is not None, "Eligible schedule row lacks source race ID")
        plan.append(
            {
                "event_id": "fis:CC:" + match.group(1) + ":final",
                "source_event_id": match.group(1),
            }
        )
    require(bool(plan), "No eligible events")
    require(
        len({x["event_id"] for x in plan}) == len(plan), "Duplicate eligible event plan"
    )
    return plan


def begin(root, schedule, logical_date, run_id):
    safe_run_id(run_id)
    root.mkdir(parents=True, exist_ok=True)
    require(not (root / "plan-receipt.json").exists(), "Attempt already initialized")
    # An honest unknown-plan ledger survives a missing/malformed source too.
    initial = {
        "run_id": run_id,
        "state": "initializing",
        "plan_scope": "unknown",
        "attempts": [],
        "errors": [],
        "export_ready": False,
    }
    write(root / "attempt-ledger.json", initial)
    try:
        plan = parse_plan(schedule, logical_date)
        shutil.copyfile(schedule, root / "initial-schedule.csv")
        receipt = {
            "run_id": run_id,
            "logical_date": logical_date,
            "schedule_sha256": digest(root / "initial-schedule.csv"),
            "planned_events": plan,
            "planned_events_sha256": hash_value(plan),
        }
        write(root / "plan-receipt.json", receipt)
        write(
            root / "attempt-ledger.json",
            {
                "run_id": run_id,
                "state": "planned",
                "plan_scope": "complete",
                "plan_receipt_sha256": digest(root / "plan-receipt.json"),
                "planned_events": plan,
                "attempts": [
                    {**x, "run_id": run_id, "status": "planned"} for x in plan
                ],
                "errors": [],
                "export_ready": False,
            },
        )
    except Exception as ex:
        initial.update(state="failed_plan", errors=[type(ex).__name__])
        write(root / "attempt-ledger.json", initial)
        raise
    return receipt


def read_plan(root, expected_run_id):
    receipt = json.loads((root / "plan-receipt.json").read_text())
    require(receipt["run_id"] == expected_run_id, "Plan/run mismatch")
    require(
        digest(root / "initial-schedule.csv") == receipt["schedule_sha256"],
        "Initial schedule hash mismatch",
    )
    require(
        parse_plan(root / "initial-schedule.csv", receipt["logical_date"])
        == receipt["planned_events"],
        "Retained schedule/plan mismatch",
    )
    require(
        hash_value(receipt["planned_events"]) == receipt["planned_events_sha256"],
        "Retained plan digest mismatch",
    )
    return receipt


def public_environment(raw):
    blas = raw.get("BLAS")
    name = re.split(r"[/\\]", blas)[-1] if isinstance(blas, str) else None
    return {
        "R_version": raw.get("R_version"),
        "platform": raw.get("platform"),
        "packages": {
            k: raw.get("packages", {}).get(k)
            for k in ("dplyr", "mgcv", "leaps", "jsonlite", "digest")
        },
        "BLAS": {"library_name": name, "descriptor_sha256": hash_value(blas)},
    }


def public_safety(value, field=None):
    if isinstance(value, dict):
        for key, v in value.items():
            public_safety(v, field=key)
    elif isinstance(value, list):
        for v in value:
            public_safety(v, field=field)
    elif isinstance(value, str):
        # A dual-name City label is source metadata, not an absolute path.
        # Keep this exception field-specific and alphabetic: no root slash,
        # colon, dot segments, backslash, numeric component or extra separator.
        if (field == "City" and len(value) <= 160 and re.fullmatch(
            r"[^\W\d_](?:[^\W\d_]|[ '’-])* / [^\W\d_](?:[^\W\d_]|[ '’-])*", value
        )):
            return
        # URLs are separately constrained by closed schemas and target checks.
        if value.startswith("https://"):
            return
        require(
            not re.search(r"(?<!\w)(?:/(?!/)|~[/\\]|[A-Za-z]:[/\\]|\\\\)", value),
            "Absolute/private path in public evidence",
        )


def close(a, b, message):
    require(
        type(a) in (int, float)
        and type(b) in (int, float)
        and math.isfinite(a)
        and math.isfinite(b)
        and math.isclose(a, b, rel_tol=1e-12, abs_tol=TOLERANCE),
        message,
    )


def validate_distribution(a, e):
    d = a["distribution"]
    p = e["active_parameters"]
    samples = d["weighted_samples"]
    h = d["history"]
    require(d["athlete_id"] == a["athlete_id"], "Distribution athlete mismatch")
    kinds = ("history", "gam_fill", "gam_variance")
    require(
        [s["sample_index"] for s in samples] == list(range(1, len(samples) + 1)),
        "Sample order mismatch",
    )
    for kind, key in zip(
        kinds, ("history_count", "gam_fill_count", "gam_variance_count")
    ):
        require(
            d[key] == sum(x["kind"] == kind for x in samples),
            "Sample kind count mismatch",
        )
    require(d["history_count"] == len(h), "History count mismatch")
    require(
        d["history_count"] + d["gam_fill_count"] == p["n_history_required"],
        "History/fill slot mismatch",
    )
    hs = [s for s in samples if s["kind"] == "history"]
    for i, (row, sample) in enumerate(zip(h, hs), 1):
        require(
            row["ID"] == a["athlete_id"] and sample["history_row_index"] == i,
            "History/sample identity mismatch",
        )
        if sample["points"] is not None and row["points"] is not None:
            close(sample["points"], row["points"], "History point mismatch")
    components = {c["key"]: c for c in d["components"]}
    required = {
        "history",
        "gam_fill",
        "gam_variance",
        "fallback",
        "period",
        "altitude",
        "mean_clamp",
    }
    require(
        set(components) == required and len(d["components"]) == len(required),
        "Missing/duplicate component labels",
    )
    complete = bool(samples) and all(
        type(s["points"]) in (int, float)
        and math.isfinite(s["points"])
        and type(s["weight"]) in (int, float)
        and math.isfinite(s["weight"])
        and s["weight"] >= 0
        for s in samples
    )
    total = sum(s["weight"] for s in samples) if complete else 0
    complete = complete and total > 0 and math.isfinite(total)
    rec = d["reconciliation"]
    require(
        rec["tolerance"] == TOLERANCE, "Tolerance is fixed, not producer-selectable"
    )
    if complete:
        require(
            [s["kind"] for s in samples]
            == [
                kind
                for kind, key in zip(
                    kinds, ("history_count", "gam_fill_count", "gam_variance_count")
                )
                for _ in range(d[key])
            ],
            "Sample kind/order mismatch",
        )
        for row, sample in zip(h, hs):
            days = (
                date.fromisoformat(e["schedule"]["Date"])
                - date.fromisoformat(row["Date"])
            ).days
            close(
                sample["weight"],
                math.exp(-p["decay_lambda"] * days),
                "History date/decay weight mismatch",
            )
        import statistics

        fill_weight = (
            statistics.median(s["weight"] for s in hs)
            if hs
            else math.exp(-p["decay_lambda"] * 365)
        ) * p["gam_fill_weight_factor"]
        for sample in samples:
            require(
                0 <= sample["points"] <= 100,
                "Sample points outside original clipping bounds",
            )
            if sample["kind"] == "gam_fill":
                close(sample["weight"], fill_weight, "GAM fill weight mismatch")
            if sample["kind"] == "gam_variance":
                close(
                    sample["weight"],
                    sum(x["weight"] for x in samples if x["kind"] != "gam_variance")
                    / d["gam_variance_count"],
                    "GAM variance weight mismatch",
                )
        base = sum(s["points"] * s["weight"] for s in samples) / total
        for s in samples:
            close(
                s["normalized_weight"],
                s["weight"] / total,
                "Normalized sample weight mismatch",
            )
            close(
                s["contribution"],
                s["points"] * s["weight"] / total,
                "Weighted sample contribution mismatch",
            )
        close(d["base_mean"], base, "Weighted base mean mismatch")
        for kind in kinds:
            close(
                components[kind]["value"],
                sum(
                    s["points"] * s["weight"] / total
                    for s in samples
                    if s["kind"] == kind
                ),
                "Weighted component mismatch",
            )
        close(components["fallback"]["value"], 0, "Unexpected finite-source fallback")
        sd = max(
            5,
            math.sqrt(
                sum(s["weight"] * (s["points"] - base) ** 2 for s in samples) / total
            ),
        )
        close(d["raw_sd"], sd, "Raw variance/SD mismatch")
        require(
            rec["status"] == "reconciled" and d["component_status"] == "observed",
            "Finite mixture status mismatch",
        )
    else:
        require(
            rec["status"] == "incomplete"
            and d["component_status"] == "incomplete_fallback",
            "Nonfinite mixture needs explicit incomplete fallback",
        )
        require(
            all(
                components[k]["value"] is None
                and components[k]["status"] == "not_recorded"
                for k in kinds
            ),
            "Nonfinite components must remain unknown",
        )
        require(
            all(
                s["normalized_weight"] is None and s["contribution"] is None
                for s in samples
            ),
            "Unknown source contribution invented",
        )
        close(components["fallback"]["value"], d["base_mean"], "Fallback/base mismatch")
    for kind in ("period", "altitude"):
        test = d["condition_tests"][kind]
        eligible = test["eligible"]
        applied = eligible and test["p_value"] is not None and test["p_value"] < 0.05
        require(test["applied"] == applied, "Condition gate mismatch")
        if applied:
            which = [
                i
                for i, row in enumerate(h)
                if (
                    row.get("Period") == d["condition_context"]["target_period"]
                    if kind == "period"
                    else row.get("AltitudeCategory")
                    == (
                        1 if d["condition_context"]["target_elevation_m"] >= 1300 else 0
                    )
                )
            ]
            require(
                len(h) >= 6 and len(which) >= 3 and len(h) - len(which) >= 3,
                "Ineligible condition sample counts",
            )
            wm = lambda idx: (
                sum(hs[i]["points"] * hs[i]["weight"] for i in idx)
                / sum(hs[i]["weight"] for i in idx)
            )
            close(
                components[kind]["value"],
                wm(which) - wm(range(len(h))),
                "Condition weighted delta mismatch",
            )
        else:
            close(components[kind]["value"], 0, "Inactive condition must be zero")
    if not complete:
        inp = a["inputs"]
        fallback_mean = (
            inp["gam_prediction"] if type(inp["gam_prediction"]) in (int, float) else 25
        )
        fallback_sd = (
            inp["gam_residual_sd"]
            if type(inp["gam_residual_sd"]) in (int, float)
            else 15
        )
        close(d["base_mean"], fallback_mean, "Fallback mean/input mismatch")
        close(d["raw_sd"], fallback_sd, "Fallback SD/input mismatch")
    close(
        d["adjustment"],
        components["period"]["value"] + components["altitude"]["value"],
        "Adjustment sum mismatch",
    )
    close(
        d["mean"],
        d["base_mean"] + d["adjustment"] + components["mean_clamp"]["value"],
        "Mean/clamp mismatch",
    )
    if complete:
        close(
            components["mean_clamp"]["value"],
            max(0, min(100, d["base_mean"] + d["adjustment"]))
            - (d["base_mean"] + d["adjustment"]),
            "Mean clamp mismatch",
        )
        close(
            rec["residual"],
            sum(c["value"] for c in components.values()) - d["mean"],
            "Residual mismatch",
        )
    close(
        d["simulation_sd"],
        max(p["sd_min"], min(p["sd_max"], d["raw_sd"] * p["sd_scale_factor"])),
        "Effective simulation SD mismatch",
    )


def expected_race_type(schedule):
    """Mirror the pinned R determine_race_type_key, without fitting or inference.

    Team formats are outside this route. Sprint ignores MS in the production
    resolver, but the captured start-type descriptor must still be a valid 0/1.
    Other technique labels use the production generic-distance fallback.
    """
    distance, technique, ms = (schedule.get(k) for k in ("Distance", "Technique", "MS"))
    require(
        type(distance) in (str, int, float) and str(distance) != "",
        "Missing distance/format",
    )
    require(distance not in ("Rel", "Ts"), "Team format cannot use individual route")
    require(isinstance(technique, str), "Missing technique descriptor")
    require(
        type(ms) in (int, float, str) and str(ms) in ("0", "1", "0.0", "1.0"),
        "Invalid start type",
    )
    mass = float(ms) == 1
    if distance == "Sprint":
        require(technique in ("C", "F"), "Unsupported sprint technique")
        return "Sprint_" + technique
    if technique in ("C", "F"):
        return "Distance_" + technique + ("_Ms" if mass else "_Ind")
    if technique == "P":
        return "Distance_Ms"
    return "Distance_Ms" if mass else "Distance_Ind"


def validate_event_target(event):
    schedule = event["schedule"]
    require(
        event["model_id"] == "xc-individual"
        and event["source_namespace"] == "FIS:CC"
        and event["stage"] == "final",
        "Wrong sport/format/stage route",
    )
    require(event["gender"] in ("men", "ladies"), "Unsupported route gender")
    require(
        schedule["Sex"] == ("M" if event["gender"] == "men" else "L"),
        "Sex/gender mismatch",
    )
    expected = expected_race_type(schedule)
    require(
        event["race_type"] == expected,
        "Model target contradicts retained schedule descriptors",
    )
    require(
        event["variant_id"] == "xc-individual:" + expected.replace("_", "-").lower(),
        "Variant/target mismatch",
    )
    require(
        event["model_artifact"]["fit_id"] == event["gender"] + "_" + expected,
        "Model fit/sex/target mismatch",
    )


def validate_plan_identities(plan, ledger):
    for row in plan + ledger:
        source = row["source_event_id"]
        require(
            isinstance(source, str)
            and re.fullmatch(r"[0-9]+", source)
            and row["event_id"] == "fis:CC:" + source + ":final",
            "Plan/ledger source identity mismatch",
        )
    require(
        {(x["event_id"], x["source_event_id"]) for x in plan}
        == {(x["event_id"], x["source_event_id"]) for x in ledger},
        "Plan/ledger identity tuples mismatch",
    )


def validate_manifest(
    m, expected_run_id=None, require_independent=False, evidence_root=None
):
    public_safety(m)
    _validate_v1(m, expected_run_id, require_independent)
    safe_run_id(m["run_id"])
    inputs = m["input_artifacts"]
    require(
        len({(x["role"], x["input_id"]) for x in inputs}) == len(inputs),
        "Duplicate input receipt identity",
    )
    codehash = hash_value([x for x in inputs if x["role"] == "code"])
    require(
        m["model_version"]
        == "xc-individual:"
        + m["invocation"]["blog_revision"]
        + ":code-sha256:"
        + codehash,
        "Model/code version binding mismatch",
    )
    from datetime import datetime

    for timestamp in (m["generated_at"], m["input_snapshot_at"]):
        require(
            timestamp["status"] == "producer_clock"
            and datetime.fromisoformat(timestamp["value"]).utcoffset() is not None,
            "Honest timezone-aware producer timestamp required",
        )
    require(
        m["planned_events_sha256"] == hash_value(m["planned_events"]),
        "Public plan digest mismatch",
    )
    require(
        m["attempt_ledger_sha256"] == hash_value(m["attempt_ledger"]),
        "Ledger digest mismatch",
    )
    require(
        {x["event_id"] for x in m["planned_events"]}
        == {x["event_id"] for x in m["attempt_ledger"]},
        "Attempt ledger omits planned events",
    )
    require(
        len(m["planned_events"]) == len(m["attempt_ledger"]), "Duplicate planned event"
    )
    require(
        m["coverage_status"]
        == (
            "complete"
            if all(x["status"] == "captured" for x in m["attempt_ledger"])
            else "incomplete_attempts"
        ),
        "Coverage status mismatch",
    )
    validate_plan_identities(m["planned_events"], m["attempt_ledger"])
    for event in m["events"]:
        validate_event_target(event)
        model = event["model_artifact"]
        sim = event["simulation"]
        if m["schema_version"] == "1.1.1":
            require(
                isinstance(model["candidate_features"], list),
                "Current candidate features must be an array",
            )
        require(
            model["fit_receipt"]["selection_rows_sha256"]
            == hash_value(model["selection_rows"]),
            "Selection receipt mismatch",
        )
        require(
            event["variant_id"]
            == "xc-individual:" + event["race_type"].replace("_", "-").lower(),
            "Variant/target mismatch",
        )
        thresholds = (
            [1, 3, 6, 12, 30]
            if event["race_type"].startswith("Sprint")
            else [1, 3, 5, 10, 30]
        )
        require(sim["thresholds"] == thresholds, "Wrong target thresholds")
        require(
            event["schedule"]["Sex"] == ("M" if event["gender"] == "men" else "L"),
            "Sex/gender mismatch",
        )
        for url in (event["source_url"], event["schedule"]["Startlist"]):
            require(
                re.fullmatch(
                    r"https://www\.fis-ski\.com/DB/general/results\.html\?[^\s]+", url
                )
                and re.search(
                    r"[?&]raceid=" + event["source_event_id"] + r"(?:&|$)", url
                )
                and re.search(r"[?&]sectorcode=CC(?:&|$)", url),
                "Source URL/event target mismatch",
            )
        require(
            event["schedule"]["Date"] == m["invocation"]["logical_date"],
            "Event logical date mismatch",
        )
        expected = {"top_" + str(k) for k in thresholds}
        for a in event["athletes"]:
            require(
                type(a["simulations"]) is int
                and a["simulations"] == sim["simulations"],
                "Athlete N mismatch",
            )
            require(
                set(a["rank_counts"]) == set(a["probabilities"]) == expected,
                "Threshold key mismatch",
            )
            require(
                all(type(x) is int for x in a["rank_counts"].values()),
                "Strict integer counts required",
            )
            require(
                all(
                    a["probabilities"]["top_" + str(k)]
                    <= a["probabilities"]["top_" + str(j)]
                    for k, j in itertools.pairwise(thresholds)
                ),
                "All-threshold nesting mismatch",
            )
            roster_row = next(r for r in event["roster"] if r["ID"] == a["athlete_id"])
            source_id = roster_row.get("FIS_Code") or roster_row.get("FISCode")
            require(
                a["source_athlete_id"] == source_id
                and a["source_athlete_id_status"]
                == ("observed" if source_id is not None else "not_recorded"),
                "Source athlete ID/status mismatch",
            )
            validate_distribution(a, event)
        roster = {r["ID"] for r in event["roster"]}
        included = set(event["included_athlete_ids"])
        coverage = event["coverage"]
        require(
            included <= roster
            and coverage["expected_athlete_ids"] == sorted(roster)
            and coverage["excluded_athlete_ids"] == sorted(roster - included),
            "Field coverage mismatch",
        )
        require(
            coverage["status"]
            == ("complete" if roster == included else "incomplete_field"),
            "Field coverage status mismatch",
        )
    if evidence_root is not None:
        verify_retained(m, evidence_root)
    return m


def verify_retained(m, root):
    plan = read_plan(root, m["run_id"])
    context = json.loads((root / "context.json").read_text())
    require(
        digest(root / "plan-receipt.json")
        == context["plan_receipt_sha256"]
        == m["plan_receipt_sha256"],
        "Plan receipt changed",
    )
    require(
        context["schedule_plan"] == plan["planned_events"] == m["planned_events"],
        "Manifest/context/retained plan mismatch",
    )
    for row in context["inputs"]:
        require(
            digest(root / row["archive_path"]) == row["sha256"]
            and digest(Path(row["source_path"])) == row["sha256"],
            "Input changed after capture",
        )
    for event in m["events"]:
        source_rows = list(
            csv.DictReader((root / "initial-schedule.csv").read_text().splitlines())
        )
        source = next(
            x
            for x in source_rows
            if re.search(
                r"[?&]raceid=" + event["source_event_id"] + r"(?:&|$)",
                x.get("Startlist", ""),
            )
        )
        require(
            expected_race_type(source) == event["race_type"],
            "Retained schedule/model target mismatch",
        )
        for field in ("Sex", "Distance", "Technique", "MS"):
            require(
                str(source[field]) == str(event["schedule"][field]),
                "Event descriptors disagree with retained schedule",
            )
        raw = json.loads(
            (root / "events" / (event["source_event_id"] + ".json")).read_text()
        )
        require(
            artifact(root, raw["model"]["serialized_path"])["sha256"]
            == raw["model"]["serialized_sha256"]
            == event["model_artifact"]["artifact"]["sha256"],
            "RDS capture/finalization binding mismatch",
        )


def retain_index(root, run_id, ready):
    files = [
        artifact(root, str(p.relative_to(root)))
        for p in sorted(root.rglob("*"))
        if p.is_file() and p.name != "artifact-index.json"
    ]
    write(
        root / "artifact-index.json",
        {"run_id": run_id, "export_ready": ready, "files": files},
    )


def reconcile(root, expected_run_id, run_status="failure", error=None):
    root.mkdir(parents=True, exist_ok=True)
    try:
        receipt = read_plan(root, expected_run_id)
        plan = receipt["planned_events"]
        scope = "complete"
    except (OSError, ValueError, KeyError, TypeError):
        # Preserve the previously claimed plan even if its receipt is corrupt;
        # never erase known attempts or label that recovered plan verified.
        plan = []
        scope = "unknown"
        for filename, key in (
            ("plan-receipt.json", "planned_events"),
            ("attempt-ledger.json", "planned_events"),
        ):
            try:
                previous_plan = json.loads((root / filename).read_text())
                if previous_plan.get("run_id") == expected_run_id and isinstance(
                    previous_plan.get(key), list
                ):
                    plan = previous_plan[key]
                    scope = "unverified_recovered_plan"
                    break
            except (OSError, ValueError):
                continue
    captured = set()
    parse_errors = []
    for p in (root / "events").glob("*.json"):
        try:
            captured.add(json.loads(p.read_text())["event_id"])
        except (OSError, ValueError, KeyError, TypeError) as ex:
            parse_errors.append("invalid_event_capture:" + type(ex).__name__)
    attempts = [
        {
            **x,
            "run_id": expected_run_id,
            "status": "captured"
            if x["event_id"] in captured
            else "failed_no_event_export",
        }
        for x in plan
    ]
    try:
        previous = json.loads((root / "attempt-ledger.json").read_text())
    except (OSError, ValueError):
        previous = {}
    prior_errors = previous.get("errors", [])
    if not isinstance(prior_errors, list):
        prior_errors = ["invalid_prior_error_ledger"]
    previous.update(
        run_id=expected_run_id,
        state="failed" if run_status != "success" or error else "completed",
        plan_scope=scope,
        planned_events=plan,
        attempts=attempts,
        errors=([error] if error else prior_errors if run_status != "success" else [])
        + parse_errors,
        export_ready=False,
        run_status=run_status,
    )
    write(root / "attempt-ledger.json", previous)
    retain_index(root, expected_run_id, False)
    return previous


def finalize(root, expected_run_id):
    # Ledger/index are retained on every error, including absent/malformed status.
    try:
        receipt = read_plan(root, expected_run_id)
        context = json.loads((root / "context.json").read_text())
        require(
            context["schedule_plan"] == receipt["planned_events"]
            and context["plan_receipt_sha256"] == digest(root / "plan-receipt.json"),
            "Context/initial plan mismatch",
        )
        capture = json.loads((root / "capture-status.json").read_text())
        require(
            capture.get("completed") is True, "R calculation did not complete normally"
        )
        m = _finalize_success(root, expected_run_id)
        ledger = reconcile(root, expected_run_id, "success")
        ledger["export_ready"] = True
        ledger["producer_manifest_sha256"] = digest(root / "model-run-evidence.json")
        write(root / "attempt-ledger.json", ledger)
        retain_index(root, expected_run_id, True)
        return m
    except Exception as ex:
        reconcile(
            root,
            expected_run_id,
            "failure",
            type(ex).__name__ + ": export validation failed",
        )
        raise EvidenceError(
            "Finalization failed; durable attempt ledger/index retained"
        ) from ex


def index_item(m, manifest):
    return {
        "run_id": m["run_id"],
        "model_id": m["model_id"],
        "model_version": m["model_version"],
        "forecast_snapshot_id": m["forecast_snapshot_id"],
        "source_mode": m["invocation"]["source_mode"],
        "status": m["status"],
        "generated_at": m["generated_at"],
        "manifest_sha256": digest(manifest),
        "event_ids": [x["event_id"] for x in m["planned_events"]],
        "captured_event_ids": [e["event_id"] for e in m["events"]],
        "coverage_status": m["coverage_status"],
        "attempt_ledger": m["attempt_ledger"],
        "planned_events_sha256": m["planned_events_sha256"],
        "url": "/data/models/run-evidence/" + m["run_id"] + "/model-run-evidence.json",
        "independent_retention": m["independent_retention"],
    }


def stage(manifest, public_root, expected_run_id, allow_synthetic=False):
    safe_run_id(expected_run_id)
    m = validate_manifest(
        json.loads(manifest.read_text()),
        expected_run_id,
        evidence_root=manifest.parent
        if (manifest.parent / "context.json").exists()
        else None,
    )
    require(
        allow_synthetic or m["invocation"]["source_mode"] == "commit_verified_runtime",
        "Synthetic evidence cannot be staged as production",
    )
    if (manifest.parent / "context.json").exists():
        ledger = json.loads((manifest.parent / "attempt-ledger.json").read_text())
        require(
            ledger.get("export_ready") is True
            and ledger.get("state") == "completed"
            and ledger.get("producer_manifest_sha256") == digest(manifest),
            "Attempt is not finalized/ready with these manifest bytes",
        )
    item = index_item(m, manifest)
    dest = public_root / expected_run_id
    indexpath = public_root / "index.json"
    require(
        not public_root.is_symlink() and not dest.is_symlink(),
        "Symlink publication destinations rejected",
    )
    index = (
        json.loads(indexpath.read_text())
        if indexpath.exists()
        else {"schema_id": "nordicnumbers.model-run-evidence-index/v1", "entries": []}
    )
    require(
        set(index) == {"schema_id", "entries"}
        and index["schema_id"] == "nordicnumbers.model-run-evidence-index/v1",
        "Invalid index",
    )
    seen = set()
    # Validate all existing catalog/download bindings before touching ANY output.
    for old in index["entries"]:
        rid = safe_run_id(old["run_id"])
        require(rid not in seen, "Duplicate catalog run")
        seen.add(rid)
        require(
            not (public_root / rid).is_symlink(), "Symlink catalog directories rejected"
        )
        oldpath = public_root / rid / "model-run-evidence.json"
        require(
            oldpath.is_file() and not oldpath.is_symlink(),
            "Missing/unsafe existing download",
        )
        oldmanifest = validate_manifest(json.loads(oldpath.read_text()), rid)
        require(
            old == index_item(oldmanifest, oldpath),
            "Existing catalog/download binding mismatch",
        )
    previous = next(
        (x for x in index["entries"] if x["run_id"] == expected_run_id), None
    )
    require(
        previous is None or previous == item,
        "Cannot overwrite run with different evidence",
    )
    if previous is not None:
        return item
    require(not dest.exists(), "Unindexed destination already exists")
    public_root.mkdir(parents=True, exist_ok=True)
    # Immutable run directory first; catalog is the atomic commit point. On an
    # ordinary I/O error roll back this NEW directory, never an existing record.
    with tempfile.TemporaryDirectory(dir=public_root, prefix=".stage-") as tmp:
        temp = Path(tmp)
        shutil.copyfile(manifest, temp / "model-run-evidence.json")
        shutil.copyfile(
            Path(__file__).with_suffix(".schema.json"),
            temp / "model_run_evidence.schema.json",
        )
        require(
            digest(temp / "model-run-evidence.json") == item["manifest_sha256"],
            "Staging copy hash mismatch",
        )
        os.rename(temp, dest)
        try:
            index["entries"].append(item)
            write(indexpath, index)
        except Exception:
            shutil.rmtree(dest)
            raise
    return item


def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="command", required=True)
    s = sub.add_parser("snapshot")
    for name in ["root", "blog-root", "data-root", "workflow-file"]:
        s.add_argument("--" + name, type=Path, required=True)
    for name in [
        "run-id",
        "blog-revision",
        "ski-revision",
        "workflow-revision",
        "logical-date",
    ]:
        s.add_argument("--" + name, required=True)
    s.add_argument(
        "--synthetic",
        action="store_true",
        help="Fixture-only: explicitly label unbound synthetic source context",
    )
    f = sub.add_parser("finalize")
    f.add_argument("--root", type=Path, required=True)
    f.add_argument("--run-id", required=True)
    v = sub.add_parser("validate")
    v.add_argument("manifest", type=Path)
    v.add_argument("--expected-run-id", required=True)
    v.add_argument("--require-independent", action="store_true")
    st = sub.add_parser("stage")
    st.add_argument("--manifest", type=Path, required=True)
    st.add_argument("--public-root", type=Path, required=True)
    st.add_argument("--expected-run-id", required=True)
    st.add_argument(
        "--allow-synthetic",
        action="store_true",
        help="Fixture-only staging; synthetic source mode remains explicit",
    )
    b = sub.add_parser("begin")
    b.add_argument("--root", type=Path, required=True)
    b.add_argument("--schedule", type=Path, required=True)
    b.add_argument("--logical-date", required=True)
    b.add_argument("--run-id", required=True)
    rc = sub.add_parser("reconcile")
    rc.add_argument("--root", type=Path, required=True)
    rc.add_argument("--run-id", required=True)
    rc.add_argument(
        "--run-status",
        choices=["success", "failure", "cancelled", "skipped"],
        required=True,
    )
    rc.add_argument("--github-output", type=Path)
    a = p.parse_args()
    if a.command == "begin":
        begin(a.root, a.schedule, a.logical_date, a.run_id)
    elif a.command == "reconcile":
        ready = False
        if a.run_status == "success":
            try:
                finalize(a.root, a.run_id)
                ready = True
            except EvidenceError:
                pass
        else:
            reconcile(a.root, a.run_id, a.run_status)
        if a.github_output:
            with a.github_output.open("a") as output:
                output.write("export_ready=" + str(ready).lower() + "\n")
        if a.run_status == "success" and not ready:
            raise EvidenceError(
                "Evidence incomplete; retained ledger blocks success staging"
            )
    elif a.command == "snapshot":
        snapshot(
            a.root,
            a.blog_root,
            a.data_root,
            a.run_id,
            a.blog_revision,
            a.ski_revision,
            a.workflow_revision,
            a.workflow_file,
            a.synthetic,
            a.logical_date,
        )
    elif a.command == "finalize":
        finalize(a.root, a.run_id)
    elif a.command == "stage":
        stage(a.manifest, a.public_root, a.expected_run_id, a.allow_synthetic)
    else:
        validate_manifest(
            json.loads(a.manifest.read_text()), a.expected_run_id, a.require_independent
        )


if __name__ == "__main__":
    main()
