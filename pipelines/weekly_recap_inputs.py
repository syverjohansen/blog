"""Bind the bytes/settings actually consumed by weekly recap generation/reuse."""
from __future__ import annotations
import argparse
import hashlib
import importlib.metadata
import json
import platform
import os
import subprocess
from pathlib import Path
from datetime import date, timedelta
import yaml
from pipelines.weekly_recap_publication import GENDERS, SUPPORTED_SPORTS, WeeklyRecapError, validate_sport_artifacts, model_sports, detect_recap_sports

ROOT = Path(__file__).resolve().parents[1]
SCHEMA = "nordicnumbers.weekly-recap-inputs/v2"
MODEL_FILES = tuple(f"content/post/{s}/drafts/race-recap2.R" for s in SUPPORTED_SPORTS) + (
    "content/post/shared/recap_history.R", "content/post/shared/sport_params.R",
    "content/post/shared/prediction_csv.R",
    "content/post/shared/alpine_feature_state.R", "pipelines/alpine_feature_state.py", "pipelines/alpine_archive_authority.py", "pipelines/alpine_stream_authority.py", "pipelines/alpine_selection_authority.py", "pipelines/alpine_reconciliation_authority.py",
    "pipelines/resources/alpine_reconciliation/witness-transport.json",
    "pipelines/resources/alpine_reconciliation/semantic-obligations.json",
    "pipelines/resources/alpine_reconciliation/authority-control-inventory.json",
    "static/python/excel_to_hugo_multiple_sheets.py", "pipelines/weekly_recap_publication.py",
    "pipelines/weekly_recap_standings.py", "pipelines/recap_identity_coverage.py", "pipelines/result_intake_observation.py", "pipelines/result_intake_transport.py",
    "pipelines/weekly_recap_recovery.py", "pipelines/weekly_recap_inputs.py", "pipelines/results_identity_continuation.py", "pipelines/recap_migration_deferral.py", "pipelines/resources/recap-migration-source.json",
)
GENERATION_NAMES = {
    "Set up supported Python runtime", "Install Python recap dependencies", "Install R recap dependencies",
    "Prepare accepted histories through recap cutoff", "Prepare elevation-enriched recap histories",
    "Refresh standings for input compatibility", "Record complete model input compatibility",
    "Generate and validate per-sport recap artifacts",
}


def digest(path):
    if not path.is_file() or path.is_symlink():
        raise WeeklyRecapError(f"missing/unsafe material input: {path.name}")
    return hashlib.sha256(path.read_bytes()).hexdigest()


def hash_value(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(",", ":"), allow_nan=False).encode()).hexdigest()


def generation_plan(text):
    workflow = yaml.safe_load(text)
    job = workflow["jobs"]["recap-and-publish"]
    steps = job["steps"]
    result = []
    names = set()
    for step in steps:
        name = step.get("name")
        if name in GENERATION_NAMES or step.get("uses", "").startswith("r-lib/actions/setup-r@"):
            result.append({k: v for k, v in step.items() if k not in ("if", "id")})
            names.add(name)
    if not GENERATION_NAMES <= names or not any(x.get("uses", "").startswith("r-lib/actions/setup-r@") for x in result):
        raise WeeklyRecapError("incomplete generation execution plan")
    return {"job_env": job.get("env", {}), "steps": result}


def runtime_environment():
    # Metadata only. No source/model fit, prediction or random draw.
    code = "p<-sort(unique(installed.packages()[,'Package']));v<-vapply(p,function(n)as.character(utils::packageVersion(n)),character(1));cat(jsonlite::toJSON(list(R=as.character(getRversion()),platform=R.version$platform,locale=Sys.getlocale(),rng_kind=RNGkind(),options=options()[c('na.action','contrasts','OutDec','digits','scipen')],packages=as.list(v)),auto_unbox=TRUE))"
    r = subprocess.run(["Rscript", "-e", code], check=True, capture_output=True, text=True)
    return {"R": json.loads(r.stdout), "python": platform.python_version(),
            "python_packages": {d.metadata["Name"]: d.version for d in importlib.metadata.distributions()}}


def bindings(*, blog_root, ski_root, prepared_root, logical_date, sports):
    files = {}
    optional_standings = None
    if "alpine" in sports and os.environ.get("NORDIC_ALPINE_FEATURE_MODE", "legacy-classified") == "state-v1":
        from pipelines.alpine_feature_state import read_bundle
        manifest_path = Path(os.environ.get("NORDIC_ALPINE_BUNDLE", ""))
        expected = os.environ.get("NORDIC_ALPINE_BUNDLE_SHA256", "")
        if digest(manifest_path) != expected:
            raise WeeklyRecapError("Alpine bundle external digest mismatch")
        bundle, paths, *_ = read_bundle(manifest_path, expected_manifest_sha256=expected)
        if "_archive_authority_receipt" in bundle:
            files["alpine/archive-reference-authority"] = {"status": "verified", "bindings": bundle["_archive_authority_receipt"]}
        if "_identity_reconciliation_receipt" in bundle:
            files["alpine/existing-identity-reconciliation-authority"] = {"status":"verified", "bindings":bundle["_identity_reconciliation_receipt"]}
        if "_stream_authority_receipt" in bundle:
            files["alpine/stream-checkpoint-authority"] = {"status": "verified", "bindings": bundle["_stream_authority_receipt"]}
        files["alpine/bundle-manifest"] = {"status": "present", "sha256": expected}
        for key, path in paths.items():
            files[f"alpine/bundle/{key}"] = {"status": "present", "sha256": digest(path)}
    ski_code = {"standings_contract.py": digest(ski_root / "standings_contract.py")}
    for sport in sports:
        if sport not in SUPPORTED_SPORTS:
            raise WeeklyRecapError("invalid material input sport")
        from pipelines.weekly_recap_standings import read_availability, RECEIPT
        availability = read_availability(prepared_root / sport) if sport == "alpine" else None
        if availability and availability["logical_date"] != str(logical_date):
            raise WeeklyRecapError("standings logical date differs")
        kinds = ("chrono",) if availability and availability["mode"] == "elo-only" else ("chrono", "standings")
        names = ["races.csv"] + [f"{g}_{kind}.csv" for g in GENDERS for kind in kinds]
        if availability:
            optional_standings = availability
            names += [RECEIPT] + [f"{g}_standings-source.json" for g in GENDERS]
            for gender, item in availability["genders"].items():
                retained = prepared_root / sport / f"{gender}_standings-source.json"
                if digest(retained) != item["rows_sha256"]:
                    raise WeeklyRecapError("retained standings source changed")
                rows = json.loads(retained.read_text())
                if type(rows) is not list or len(rows) != item["row_count"]:
                    raise WeeklyRecapError("retained standings source count differs")
        if sport != "alpine":
            names += ["elevation.csv"] + [f"{g}_chrono_elevation.csv" for g in GENDERS]
        for name in names:
            files[f"{sport}/{name}"] = {"status": "present", "sha256": digest(prepared_root / sport / name)}
        # Optional in the derivation contract: absence is explicit, never omitted evidence.
        for name in ("fis_identity_aliases.csv", "elevation.csv"):
            key = f"{sport}/{name}"
            if key not in files:
                p = prepared_root / key
                files[key] = {"status": "present", "sha256": digest(p)} if p.exists() else {"status": "absent", "sha256": None}
        relative = f"{SUPPORTED_SPORTS[sport]}/polars/standings_scrape.py"
        ski_code[relative] = digest(ski_root / relative)
    scope = prepared_root / "recap-scope.json"
    files["recap-scope"] = {"sha256": digest(scope)} if scope.exists() else {"status": "absent"}
    coverage = prepared_root / "results-receipts.json"
    return {"logical_date": str(logical_date), "sports": sorted(sports), "data": files,
            "optional_standings": optional_standings,
            "results_coverage": {"sha256": digest(coverage)} if coverage.exists() else {"status": "absent"},
            "blog_code": {p: digest(blog_root / p) for p in MODEL_FILES}, "ski_code": ski_code,
            "settings": {"alpine_feature_mode": os.environ.get("NORDIC_ALPINE_FEATURE_MODE", "legacy-classified"), "alpine_bundle_sha256": os.environ.get("NORDIC_ALPINE_BUNDLE_SHA256"), "logical_date_override": str(logical_date), "generation_plan": generation_plan((blog_root / ".github/workflows/weekly-recap.yml").read_text())},
            "runtime": runtime_environment()}


def preparation_bindings(report, *, prepared_root, logical_date, sports):
    """Bind full preparation provenance, including intended sports without models."""
    intended = report.get("intended_sports")
    histories = report.get("histories")
    if (not isinstance(intended, list) or not intended
            or len(set(intended)) != len(intended)
            or any(s not in SUPPORTED_SPORTS for s in intended)
            or tuple(report.get("model_sports", ())) != tuple(sports)
            or report.get("logical_date") != str(logical_date)
            or not isinstance(histories, list)):
        raise WeeklyRecapError("preflight full preparation scope differs")
    expected = {(sport, gender) for sport in intended for gender in GENDERS}
    observed = [(row.get("sport"), row.get("gender"))
                for row in histories if isinstance(row, dict)]
    if len(observed) != len(histories) or len(observed) != len(expected) or set(observed) != expected:
        raise WeeklyRecapError("preflight intended history evidence incomplete")
    cutoff = str(logical_date - timedelta(days=1))
    # An authenticated pending sport can have no usable required history, but
    # may never pass that exception into the unchanged two-gender model scope.
    if model_sports(report, tuple(intended), allow_empty=True) != tuple(sports):
        raise WeeklyRecapError("preflight modeled history scope differs")
    absent = set()
    from pipelines.recap_identity_coverage import pending
    for row in histories:
        source_sha = row.get("source_sha256")
        count = row.get("rows")
        sport, gender = row["sport"], row["gender"]
        receipt = report.get("results_coverage", {}).get("receipts", {}).get(sport, {})
        gap = pending(receipt)
        unmodeled_pending = sport not in sports and gap is not None
        missing = row.get("source_state") == "absent_in_bound_commit"
        if missing:
            relative = f"elo/python/alpine/polars/excel365/{gender}_chrono.csv"
            products = [] if gap is None else [p for p in gap['accepted_history_products'] if p['path'] == relative]
            if (sport != 'alpine' or not unmodeled_pending or source_sha is not None
                    or count != 0 or len(products) != 1
                    or products[0].get('sha256') is not None or products[0].get('git_blob') is not None):
                raise WeeklyRecapError("preflight absent history evidence invalid")
            absent.add(f"{sport}/{gender}_chrono.csv")
        elif (not isinstance(source_sha, str) or len(source_sha) != 64
                or any(c not in "0123456789abcdef" for c in source_sha)):
            raise WeeklyRecapError("preflight history evidence invalid")
        if (type(count) is not int or count < 0 or (count == 0 and not unmodeled_pending)
                or row.get("cutoff") != cutoff):
            raise WeeklyRecapError("preflight history evidence invalid")
    names = ["races.csv"] + [f"{gender}_chrono.csv" for gender in GENDERS]
    prepared = {}
    for sport in intended:
        for name in names:
            key = f"{sport}/{name}"
            path = prepared_root / key
            if key in absent:
                if path.exists() or path.is_symlink():
                    raise WeeklyRecapError("preflight absent prepared history appeared")
                prepared[key] = {"status": "absent"}
            else:
                prepared[key] = digest(path)
    evidence = {key: report.get(key) for key in ("logical_date", "intended_sports",
                "model_sports", "weekly_coverage", "results_coverage", "histories")}
    return {"evidence": evidence, "prepared_files": prepared}


def record_inputs(*, input_report, producer, **kwargs):
    report = json.loads(input_report.read_text())
    if report.get("logical_date") != str(kwargs["logical_date"]):
        raise WeeklyRecapError("input report date differs")
    value = bindings(**kwargs)
    report["model_inputs"] = {"schema": SCHEMA, "bindings": value, "bindings_sha256": hash_value(value), "producer": producer, "seal": None}
    if producer.get("mode") == "preflight":
        preparation = preparation_bindings(report, prepared_root=kwargs["prepared_root"], logical_date=kwargs["logical_date"], sports=kwargs["sports"])
        report["model_inputs"]["preflight_preparation"] = {"bindings": preparation, "bindings_sha256": hash_value(preparation)}
    input_report.write_text(json.dumps(report, indent=2) + "\n")
    return report


def read_bindings(report):
    item = report.get("model_inputs", {})
    if not isinstance(item, dict) or item.get("schema") != SCHEMA or not isinstance(item.get("bindings"), dict):
        raise WeeklyRecapError("complete material input receipt missing; old artifacts cannot be retrospectively certified")
    if hash_value(item["bindings"]) != item.get("bindings_sha256"):
        raise WeeklyRecapError("material input receipt digest differs")
    return item


def seal_inputs(*, input_report, data_root, producer, **kwargs):
    report = json.loads(input_report.read_text()); item = read_bindings(report)
    if item["producer"] != producer or producer.get("mode") != "generation" or item["seal"] is not None:
        raise WeeklyRecapError("only this original generation attempt can seal models")
    if bindings(**kwargs) != item["bindings"]:
        raise WeeklyRecapError("material inputs changed during generation")
    from pipelines.weekly_recap_standings import read_availability
    if "alpine" in kwargs["sports"] and read_availability(kwargs["prepared_root"] / "alpine") != read_availability(data_root / "alpine"):
        raise WeeklyRecapError("output standings coverage differs from consumed input")
    artifacts = {f"{s}/{p.name}": digest(p) for s in kwargs["sports"] for p in validate_sport_artifacts(data_root, s)}
    item["seal"] = {"status": "generated_validated", "artifact_sha256": artifacts}
    input_report.write_text(json.dumps(report, indent=2) + "\n")
    return report


def finish_preflight(*, input_report, data_root, producer, **kwargs):
    """Hash-seal a diagnostic of these exact inputs; never seal model artifacts."""
    if producer.get("mode") != "preflight":
        raise WeeklyRecapError("preflight requires an explicit diagnostic producer")
    report_raw = input_report.read_bytes()
    report = json.loads(report_raw)
    item = read_bindings(report)
    intended = tuple(report.get("intended_sports", ()))
    scope = {key: report.get(key) for key in
             ("intended_sports", "model_sports", "weekly_coverage", "results_coverage")}
    if (report.get("logical_date") != str(kwargs["logical_date"])
            or model_sports(report, intended) != kwargs["sports"]
            or json.loads((kwargs["prepared_root"] / "recap-scope.json").read_text()) != scope
            or item.get("producer") != producer or item.get("seal") is not None):
        raise WeeklyRecapError("preflight input scope or producer differs")
    current_preparation = preparation_bindings(report, prepared_root=kwargs["prepared_root"], logical_date=kwargs["logical_date"], sports=kwargs["sports"])
    preparation = item.get("preflight_preparation", {})
    if (not isinstance(preparation, dict)
            or preparation.get("bindings_sha256") != hash_value(current_preparation)
            or preparation.get("bindings") != current_preparation):
        raise WeeklyRecapError("full intended preparation changed during preflight")
    if bindings(**kwargs) != item["bindings"]:
        raise WeeklyRecapError("material inputs changed during preflight")
    if input_report.read_bytes() != report_raw:
        raise WeeklyRecapError("input report changed during preflight")
    return _write_preflight(data_root, producer, kwargs["logical_date"],
                            "prepared_inputs_compatible", item["bindings"], scope,
                            input_report_sha256=hashlib.sha256(report_raw).hexdigest(),
                            preparation=current_preparation,
                            job_budget=_preflight_budget(kwargs["blog_root"]))


def no_work_preflight(*, input_report, data_root, producer, **kwargs):
    """Successful no-work is explicit, not certification of unchecked histories."""
    if (producer.get("mode") != "preflight" or kwargs["sports"]
            or kwargs["logical_date"].weekday() != 0
            or detect_recap_sports(kwargs["ski_root"], kwargs["logical_date"])):
        raise WeeklyRecapError("no-work preflight scope differs")
    calendars = {sport: digest(kwargs["ski_root"] / name / "polars/excel365/races.csv")
                 for sport, name in SUPPORTED_SPORTS.items()}
    code = {path: digest(kwargs["blog_root"] / path) for path in MODEL_FILES}
    code[".github/workflows/weekly-recap.yml"] = digest(kwargs["blog_root"] / ".github/workflows/weekly-recap.yml")
    return _write_preflight(data_root, producer, kwargs["logical_date"],
                            "no_supported_races", {"calendars": calendars, "blog_code": code},
                            {"intended_sports": [], "model_sports": [],
                             "weekly_coverage": {}, "results_coverage": None},
                            compatibility_checks="not_applicable_no_supported_races",
                            job_budget=_preflight_budget(kwargs["blog_root"]))


def _preflight_budget(blog_root):
    path = blog_root / ".github/workflows/weekly-recap.yml"
    workflow = yaml.safe_load(path.read_text())
    job = workflow["jobs"]["recap-and-publish"]
    generation = next(step for step in job["steps"]
                      if step.get("name") == "Generate and validate per-sport recap artifacts")
    return {"workflow_sha256": digest(path), "runner_label": job["runs-on"],
            "configured_job_timeout_minutes": job.get("timeout-minutes"),
            "configured_generation_step_timeout_minutes": generation.get("timeout-minutes"),
            "actual_runtime_or_CPU_utilization_measured": False}


def _write_preflight(data_root, producer, logical_date, status, bindings_value, scope, **extra):
    value = {"schema_id": "nordicnumbers.weekly-recap-preflight/v1", "status": status,
             "diagnostic_only": True, "logical_date": str(logical_date),
             "cutoff": str(logical_date - timedelta(days=1)),
             "producer": producer, "scope": scope, "bindings": bindings_value,
             "bindings_sha256": hash_value(bindings_value),
             "effects": {"model_fitting": False, "simulation": False,
                         "model_recovery": False, "rendering": False, "publication": False}, **extra}
    value["diagnostic_sha256"] = hash_value(value)
    data_root.mkdir(parents=True, exist_ok=True)
    (data_root / "preflight-report.json").write_text(json.dumps(value, indent=2) + "\n")
    print(json.dumps({"status": status, "diagnostic_only": True,
                      "model_sports": scope["model_sports"], "publication": False}))
    return value


def main():
    p = argparse.ArgumentParser(description=__doc__);p.add_argument("command", choices=("record", "seal", "preflight", "preflight-no-work"))
    for k in ("ski-root", "prepared-root", "input-report", "data-root"):
        p.add_argument("--" + k, required=True, type=Path)
    p.add_argument("--logical-date", required=True, type=date.fromisoformat);p.add_argument("--sports", required=True)
    for k in ("repo", "run-id", "run-attempt", "blog-revision", "ski-revision", "mode"):
        p.add_argument("--" + k, required=True)
    a=p.parse_args();producer={k:getattr(a,k) for k in ("repo","run_id","run_attempt","blog_revision","ski_revision","mode")};producer['ski_repo']='syverjohansen/ski'
    kw=dict(blog_root=ROOT,ski_root=a.ski_root,prepared_root=a.prepared_root,logical_date=a.logical_date,sports=tuple(s for s in a.sports.split(',') if s),input_report=a.input_report,producer=producer)
    if a.command=='record':record_inputs(**kw)
    elif a.command=='seal':seal_inputs(data_root=a.data_root,**kw)
    elif a.command=='preflight':finish_preflight(data_root=a.data_root,**kw)
    else:no_work_preflight(data_root=a.data_root,**kw)

if __name__ == '__main__':main()
