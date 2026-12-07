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
from datetime import date
import yaml
from pipelines.weekly_recap_publication import GENDERS, SUPPORTED_SPORTS, WeeklyRecapError, validate_sport_artifacts

ROOT = Path(__file__).resolve().parents[1]
SCHEMA = "nordicnumbers.weekly-recap-inputs/v2"
MODEL_FILES = tuple(f"content/post/{s}/drafts/race-recap2.R" for s in SUPPORTED_SPORTS) + (
    "content/post/shared/recap_history.R", "content/post/shared/sport_params.R",
    "content/post/shared/alpine_feature_state.R", "pipelines/alpine_feature_state.py", "pipelines/alpine_archive_authority.py", "pipelines/alpine_stream_authority.py", "pipelines/alpine_selection_authority.py", "pipelines/alpine_reconciliation_authority.py",
    "pipelines/resources/alpine_reconciliation/witness-transport.json",
    "pipelines/resources/alpine_reconciliation/semantic-obligations.json",
    "pipelines/resources/alpine_reconciliation/authority-control-inventory.json",
    "static/python/excel_to_hugo_multiple_sheets.py", "pipelines/weekly_recap_publication.py",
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
        names = ["races.csv"] + [f"{g}_{kind}.csv" for g in GENDERS for kind in ("chrono", "standings")]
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
            "results_coverage": {"sha256": digest(coverage)} if coverage.exists() else {"status": "absent"},
            "blog_code": {p: digest(blog_root / p) for p in MODEL_FILES}, "ski_code": ski_code,
            "settings": {"alpine_feature_mode": os.environ.get("NORDIC_ALPINE_FEATURE_MODE", "legacy-classified"), "alpine_bundle_sha256": os.environ.get("NORDIC_ALPINE_BUNDLE_SHA256"), "logical_date_override": str(logical_date), "generation_plan": generation_plan((blog_root / ".github/workflows/weekly-recap.yml").read_text())},
            "runtime": runtime_environment()}


def record_inputs(*, input_report, producer, **kwargs):
    report = json.loads(input_report.read_text())
    if report.get("logical_date") != str(kwargs["logical_date"]):
        raise WeeklyRecapError("input report date differs")
    value = bindings(**kwargs)
    report["model_inputs"] = {"schema": SCHEMA, "bindings": value, "bindings_sha256": hash_value(value), "producer": producer, "seal": None}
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
    artifacts = {f"{s}/{p.name}": digest(p) for s in kwargs["sports"] for p in validate_sport_artifacts(data_root, s)}
    item["seal"] = {"status": "generated_validated", "artifact_sha256": artifacts}
    input_report.write_text(json.dumps(report, indent=2) + "\n")
    return report


def main():
    p = argparse.ArgumentParser(description=__doc__);p.add_argument("command", choices=("record", "seal"))
    for k in ("ski-root", "prepared-root", "input-report", "data-root"):
        p.add_argument("--" + k, required=True, type=Path)
    p.add_argument("--logical-date", required=True, type=date.fromisoformat);p.add_argument("--sports", required=True)
    for k in ("repo", "run-id", "run-attempt", "blog-revision", "ski-revision", "mode"):
        p.add_argument("--" + k, required=True)
    a=p.parse_args();producer={k:getattr(a,k) for k in ("repo","run_id","run_attempt","blog_revision","ski_revision","mode")};producer['ski_repo']='syverjohansen/ski'
    kw=dict(blog_root=ROOT,ski_root=a.ski_root,prepared_root=a.prepared_root,logical_date=a.logical_date,sports=tuple(a.sports.split(',')),input_report=a.input_report,producer=producer)
    if a.command=='record':record_inputs(**kw)
    else:seal_inputs(data_root=a.data_root,**kw)

if __name__ == '__main__':main()
