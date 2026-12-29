"""Resume publication only from proven, compatible weekly model artifacts."""
from __future__ import annotations
import argparse
import base64
import hashlib
import json
import math
import re
import shutil
import subprocess
import tempfile
from datetime import date, datetime, timedelta, timezone
from pathlib import Path

from pipelines.weekly_recap_publication import (
    GENDERS, SUPPORTED_SPORTS, WeeklyRecapError, validate_sport_artifacts, model_sports,
)
from pipelines import weekly_recap_inputs as material
from pipelines import weekly_recap_readiness as readiness

ROOT = Path(__file__).resolve().parents[1]
MODEL_FILES = material.MODEL_FILES


def github(endpoint: str) -> dict:
    result = subprocess.run(["gh", "api", endpoint], check=True, capture_output=True, text=True, timeout=45)
    return json.loads(result.stdout)


def download(repo: str, run_id: str, day: date, destination: Path) -> None:
    subprocess.run(["gh", "run", "download", run_id, "--repo", repo, "--name",
                    f"weekly-recap-{day:%Y%m%d}-{run_id}", "--dir", str(destination)],
                   check=True, capture_output=True, text=True, timeout=120)


def history_signature(report: dict, day: date, sports: tuple[str, ...]) -> dict:
    if report.get("logical_date") != str(day):
        raise WeeklyRecapError("recovery artifacts belong to another week")
    signature = {}
    for row in report.get("histories", []):
        key = (row["sport"], row["gender"])
        if key in signature:
            raise WeeklyRecapError("duplicate recovery history receipt")
        if row.get("cutoff") != str(day - timedelta(days=1)):
            raise WeeklyRecapError("recovery history cutoff differs")
        signature[key] = tuple(row.get(field) for field in (
            "source_sha256", "rows", "latest_result_date", "cutoff"))
    if set(signature) != {(sport, gender) for sport in sports for gender in GENDERS}:
        raise WeeklyRecapError("recovery history coverage differs")
    return signature


def recovery_scope(report: dict, sports: tuple[str, ...]):
    """History provenance covers full intent; model payloads cover usable sports."""
    if "intended_sports" not in report:
        return sports, None  # Preserve the original full-scope receipt contract.
    intended = report["intended_sports"]
    if (not isinstance(intended, list) or not intended
            or any(not isinstance(s, str) or s not in SUPPORTED_SPORTS for s in intended)
            or len(set(intended)) != len(intended)):
        raise WeeklyRecapError("invalid intended recovery history scope")
    intended = tuple(intended)
    if model_sports(report, intended) != sports:
        raise WeeklyRecapError("recovery modeled output scope differs")
    scope = {key: report.get(key) for key in
             ("intended_sports", "model_sports", "weekly_coverage", "results_coverage")}
    return intended, scope



def authenticate_callback(run: dict, repo: str, jobs: list, source_report: dict) -> None:
    """Admit only a normal callback whose accepted source authenticated its trigger.

    Run API metadata does not retain the workflow_run event payload. Its trusted
    dependency job is therefore required, with the original gate and wiring
    byte-identical to the accepted default-branch source. Reauthenticate the
    upstream results referenced by the sealed input report as well. This is not
    permission to recover an arbitrary workflow_run artifact.
    """
    if repo != readiness.REPO or run.get("conclusion") not in {"success", "failure", "cancelled"}:
        raise WeeklyRecapError("callback recovery requires completed accepted normal generation")
    gate = [job for job in jobs if job.get("name") == "Check weekly dependencies (not publication)"]
    required = {"Evaluate required results readiness", "Retain explicit dependency state"}
    if (len(gate) != 1 or gate[0].get("conclusion") != "success" or
        any(sum(step.get("name") == name and step.get("conclusion") == "success"
                for step in gate[0].get("steps", [])) != 1 for name in required)):
        raise WeeklyRecapError("callback dependency authority is unavailable")
    metadata = github(f"repos/{repo}")
    if metadata.get("full_name") != repo or metadata.get("default_branch") != "main":
        raise WeeklyRecapError("callback default branch authority differs")
    accepted = github(f"repos/{repo}/git/ref/heads/main").get("object", {}).get("sha", "")
    head = run.get("head_sha", "")
    if not re.fullmatch(r"[0-9a-f]{40}", accepted):
        raise WeeklyRecapError("callback accepted revision unavailable")
    relation = github(f"repos/{repo}/compare/{head}...{accepted}")
    if (relation.get("status") not in ("ahead", "identical") or
        relation.get("base_commit", {}).get("sha") != head or
        relation.get("merge_base_commit", {}).get("sha") != head):
        raise WeeklyRecapError("callback source is not accepted default-branch ancestry")
    for path in ("pipelines/weekly_recap_readiness.py", ".github/workflows/weekly-recap.yml"):
        bodies = []
        for revision in (head, accepted):
            response = github(f"repos/{repo}/contents/{path}?ref={revision}")
            bodies.append(base64.b64decode("".join(response["content"].split()), validate=True))
        if bodies[0] != bodies[1]:
            raise WeeklyRecapError("callback trigger gate or workflow differs from accepted source")
    try:
        # Source scope/material/output seals are checked independently by recover.
        coverage = source_report["results_coverage"]
        sports = tuple(source_report["intended_sports"])
        class API:
            def get(self, endpoint): return github(endpoint)
        authority = readiness.authenticate_receipts(API(), sports, coverage)
        if set(authority) != set(sports) or not any(row["conclusion"] == "success" for row in authority.values()):
            raise ValueError("callback has no complete accepted upstream results")
    except (KeyError, TypeError, ValueError) as exc:
        raise WeeklyRecapError("callback upstream results authority differs") from exc

def recover(*, repo: str, run_id: str, logical_date: date, sports: tuple[str, ...],
            data_root: Path, input_report: Path, prepared_root: Path, ski_root: Path, blog_root: Path = ROOT) -> dict:
    if not re.fullmatch(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", repo) or not re.fullmatch(r"[1-9][0-9]*", run_id):
        raise WeeklyRecapError("invalid recovery repository/run ID")
    today = datetime.now(timezone.utc).date()
    if logical_date != today - timedelta(days=today.weekday()):
        raise WeeklyRecapError("recovery must target the current UTC week Monday")
    if not sports or len(set(sports)) != len(sports) or set(sports) - set(SUPPORTED_SPORTS):
        raise WeeklyRecapError("invalid recovery sport coverage")
    run = github(f"repos/{repo}/actions/runs/{run_id}")
    if (run.get("repository", {}).get("full_name") != repo or
        run.get("head_repository", {}).get("full_name") != repo or
        run.get("path", "").split("@", 1)[0] != ".github/workflows/weekly-recap.yml" or
        run.get("event") not in {"workflow_dispatch", "schedule", "workflow_run"} or
        run.get("head_branch") != "main" or
        run.get("status") != "completed"):
        raise WeeklyRecapError("recovery requires a completed trusted weekly workflow")
    jobs = github(f"repos/{repo}/actions/runs/{run_id}/attempts/{run['run_attempt']}/jobs?per_page=100")["jobs"]
    if not any(any(step.get("name") == "Generate and validate per-sport recap artifacts" and
                   step.get("conclusion") == "success" for step in job.get("steps", [])) for job in jobs):
        raise WeeklyRecapError("source run did not complete model generation/validation")
    head = run.get("head_sha", "")
    if not re.fullmatch(r"[0-9a-f]{40}", head):
        raise WeeklyRecapError("invalid recovery source revision")
    expected_report = json.loads(input_report.read_text())
    intended, expected_scope = recovery_scope(expected_report, sports)
    expected = history_signature(expected_report, logical_date, intended)
    if expected_scope is not None:
        try:
            prepared_scope = json.loads((prepared_root / "recap-scope.json").read_text())
        except (OSError, ValueError) as exc:
            raise WeeklyRecapError("prepared recovery scope is unavailable") from exc
        if prepared_scope != expected_scope:
            raise WeeklyRecapError("prepared recovery scope differs")
    expected_material = material.read_bindings(expected_report)
    fresh = material.bindings(blog_root=blog_root, ski_root=ski_root, prepared_root=prepared_root,
                              logical_date=logical_date, sports=sports)
    if fresh != expected_material["bindings"]:
        raise WeeklyRecapError("current material inputs changed or are missing since preparation")
    model_hashes = fresh["blog_code"]
    with tempfile.TemporaryDirectory(prefix="weekly-recap-recovery-") as temporary:
        downloaded = Path(temporary)
        download(repo, run_id, logical_date, downloaded)
        candidates = [path for path in (downloaded / "weekly-recap-json", downloaded)
                      if (path / "input-report.json").is_file()]
        if len(candidates) != 1:
            raise WeeklyRecapError("recovery input receipt is missing or ambiguous")
        source = candidates[0]
        source_report = json.loads((source / "input-report.json").read_text())
        source_intended, source_scope = recovery_scope(source_report, sports)
        if source_intended != intended or source_scope != expected_scope:
            raise WeeklyRecapError("original intended recovery scope or unavailable evidence differs")
        observed = history_signature(source_report, logical_date, intended)
        if observed != expected:
            raise WeeklyRecapError("accepted histories changed; fresh model generation is required")
        source_material = material.read_bindings(source_report)
        producer = source_material.get("producer", {})
        if not isinstance(producer, dict):
            raise WeeklyRecapError("material receipt producer lineage differs")
        if (producer.get("repo") != repo or producer.get("run_id") != run_id or
            producer.get("run_attempt") != str(run.get("run_attempt")) or
            producer.get("blog_revision") != head or producer.get("mode") != "generation" or
            not re.fullmatch(r"[0-9a-f]{40}", producer.get("ski_revision", "")) or
            producer.get("ski_repo") != "syverjohansen/ski"):
            raise WeeklyRecapError("material receipt producer lineage differs")
        if not isinstance(source_material.get("seal"), dict) or source_material["seal"].get("status") != "generated_validated":
            raise WeeklyRecapError("original generated material receipt is unsealed")
        if run.get("event") == "workflow_run":
            authenticate_callback(run, repo, jobs, source_report)
        if source_material["bindings"] != fresh:
            raise WeeklyRecapError("material inputs changed; fresh model generation is required")
        # Verify both current equality and the actual generating revision's code.
        for repository, revision, code in ((repo, head, fresh["blog_code"]),
                                           (producer["ski_repo"], producer["ski_revision"], fresh["ski_code"])):
            for relative, expected_hash in code.items():
                prefix = "elo/python/" if repository == producer["ski_repo"] else ""
                response = github(f"repos/{repository}/contents/{prefix}{relative}?ref={revision}")
                original = base64.b64decode("".join(response["content"].split()), validate=True)
                if hashlib.sha256(original).hexdigest() != expected_hash:
                    raise WeeklyRecapError(f"model/converter/derivation changed since generation: {relative}")
        response = github(f"repos/{repo}/contents/.github/workflows/weekly-recap.yml?ref={head}")
        original_workflow = base64.b64decode("".join(response["content"].split()), validate=True).decode()
        if material.generation_plan(original_workflow) != fresh["settings"]["generation_plan"]:
            raise WeeklyRecapError("source generation settings differ")
        files = []
        # Validate every sport before copying any recovered payload.
        for sport in sports:
            for path in validate_sport_artifacts(source, sport):
                document = json.loads(path.read_text())
                if sport == "alpine" and path.name == "standings-availability.json":
                    if document != fresh.get("optional_standings"):
                        raise WeeklyRecapError("recovered standings receipt differs from bound input")
                elif any(isinstance(value, (int, float)) and not math.isfinite(value)
                         for row in document["rows"] for value in row):
                    raise WeeklyRecapError(f"nonfinite recovered scores: {path.name}")
                files.append((sport, path))
        sealed_hashes = source_material["seal"].get("artifact_sha256")
        actual_hashes = {f"{sport}/{path.name}": material.digest(path) for sport, path in files}
        if sealed_hashes != actual_hashes:
            raise WeeklyRecapError("sealed artifact payload hashes differ")
        payload_hashes = {}
        for sport, path in files:
            target = data_root / sport / path.name
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(path, target)
            payload_hashes[f"{sport}/{path.name}"] = hashlib.sha256(target.read_bytes()).hexdigest()
    report = {"logical_date": str(logical_date), "source_run_id": run_id,
              "source_head_sha": head, "sports": list(sports), "model_sha256": model_hashes,
              "artifact_sha256": payload_hashes, "material_bindings_sha256": expected_material["bindings_sha256"],
              "source_run_attempt": producer["run_attempt"], "source_ski_revision": producer["ski_revision"],
              "source_generator_environment": fresh["runtime"], "status": "recovered_validated_models"}
    (data_root / "recovery-report.json").write_text(json.dumps(report, indent=2) + "\n")
    return report


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True)
    parser.add_argument("--run-id", required=True)
    parser.add_argument("--logical-date", required=True, type=date.fromisoformat)
    parser.add_argument("--sports", required=True)
    parser.add_argument("--data-root", required=True, type=Path)
    parser.add_argument("--input-report", required=True, type=Path)
    parser.add_argument("--prepared-root", required=True, type=Path)
    parser.add_argument("--ski-root", required=True, type=Path)
    args = vars(parser.parse_args())
    args["sports"] = tuple(args["sports"].split(","))
    print(json.dumps(recover(**args), indent=2))

if __name__ == "__main__":
    main()
