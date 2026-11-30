"""One publication-disabled current-data XC reference-field smoke. Never dispatches."""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import os
import re
import resource
import shutil
import subprocess
import tarfile
import time
from datetime import date
from pathlib import Path

from pipelines import model_run_evidence as evidence
from pipelines.cross_country_individual_publication import (
    _materialize_elevation_history,
)
from pipelines.model_capture_crypto import recipient, seal

ACCEPTED_SKI_REVISION = "5034096435eccc877fa557f403356a63a33584ab"
EVENT_ID = "52101"
REFERENCE_REVISION = "5371929836609784850e576cc476e1f36505d420"
REFERENCE_PATH = (
    "data/cross-country/drafts/race-picks/20261129/men_position_probabilities.json"
)
REFERENCE_SHA256 = "8c60fd04bf2631b55f057c667ae1d167b5c14b2bb1b69f64f5ac8b1f425bade3"
DATA_PATH = "elo/python/ski/polars/excel365"
SOURCE_NAMES = (
    "men_chrono.csv",
    "ladies_chrono.csv",
    "elevation.csv",
    "races.csv",
    "fis_identity_aliases.csv",
)


def write_csv(path, fields, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as out:
        writer = csv.DictWriter(out, fieldnames=fields)
        writer.writeheader()
        writer.writerows(rows)


def read_csv(path):
    with path.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        return reader.fieldnames, list(reader)


def reference_ledger(reference, scenario, aliases):
    evidence.require(
        evidence.digest(reference) == REFERENCE_SHA256,
        "Exact retained reference hash required",
    )
    rows = json.loads(reference.read_text())["rows"]
    bindings = {a["reference_id"]: a for a in scenario["athletes"]}
    evidence.require(
        len(rows) == len(bindings) == 84 and {str(x[1]) for x in rows} == set(bindings),
        "Complete exact reference field required",
    )
    ledger = []
    roster = []
    for name, identifier, nation, *_ in rows:
        ref = str(identifier)
        bound = bindings[ref]
        canonical = bound["canonical_id"]
        binding = bound["identity_binding"]
        fis = None
        if canonical is not None and canonical != ref:
            evidence.require(
                binding.get("method") == "reviewed_stable_fis_code_alias",
                "No name crosswalk allowed",
            )
            fis = binding["fis_code"]
            evidence.require(
                any(
                    a["sex"] == "M"
                    and a["fis_code"] == fis
                    and a["canonical_id"] == canonical
                    for a in aliases
                ),
                "Alias source does not confirm reviewed binding",
            )
        if ref == "340":
            evidence.require(
                canonical is None, "Unresolved reference340 must remain withheld"
            )
        else:
            evidence.require(
                canonical is not None, "Unexpected unresolved reference member"
            )
        ledger.append(
            {
                "reference_id": ref,
                "canonical_id": canonical,
                "status": "eligible_reference"
                if canonical
                else "identity_unresolved_withheld",
                "distribution": None,
                "probabilities": None,
            }
        )
        if canonical:
            roster.append(
                {
                    "ID": int(canonical),
                    "Skier": name,
                    "Nation": nation,
                    "FIS_Code": fis or "",
                    "In_FIS_List": "False",
                }
            )
    evidence.require(
        len(roster) == 83 and len({x["ID"] for x in roster}) == 83,
        "Exactly83 distinct resolved reference athletes required",
    )
    return ledger, roster


def prepare(args):
    recipient(args.recipient)  # fail closed BEFORE acquiring inputs or running R
    evidence.require(
        args.ski_revision == ACCEPTED_SKI_REVISION,
        "Only the reviewed accepted source pin is eligible",
    )
    blog = args.blog.resolve()
    ski = args.ski.resolve()
    work = args.work.resolve()
    evidence.require(
        blog not in work.parents
        and ski not in work.parents
        and work not in (blog, ski),
        "Capture output must be outside source checkouts",
    )
    for root, revision in ((blog, args.blog_revision), (ski, args.ski_revision)):
        actual = subprocess.check_output(
            ["git", "-C", str(root), "rev-parse", "HEAD"], text=True
        ).strip()
        evidence.require(
            actual == revision and len(revision) == 40,
            "Exact checked-out source revision required",
        )
    private = work / "private"
    inputs = private / "inputs"
    data = private / "prepared"
    inputs.mkdir(parents=True, exist_ok=True)
    data.mkdir()
    source = []
    for name in SOURCE_NAMES:
        original = ski / DATA_PATH / name
        blob = subprocess.check_output(
            [
                "git",
                "-C",
                str(ski),
                "show",
                args.ski_revision + ":" + DATA_PATH + "/" + name,
            ]
        )
        evidence.require(
            evidence.digest(original) == hashlib.sha256(blob).hexdigest(),
            "Supplied primary source differs from pinned commit",
        )
        shutil.copyfile(original, inputs / name)
        source.append(
            {
                "repository": "ski",
                "revision": args.ski_revision,
                "path": DATA_PATH + "/" + name,
                "sha256": evidence.digest(original),
            }
        )
    scenario_path = blog / "static/models/explorer.json"
    scenario = json.loads(scenario_path.read_text())["scenarios"][0]
    evidence.require(
        scenario["event"]["source_event_id"] == EVENT_ID
        and scenario["provenance"]["reference_field"]["forecast_sha256"]
        == REFERENCE_SHA256,
        "Exact reviewed reference/event binding required",
    )
    shutil.copyfile(scenario_path, inputs / "reviewed-explorer.json")
    shutil.copyfile(args.reference, inputs / "reference.json")
    _, aliases = read_csv(inputs / "fis_identity_aliases.csv")
    ledger, roster = reference_ledger(args.reference, scenario, aliases)
    fields, rows = read_csv(inputs / "races.csv")
    target = [
        r
        for r in rows
        if re.search(r"[?&]raceid=" + EVENT_ID + r"(?:&|$)", r.get("Startlist", ""))
    ]
    evidence.require(len(target) == 1, "Exactly one source event required")
    target = target[0]
    evidence.require(
        target["Sex"] == "M"
        and target["Distance"] == "5"
        and target["Technique"] == "F"
        and target["MS"] == "1",
        "Pinned target descriptors changed",
    )
    logical = date(2026, 12, 13)
    evidence.require(
        target["Date"] in ("12/13/2026", "2026-12-13"), "Pinned target date changed"
    )
    write_csv(data / "races.csv", fields, [target])
    for gender in ("men", "ladies"):
        _, history = read_csv(inputs / (gender + "_chrono.csv"))
        evidence.require(
            all(
                float(r.get("Place") or 0) == 0
                or date.fromisoformat(r["Date"])
                <= date.fromisoformat(args.as_of)
                < logical
                for r in history
            ),
            "Future label violates current-data as-of gate",
        )
        _materialize_elevation_history(
            inputs / (gender + "_chrono.csv"),
            inputs / "elevation.csv",
            data / (gender + "_chrono_elevation.csv"),
        )
    write_csv(data / "startlist_races_men.csv", list(roster[0]), roster)
    write_csv(data / "startlist_races_ladies.csv", list(roster[0]), [])
    evidence.write(private / "reference-ledger.json", ledger)
    evidence.write(
        private / "source-receipt.json",
        {
            "code_revision": args.blog_revision,
            "ski_revision": args.ski_revision,
            "source_files": source,
            "explorer_sha256": evidence.digest(scenario_path),
            "reference_revision": REFERENCE_REVISION,
            "reference_path": REFERENCE_PATH,
            "reference_sha256": REFERENCE_SHA256,
            "as_of_label": args.as_of,
            "observed_at": {"value": evidence.utc_now(), "status": "producer_clock"},
            "rating_chronology": "unknown",
            "reference_rows": 84,
            "eligible_rows": 83,
            "official_entry_list": False,
        },
    )
    root = private / "evidence"
    evidence.begin(root, data / "races.csv", logical.isoformat(), args.run_id)
    evidence.snapshot(
        root,
        blog,
        data,
        args.run_id,
        args.blog_revision,
        args.ski_revision,
        args.blog_revision,
        blog / ".github/workflows/xc-model-capture.yml",
        logical_date=logical.isoformat(),
        workflow_path=".github/workflows/xc-model-capture.yml",
    )
    evidence.write(
        private / "capture-invocation.json",
        {
            "run_id": args.run_id,
            "workflow_path": ".github/workflows/xc-model-capture.yml",
            "workflow_revision": args.blog_revision,
            "workflow_sha256": evidence.digest(
                blog / ".github/workflows/xc-model-capture.yml"
            ),
            "runtime_path": evidence.ENTRY,
            "runtime_flags": ["--vanilla"],
            "publication_disabled": True,
            "single_fit": "men_Distance_F_Ms",
            "seed": 20261129,
            "N": 1000,
        },
    )
    return root, data


def limit_child():
    resource.setrlimit(resource.RLIMIT_AS, (4 * 1024**3, 4 * 1024**3))
    resource.setrlimit(resource.RLIMIT_CPU, (900, 900))


def run(args):
    started = time.monotonic()
    root, data = prepare(args)
    private = args.work / "private"
    env = dict(
        os.environ,
        NORDIC_BLOG_ROOT=str(args.blog.resolve()),
        NORDIC_SKI_DATA_ROOT=str(data.resolve()),
        NORDIC_TEAM_DATA_ROOT=str(private / "empty-team"),
        NORDIC_PREDICTION_OUTPUT_ROOT=str(private / "predictions"),
        NORDIC_LOG_ROOT=str(private / "logs"),
        NORDIC_MODEL_EVIDENCE_ROOT=str(root),
        NORDIC_LOGICAL_DATE="2026-12-13",
        NORDIC_CAPTURE_ONLY="1",
        NORDIC_SIMULATION_SEED="20261129",
        TEST_MODE="false",
        OMP_NUM_THREADS="1",
        OPENBLAS_NUM_THREADS="1",
        MKL_NUM_THREADS="1",
    )
    with (private / "calculation.log").open("w") as log:
        result = subprocess.run(
            ["Rscript", "--vanilla", str(args.blog / evidence.ENTRY)],
            cwd=private,
            env=env,
            stdout=log,
            stderr=subprocess.STDOUT,
            timeout=900,
            preexec_fn=limit_child,
            check=False,
        )
    evidence.require(
        result.returncode == 0,
        "R calculation failed; details retained only in encrypted bundle",
    )
    manifest = evidence.finalize(root, args.run_id)
    evidence.require(
        len(manifest["events"]) == 1
        and len(list((root / "models").glob("*.rds"))) == 1,
        "Exactly one retained model/event required",
    )
    event = manifest["events"][0]
    evidence.require(
        event["model_artifact"]["fit_id"] == "men_Distance_F_Ms"
        and event["simulation"]["simulations"] == 1000
        and event["simulation"]["seed"] == 20261129,
        "Fit/seed/N scope mismatch",
    )
    evidence.require(
        len(event["athletes"]) == 83 and event["coverage"]["status"] == "complete",
        "All83 resolved reference athletes must have actual distributions/counts",
    )
    ledger = json.loads((private / "reference-ledger.json").read_text())
    by_id = {str(a["athlete_id"]): a for a in event["athletes"]}
    for row in ledger:
        if row["canonical_id"] is not None:
            athlete = by_id[row["canonical_id"]]
            row["distribution"] = athlete["distribution"]
            row["probabilities"] = athlete["probabilities"]
    evidence.write(private / "reference-ledger.json", ledger)
    evidence.write(
        private / "success.json",
        {
            "run_id": args.run_id,
            "duration_seconds": time.monotonic() - started,
            "child_max_rss": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
            "child_max_rss_unit": "KiB on hosted Linux; bytes on macOS",
            "child_address_space_limit_bytes": 4 * 1024**3,
            "child_cpu_limit_seconds": 900,
            "event_id": event["event_id"],
            "model_version": manifest["model_version"],
            "forecast_snapshot_id": manifest["forecast_snapshot_id"],
            "eligible_count": 83,
            "reference_count": 84,
            "all_sparse_inputs_retained": True,
        },
    )


def retain(args):
    # No plaintext may enter upload/. Missing/invalid recipient blocks raw export.
    recipient(args.recipient)
    private = args.work / "private"
    root = private / "evidence"
    upload = args.work / "upload"
    public = upload / "public"
    success = (private / "success.json").exists()
    phase = "public_stage" if success else "failure_reconcile"
    retention_error = None
    try:
        public.mkdir(parents=True, exist_ok=True)
        if success:
            evidence.stage(
                root / "model-run-evidence.json", public / "run-evidence", args.run_id
            )
        else:
            evidence.reconcile(root, args.run_id, "failure")
    except Exception as ex:  # noqa: BLE001 -- retain raw evidence even if projection fails
        retention_error = ex
        success = False
        # Errors remain private, and no stale/partial public success survives.
        # Reconciliation itself must not block encryption of existing raw files.
        try:
            evidence.write(
                private / "retention-failure.json",
                {
                    "run_id": args.run_id,
                    "phase": phase,
                    "error_class": type(ex).__name__,
                },
            )
            evidence.reconcile(
                root, args.run_id, "failure", error="capture_retention_failed"
            )
        except Exception:  # noqa: BLE001 -- preserve raw bytes despite reconciliation failure
            pass
        try:
            shutil.rmtree(public / "run-evidence", ignore_errors=True)
        except OSError:
            pass
    # Encrypt before any further public projection/receipt writes. A valid raw
    # bundle remains downloadable even when those writes or staging fail.
    buffer = io.BytesIO()
    with tarfile.open(fileobj=buffer, mode="w:gz") as archive:
        archive.add(private, arcname="private", recursive=True)
    encrypted = seal(buffer.getvalue(), args.recipient, args.run_id)
    evidence.write(upload / "private-capture.nncapture", encrypted)
    # Whitelist a bounded public receipt. No exception messages, filenames or paths.
    receipt = {
        "schema_id": "nordicnumbers.model-capture-summary/v1",
        "run_id": args.run_id,
        "status": "unverified_current_data_what_if"
        if success
        else "failed_unverified_capture",
        "publication_disabled": True,
        "reference_field_count": 84,
        "eligible_field_count": 83
        if (private / "reference-ledger.json").exists()
        else None,
        "withheld_reference_ids": ["340"],
        "probability_scope": "conditional on83 resolved reference athletes; not an official entry list",
        "independent_retention": None,
        "rating_chronology": "unknown",
    }
    evidence.write(public / "capture-summary.json", receipt)
    evidence.write(
        public / "encrypted-retention.json",
        {
            "run_id": args.run_id,
            "ciphertext_file": "private-capture.nncapture",
            "sha256": evidence.digest(upload / "private-capture.nncapture"),
            "recipient_sha256": encrypted["header"]["recipient_sha256"],
            "status": "encrypted_producer_artifact_not_independent_timing_proof",
        },
    )
    if retention_error is not None:
        raise retention_error


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=["run", "retain"])
    for key in ("blog", "ski", "work", "reference", "recipient"):
        parser.add_argument("--" + key, type=Path, required=True)
    for key in ("blog-revision", "ski-revision", "run-id", "as-of"):
        parser.add_argument("--" + key, required=True)
    args = parser.parse_args()
    try:
        if args.command == "run":
            run(args)
        else:
            retain(args)
    except Exception as ex:  # noqa: BLE001 -- privacy boundary: never expose raw error text
        # Deliberately no traceback/raw exception text in public Actions logs.
        print(
            json.dumps(
                {
                    "status": "failed",
                    "error_class": type(ex).__name__,
                    "publication_disabled": True,
                }
            )
        )
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
