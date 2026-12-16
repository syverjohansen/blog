"""Capture safety/encrypted retention tests; no real model is fitted."""

import base64
import copy
import importlib
import io
import json
import shutil
import subprocess
import tarfile
import tempfile
import unittest
from argparse import Namespace
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
try:
    crypto = importlib.import_module("pipelines.model_capture_crypto")
    capture = importlib.import_module("pipelines.xc_model_capture")
except ImportError:
    crypto = capture = None


@unittest.skipUnless(
    crypto is not None, "Capture encryption dependencies run in dedicated evidence CI"
)
class CaptureSafetyTests(unittest.TestCase):
    def setUp(self):
        from cryptography.hazmat.primitives import serialization
        from cryptography.hazmat.primitives.asymmetric import rsa

        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        key = rsa.generate_private_key(public_exponent=65537, key_size=3072)
        self.private = self.root / "private.pem"
        self.public = self.root / "public.pem"
        self.private.write_bytes(
            key.private_bytes(
                serialization.Encoding.PEM,
                serialization.PrivateFormat.PKCS8,
                serialization.NoEncryption(),
            )
        )
        self.public.write_bytes(
            key.public_key().public_bytes(
                serialization.Encoding.PEM,
                serialization.PublicFormat.SubjectPublicKeyInfo,
            )
        )

    def test_authenticated_roundtrip_and_wrong_header_cipher_recipient(self):
        from cryptography.exceptions import InvalidTag

        data = b"SYNTHETIC PRIVATE MODEL INPUT LOG"
        envelope = crypto.seal(data, self.public, "fixture-capture")
        self.assertEqual(data, crypto.unseal(envelope, self.private))
        bad = copy.deepcopy(envelope)
        bad["header"]["run_id"] = "wrong-run"
        with self.assertRaises(InvalidTag):
            crypto.unseal(bad, self.private)
        bad = copy.deepcopy(envelope)
        cipher = bytearray(base64.b64decode(bad["ciphertext"]))
        cipher[0] ^= 1
        bad["ciphertext"] = base64.b64encode(cipher).decode()
        with self.assertRaises(InvalidTag):
            crypto.unseal(bad, self.private)
        with self.assertRaises((ValueError, TypeError)):
            crypto.recipient(self.private)

    def test_actual_failure_retention_upload_contains_only_cipher_and_whitelist(self):
        work = self.root / "work"
        private = work / "private"
        private.mkdir(parents=True)
        marker = b"SYNTHETIC_PRIVATE_RDS_AND_ROW_VALUES_DO_NOT_UPLOAD"
        (private / "model.rds").write_bytes(marker)
        (private / "calculation.log").write_bytes(marker)
        capture.retain(
            Namespace(work=work, recipient=self.public, run_id="fixture-capture")
        )
        upload = work / "upload"
        for path in upload.rglob("*"):
            if path.is_file():
                self.assertNotIn(marker, path.read_bytes())
                self.assertNotIn("PRIVATE KEY", path.read_text())
        envelope = json.loads((upload / "private-capture.nncapture").read_text())
        decrypted = crypto.unseal(envelope, self.private)
        with tarfile.open(fileobj=io.BytesIO(decrypted), mode="r:gz") as archive:
            self.assertEqual(archive.extractfile("private/model.rds").read(), marker)
            self.assertEqual(
                archive.extractfile("private/calculation.log").read(), marker
            )
            ledger = json.load(
                archive.extractfile("private/evidence/attempt-ledger.json")
            )
            self.assertFalse(ledger["export_ready"])
        summary = json.loads((upload / "public/capture-summary.json").read_text())
        self.assertEqual(summary["status"], "failed_unverified_capture")
        self.assertTrue(summary["publication_disabled"])
        self.assertIsNone(summary["independent_retention"])

    def test_actual_stage_failure_still_encrypts_raw_and_records_failed_readiness(self):
        work = self.root / "stage-failure"
        private = work / "private"
        root = private / "evidence"
        root.mkdir(parents=True)
        marker = b"SYNTHETIC_PRIVATE_STAGE_FAILURE_RDS_LOG"
        (private / "model.rds").write_bytes(marker)
        (private / "calculation.log").write_bytes(marker)
        (private / "success.json").write_text("{}")
        (root / "model-run-evidence.json").write_text("{}")
        # Actual validator/stage, not a double: calculation success is insufficient.
        with self.assertRaises(capture.evidence.EvidenceError):
            capture.retain(
                Namespace(work=work, recipient=self.public, run_id="fixture-stage")
            )
        upload = work / "upload"
        envelope = json.loads((upload / "private-capture.nncapture").read_text())
        with tarfile.open(
            fileobj=io.BytesIO(crypto.unseal(envelope, self.private)), mode="r:gz"
        ) as archive:
            self.assertEqual(archive.extractfile("private/model.rds").read(), marker)
            self.assertEqual(archive.extractfile("private/calculation.log").read(), marker)
            ledger = json.load(
                archive.extractfile("private/evidence/attempt-ledger.json")
            )
            self.assertFalse(ledger["export_ready"])
            self.assertEqual(ledger["state"], "failed")
            failure = json.load(archive.extractfile("private/retention-failure.json"))
            self.assertEqual(failure["phase"], "public_stage")
        # Even a secondary reconciliation error must not skip raw encryption.
        with (
            mock.patch.object(
                capture.evidence,
                "reconcile",
                side_effect=OSError("synthetic private failure"),
            ),
            self.assertRaises(capture.evidence.EvidenceError),
        ):
            capture.retain(
                Namespace(work=work, recipient=self.public, run_id="fixture-stage")
            )
        envelope = json.loads((upload / "private-capture.nncapture").read_text())
        with tarfile.open(
            fileobj=io.BytesIO(crypto.unseal(envelope, self.private)), mode="r:gz"
        ) as archive:
            self.assertEqual(archive.extractfile("private/model.rds").read(), marker)
        summary = json.loads((upload / "public/capture-summary.json").read_text())
        self.assertEqual(summary["status"], "failed_unverified_capture")
        self.assertFalse((upload / "public/run-evidence").exists())
        for path in upload.rglob("*"):
            if path.is_file():
                self.assertNotIn(marker, path.read_bytes())
                self.assertNotIn(b"PRIVATE KEY", path.read_bytes())

    def test_missing_recipient_fails_before_source_IO_and_never_uploads_plaintext(self):
        args = Namespace(recipient=self.root / "missing.pem", work=self.root / "work")
        with (
            mock.patch.object(
                capture.subprocess,
                "check_output",
                side_effect=AssertionError("must not acquire source"),
            ),
            self.assertRaises(FileNotFoundError),
        ):
            capture.prepare(args)
        with self.assertRaises(FileNotFoundError):
            capture.retain(args)
        self.assertFalse((args.work / "upload").exists())

    def test_full_reference_ledger_retains84_withholds340_and_rejects_name_remap(self):
        ids = [340] + list(range(1000, 1083))
        reference = {"rows": [["Fixture", i, "Fixture", 0] for i in ids]}
        path = self.root / "reference.json"
        path.write_text(json.dumps(reference))
        scenario = {
            "athletes": [
                {
                    "reference_id": str(i),
                    "canonical_id": None if i == 340 else str(i),
                    "identity_binding": {"method": "accepted_canonical_id"},
                }
                for i in ids
            ]
        }
        with mock.patch.object(
            capture, "REFERENCE_SHA256", capture.evidence.digest(path)
        ):
            ledger, roster = capture.reference_ledger(path, scenario, [])
            self.assertEqual(len(ledger), 84)
            self.assertEqual(len(roster), 83)
            self.assertIsNone(ledger[0]["canonical_id"])
            self.assertIsNone(ledger[0]["distribution"])
            self.assertTrue(all(r["In_FIS_List"] == "False" for r in roster))
            scenario["athletes"][0]["canonical_id"] = "12178"
            with self.assertRaises(capture.evidence.EvidenceError):
                capture.reference_ledger(path, scenario, [])

    def test_capture_invoked_workflow_and_runner_inputs_bound_to_actual_receipt(self):
        blog = self.root / "blog"
        data = self.root / "data"
        data.mkdir()
        required = [
            capture.evidence.ENTRY,
            capture.evidence.WORKFLOW,
            "pipelines/model_run_evidence.R",
            "pipelines/model_run_evidence.py",
            "pipelines/model_run_evidence.schema.json",
            "content/post/shared/sport_params.R",
            "content/post/shared/prediction_csv.R",
            "pipelines/xc_model_capture.py",
            "pipelines/model_capture_crypto.py",
            ".github/model-capture-recipient.pem",
            ".github/workflows/xc-model-capture.yml",
        ]
        for name in required:
            dest = blog / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT / name, dest)
        for name in [
            "men_chrono_elevation.csv",
            "ladies_chrono_elevation.csv",
            "startlist_races_men.csv",
            "startlist_races_ladies.csv",
        ]:
            (data / name).write_text("fixture\n")
        (data / "races.csv").write_text(
            "Date,Startlist,Sex,Distance,Technique,MS\n2026-12-13,https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=52101,M,5,F,1\n"
        )
        workflow = ".github/workflows/xc-model-capture.yml"

        def blob(command, **_):
            return (blog / command[-1].split(":", 1)[1]).read_bytes()

        with mock.patch.object(
            capture.evidence.subprocess, "check_output", side_effect=blob
        ):
            capture.evidence.snapshot(
                self.root / "bound",
                blog,
                data,
                "capture-binding",
                "a" * 40,
                "b" * 40,
                "a" * 40,
                blog / workflow,
                logical_date="2026-12-13",
                workflow_path=workflow,
            )
        context = json.loads((self.root / "bound/context.json").read_text())
        self.assertEqual(context["workflow_path"], workflow)
        names = {x["logical_name"] for x in context["inputs"]}
        self.assertIn("invoked_workflow/" + workflow, names)
        self.assertIn("code/pipelines/xc_model_capture.py", names)
        self.assertIn("code/content/post/shared/prediction_csv.R", names)
        self.assertNotIn("invoked_workflow/" + capture.evidence.WORKFLOW, names)
        with mock.patch.object(
            capture.evidence.subprocess, "check_output", return_value=b"wrong workflow"
        ), self.assertRaises(capture.evidence.EvidenceError):
            capture.evidence.snapshot(
                self.root / "wrong",
                blog,
                data,
                "capture-wrong",
                "a" * 40,
                "b" * 40,
                "a" * 40,
                blog / workflow,
                logical_date="2026-12-13",
                workflow_path=workflow,
            )
        self.assertFalse(
            json.loads((self.root / "wrong/attempt-ledger.json").read_text())[
                "export_ready"
            ]
        )

    def test_capture_workflow_read_only_no_publish_and_explicit_upload_boundary(self):
        import yaml

        path = ROOT / ".github/workflows/xc-model-capture.yml"
        text = path.read_text()
        w = yaml.safe_load(text)
        self.assertEqual(w["permissions"], {"contents": "read"})
        self.assertEqual(w["jobs"]["capture-only"]["timeout-minutes"], 20)
        self.assertEqual(
            w["concurrency"]["group"], "cross-country-individual-predictions"
        )
        for forbidden in (
            "git push",
            "gh workflow run",
            "deploy.sh",
            "write_post",
            "send_email",
            "BLOG_AUTOMATION_TOKEN",
        ):
            self.assertNotIn(forbidden, text)
        steps = w["jobs"]["capture-only"]["steps"]
        uploads = [s for s in steps if "upload-artifact" in s.get("uses", "")]
        self.assertEqual(len(uploads), 2)
        for step in uploads:
            self.assertEqual(step["if"], "always()")
            self.assertIn("/upload/", step["with"]["path"])
            self.assertNotIn("/private", step["with"]["path"])
        checkout = next(
            s
            for s in steps
            if s.get("name") == "Check out exact reviewed workflow and code"
        )
        self.assertEqual(checkout["with"]["ref"], "${{ github.workflow_sha }}")
        self.assertFalse(checkout["with"]["persist-credentials"])
        self.assertNotIn(
            "PRIVATE KEY", (ROOT / ".github/model-capture-recipient.pem").read_text()
        )
        crypto.recipient(ROOT / ".github/model-capture-recipient.pem")

    @unittest.skipUnless(shutil.which("Rscript"), "Rscript required")
    def test_real_training_control_loop_default_two_and_capture_one_no_fits(self):
        script = """a<-commandArgs(TRUE);expressions<-parse(a[1]);outer<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('if'))&&identical(x[[2]],as.name('PROCESS_INDIVIDUAL')),expressions);block<-tail(outer,1)[[1]][[3]];loops<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('for'))&&identical(x[[2]],as.name('race_type_key')),as.list(block));stopifnot(length(loops)==1);for(flag in c(FALSE,TRUE)){e<-new.env();e$CAPTURE_ONLY<-flag;e$today_race_types<-'Distance_F_Ms';e$men_individual<-data.frame(ID=1);e$ladies_individual<-data.frame(ID=integer());e$men_chrono<-e$ladies_chrono<-NULL;e$men_models<-e$ladies_models<-list();eval(quote({calls<-character();train_points_gam<-function(data,type,sex){calls<<-c(calls,sex);list(synthetic=TRUE)}}),e);eval(loops[[1]],e);stopifnot(identical(e$calls,if(flag)'men' else c('men','ladies')))}"""
        result = subprocess.run(
            [
                "Rscript",
                "-e",
                script,
                str(ROOT / "content/post/cross-country/drafts/race-picks-simulation.R"),
            ],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_single_fit_child_limits_and_no_model_output_to_stdout(self):
        import inspect

        source = inspect.getsource(capture.run)
        self.assertIn("stdout=log", source)
        self.assertIn("stderr=subprocess.STDOUT", source)
        self.assertIn("timeout=900", source)
        self.assertIn("preexec_fn=limit_child", source)
        source = (
            ROOT / "content/post/cross-country/drafts/race-picks-simulation.R"
        ).read_text()
        self.assertIn("env_loaded <- if (CAPTURE_ONLY) FALSE else load_env()", source)
        self.assertIn(
            "if (!CAPTURE_ONLY && file.exists(path.expand(logging_utils_path)))", source
        )
        self.assertIn("N_SIMULATIONS <- 1000", source)
