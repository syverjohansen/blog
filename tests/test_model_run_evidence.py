from __future__ import annotations

import copy
import importlib.util
import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

CANDIDATE = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location(
    "evidence", CANDIDATE / "pipelines/model_run_evidence.py"
)
e = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(e)
BASELINE = CANDIDATE / "tests/fixtures/xc_individual_69f5280_functions.R"


@unittest.skipUnless(
    shutil.which("Rscript"), "R evidence fixtures run in dedicated model-evidence CI"
)
class ExportTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp = tempfile.TemporaryDirectory()
        cls.root = Path(cls.temp.name) / "run"
        data = Path(cls.temp.name) / "data"
        data.mkdir()
        for name in [
            "races.csv",
            "men_chrono_elevation.csv",
            "ladies_chrono_elevation.csv",
            "startlist_races_men.csv",
            "startlist_races_ladies.csv",
        ]:
            (data / name).write_text("synthetic_fixture\n")
        (data / "races.csv").write_text(
            "Date,Startlist,Sex,Distance,Technique,MS\n01/21/2026,https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=999999,M,20,F,1\n01/21/2026,https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=888888,M,Sprint,F,0\n01/21/2026,https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=777777,L,20,F,1\n"
        )
        input_blog = Path(cls.temp.name) / "input-blog"
        # Integration fixtures need only the six snapshotted code/workflow inputs;
        # never duplicate a real checkout's .git or historical publication data.
        for name in (
            e.ENTRY,
            e.WORKFLOW,
            "pipelines/model_run_evidence.R",
            "pipelines/model_run_evidence.py",
            "pipelines/model_run_evidence.schema.json",
            "content/post/shared/sport_params.R",
            "content/post/shared/prediction_csv.R",
        ):
            dest = input_blog / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(CANDIDATE / name, dest)
        e.snapshot(
            cls.root,
            input_blog,
            data,
            "fixture-run",
            "a" * 40,
            "b" * 40,
            "c" * 40,
            input_blog / e.WORKFLOW,
            synthetic=True,
            logical_date="2026-01-21",
        )
        cmd = [
            "Rscript",
            str(CANDIDATE / "tests/model_run_evidence_fixture.R"),
            str(BASELINE),
            str(CANDIDATE / e.ENTRY),
            str(cls.root),
            str(CANDIDATE / "pipelines/model_run_evidence.R"),
        ]
        import os

        env = dict(os.environ, NORDIC_MODEL_EVIDENCE_ROOT=str(cls.root))
        subprocess.run(cmd, env=env, check=True, capture_output=True, text=True)
        cls.manifest = e.finalize(cls.root, "fixture-run")

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def test_raw_export_parity_and_reconciliation(self):
        m = e.validate_manifest(self.manifest, "fixture-run")
        self.assertTrue((self.root / "parity.txt").is_file())
        a = m["events"][0]["athletes"]
        self.assertEqual(len(a), 5)
        self.assertTrue(any(x["distribution"]["gam_fill_count"] > 0 for x in a))
        self.assertTrue(any(x["distribution"]["gam_fill_count"] == 0 for x in a))
        self.assertTrue(
            all(
                x["distribution"]["reconciliation"]["status"]
                in ("reconciled", "incomplete")
                for x in a
            )
        )
        self.assertTrue(
            all(
                x["distribution"]["reconciliation"]["residual"] is None
                or abs(x["distribution"]["reconciliation"]["residual"]) < 1e-8
                for x in a
            )
        )
        self.assertEqual(m["independent_retention"]["value"], None)
        for athlete in a:
            dist = athlete["distribution"]
            samples = [x for x in dist["weighted_samples"] if x["kind"] == "history"]
            self.assertEqual(
                [x["points"] for x in samples], [x["points"] for x in dist["history"]]
            )

    def test_missing_independent_receipt_cannot_promote(self):
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(self.manifest, "fixture-run", require_independent=True)

    def test_mismatched_run_rejected(self):
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(self.manifest, "different-run")
        m = copy.deepcopy(self.manifest)
        m["events"][0]["model_artifact"]["run_id"] = "other"
        m["forecast_snapshot_id"] = e.hash_value(m["events"])
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(m, "fixture-run")

    def test_counts_or_components_tamper_rejected(self):
        for field in ["rank_counts", "components"]:
            m = copy.deepcopy(self.manifest)
            a = m["events"][0]["athletes"][0]
            if field == "rank_counts":
                a["rank_counts"]["top_1"] += 1
            else:
                a["distribution"]["components"][0]["value"] += 1
            m["forecast_snapshot_id"] = e.hash_value(m["events"])
            with self.assertRaises(e.EvidenceError):
                e.validate_manifest(m, "fixture-run")

    def test_stage_is_unverified_and_idempotent(self):
        target = Path(self.temp.name) / "public"
        manifest = self.root / "model-run-evidence.json"
        with self.assertRaises(e.EvidenceError):
            e.stage(manifest, target, "fixture-run")
        e.stage(manifest, target, "fixture-run", allow_synthetic=True)
        e.stage(manifest, target, "fixture-run", allow_synthetic=True)
        index = json.loads((target / "index.json").read_text())
        self.assertEqual(len(index["entries"]), 1)
        self.assertEqual(index["entries"][0]["status"], "unverified_producer_export")
        self.assertNotIn("latest", index)
        self.assertNotIn(
            "models/", (target / "fixture-run/model-run-evidence.json").read_text()
        )
        self.assertNotIn(
            "archive_path", (target / "fixture-run/model-run-evidence.json").read_text()
        )

    def test_attempt_ledger_cannot_hide_failed_event(self):
        m = copy.deepcopy(self.manifest)
        m["attempt_ledger"][0]["status"] = "failed_no_event_export"
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(m, "fixture-run")

    def test_source_mutation_and_model_missing_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            model = root / "models/men_Distance_F_Ms.rds"
            original = model.read_bytes()
            model.unlink()
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")
            model.write_bytes(original)
            context = json.loads((root / "context.json").read_text())
            p = root / context["inputs"][0]["archive_path"]
            p.write_bytes(p.read_bytes() + b"\n")
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")


if __name__ == "__main__":
    unittest.main()
