"""Review counterexamples plus bounded failure, privacy and semantic regressions."""

import copy
import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import test_model_run_evidence as fixture

e = fixture.e


@unittest.skipUnless(
    shutil.which("Rscript"), "R evidence fixtures run in dedicated model-evidence CI"
)
class IntegrityReviewTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        fixture.ExportTests.setUpClass.__func__(cls)

    @classmethod
    def tearDownClass(cls):
        fixture.ExportTests.tearDownClass.__func__(cls)

    def rejected(self, mutate):
        m = copy.deepcopy(self.manifest)
        mutate(m)
        m["forecast_snapshot_id"] = e.hash_value(m["events"])
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(m, "fixture-run")

    def test_corrupt_plan_receipt_keeps_known_attempts(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            (root / "initial-schedule.csv").write_text("corrupted\n")
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")
            ledger = json.loads((root / "attempt-ledger.json").read_text())
            self.assertEqual(len(ledger["attempts"]), 3)
            self.assertEqual(ledger["plan_scope"], "unverified_recovered_plan")
            self.assertFalse(ledger["export_ready"])

    def test_workflow_early_bootstrap_and_checkout_failure(self):
        import os
        import textwrap

        workflow = (fixture.CANDIDATE / e.WORKFLOW).read_text()
        self.assertLess(
            workflow.index("Initialize durable eligible-attempt plan"),
            workflow.index("Detect today's individual events"),
        )
        bootstrap = textwrap.dedent(
            workflow.split("python3 - <<'PYBOOT'\n", 1)[1].split("          PYBOOT", 1)[
                0
            ]
        )
        fallback = textwrap.dedent(
            workflow.split("python3 - <<'PYFAIL'\n", 1)[1].split("          PYFAIL", 1)[
                0
            ]
        )
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            data = Path(tmp) / "data"
            data.mkdir()
            shutil.copyfile(self.root / "initial-schedule.csv", data / "races.csv")
            env = dict(
                os.environ,
                NORDIC_MODEL_EVIDENCE_ROOT=str(root),
                NORDIC_SKI_DATA_ROOT=str(data),
                LOGICAL_DATE="2026-01-21",
                MODEL_EVIDENCE_RUN_ID="bootstrap-fixture",
            )
            subprocess.run(
                ["python3", "-c", bootstrap], env=env, check=True, capture_output=True
            )
            initial = json.loads((root / "attempt-ledger.json").read_text())
            self.assertEqual(len(initial["attempts"]), 3)
            self.assertTrue(all(x["status"] == "planned" for x in initial["attempts"]))
            subprocess.run(
                ["python3", "-c", fallback], env=env, check=True, capture_output=True
            )
            failed = json.loads((root / "attempt-ledger.json").read_text())
            self.assertFalse(failed["export_ready"])
            self.assertTrue(
                all(x["status"] == "failed_no_event_export" for x in failed["attempts"])
            )
            self.assertTrue((root / "artifact-index.json").exists())
            # No-race dates remain healthy no-ops, not fictitious failures.
            other = Path(tmp) / "no-race"
            env.update(NORDIC_MODEL_EVIDENCE_ROOT=str(other), LOGICAL_DATE="2026-01-22")
            subprocess.run(
                ["python3", "-c", bootstrap], env=env, check=True, capture_output=True
            )
            self.assertEqual(
                json.loads((other / "attempt-ledger.json").read_text())["state"],
                "no_eligible_events",
            )

    def test_review_stage_rejection_has_no_output_mutation(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "public"
            source = self.root / "model-run-evidence.json"
            e.stage(source, out, "fixture-run", True)
            before = {
                str(p.relative_to(out)): p.read_bytes()
                for p in out.rglob("*")
                if p.is_file()
            }
            m = copy.deepcopy(self.manifest)
            m["generated_at"]["value"] = "2026-02-02T00:00:00+00:00"
            changed = Path(tmp) / "changed.json"
            e.write(changed, m)
            with self.assertRaises(e.EvidenceError):
                e.stage(changed, out, "fixture-run", True)
            self.assertEqual(
                before,
                {
                    str(p.relative_to(out)): p.read_bytes()
                    for p in out.rglob("*")
                    if p.is_file()
                },
            )
            for rid in (".", ".."):
                with self.assertRaises(e.EvidenceError):
                    e.stage(source, out, rid, True)

    def test_review_rds_replacement_rejected_and_ledger_durable(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            (root / "models/men_Distance_F_Ms.rds").write_bytes(b"not an RDS model\n")
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")
            ledger = json.loads((root / "attempt-ledger.json").read_text())
            self.assertEqual(len(ledger["attempts"]), 3)
            self.assertFalse(ledger["export_ready"])
            self.assertTrue((root / "artifact-index.json").exists())

    def test_review_missing_malformed_status_and_r_failure(self):
        for mode in ("missing", "malformed", "r_nonzero"):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp) / "run"
                shutil.copytree(self.root, root)
                if mode == "missing":
                    (root / "capture-status.json").unlink()
                elif mode == "malformed":
                    (root / "capture-status.json").write_text("not JSON")
                else:
                    result = subprocess.run(
                        ["Rscript", "-e", "quit(status=7)"],
                        capture_output=True,
                        check=False,
                    )
                    self.assertEqual(result.returncode, 7)
                    (root / "events/888888.json").unlink()
                    e.reconcile(root, "fixture-run", "failure")
                if mode != "r_nonzero":
                    with self.assertRaises(e.EvidenceError):
                        e.finalize(root, "fixture-run")
                ledger = json.loads((root / "attempt-ledger.json").read_text())
                self.assertEqual(
                    {x["event_id"] for x in ledger["attempts"]},
                    {
                        "fis:CC:999999:final",
                        "fis:CC:888888:final",
                        "fis:CC:777777:final",
                    },
                )
                self.assertFalse(ledger["export_ready"])
                self.assertTrue((root / "artifact-index.json").exists())
                self.assertEqual(
                    next(
                        x
                        for x in ledger["attempts"]
                        if x["source_event_id"] == "999999"
                    )["status"],
                    "captured",
                )

    def test_review_early_snapshot_failure_keeps_plan(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            data = Path(tmp) / "data"
            data.mkdir()
            shutil.copyfile(self.root / "initial-schedule.csv", data / "races.csv")
            with self.assertRaises(e.EvidenceError):
                e.snapshot(
                    root,
                    Path(tmp) / "missing-code",
                    data,
                    "early-failure",
                    "a" * 40,
                    "b" * 40,
                    "c" * 40,
                    Path(tmp) / "missing-workflow",
                    True,
                    "2026-01-21",
                )
            ledger = json.loads((root / "attempt-ledger.json").read_text())
            self.assertEqual(len(ledger["attempts"]), 3)
            self.assertFalse(ledger["export_ready"])
            self.assertTrue((root / "artifact-index.json").exists())

    def test_review_public_path_rejections(self):
        for path in (
            "/tmp/private/model.rds",
            "/Library/Frameworks/R.framework/lib.dylib",
            "/opt/lib/blas.so",
            r"C:\private\model.rds",
            r"\\server\private\model.rds",
        ):
            with self.subTest(path=path):
                self.rejected(lambda m, path=path: m.update(private_path=path))
                self.rejected(
                    lambda m, path=path: m["environment"]["BLAS"].update(
                        library_name=path
                    )
                )
        self.assertNotIn("/Library/", json.dumps(self.manifest))

    def test_review_real_failed_event_deletion_rejected(self):
        m = copy.deepcopy(self.manifest)
        self.assertTrue(
            any(x["status"] == "failed_no_event_export" for x in m["attempt_ledger"])
        )
        m["attempt_ledger"] = [
            x for x in m["attempt_ledger"] if x["status"] == "captured"
        ]
        m["coverage_status"] = "complete"
        m["attempt_ledger_sha256"] = e.hash_value(m["attempt_ledger"])
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(m, "fixture-run")
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "public"
            e.stage(self.root / "model-run-evidence.json", out, "fixture-run", True)
            item = json.loads((out / "index.json").read_text())["entries"][0]
            self.assertEqual(len(item["event_ids"]), 3)
            self.assertEqual(len(item["captured_event_ids"]), 2)
            self.assertEqual(item["coverage_status"], "incomplete_attempts")

    def test_review_selection_sd_and_tolerance(self):
        mutations = [
            lambda m: m["events"][0]["model_artifact"]["selection_rows"][0].update(
                points=-12345
            ),
            lambda m: m["events"][0]["athletes"][0]["distribution"].update(
                simulation_sd=999999
            ),
            lambda m: (
                m["events"][0]["athletes"][0]["distribution"]["components"][0].update(
                    value=999999
                ),
                m["events"][0]["athletes"][0]["distribution"]["reconciliation"].update(
                    tolerance=999999999
                ),
            ),
        ]
        for i, change in enumerate(mutations):
            with self.subTest(case=i):
                self.rejected(change)

    def test_review_weight_n_threshold_type_semantics(self):
        mutations = [
            lambda m: m["events"][0]["athletes"][0]["distribution"]["weighted_samples"][
                0
            ].update(contribution=999),
            lambda m: m["events"][0]["athletes"][0]["distribution"].update(raw_sd=999),
            lambda m: m["events"][0]["athletes"][0].update(simulations=54),
            lambda m: m["events"][0]["athletes"][0]["rank_counts"].update(top_30=True),
            lambda m: m["events"][0]["athletes"][0]["probabilities"].update(top_30=0),
            lambda m: m["events"][0]["athletes"][0]["distribution"]["components"][
                0
            ].update(key="fake_component"),
            lambda m: m["events"][0]["model_artifact"].update(
                private_path="/private/tmp/model.rds"
            ),
            lambda m: m["events"][0].update(variant_id="xc-individual:sprint-c"),
        ]
        for i, change in enumerate(mutations):
            with self.subTest(case=i):
                self.rejected(change)

    def test_bounded_sprint_altitude_period_variance_fallback_partial(self):
        self.assertEqual(len(self.manifest["events"]), 2)
        self.assertEqual(
            {tuple(x["simulation"]["thresholds"]) for x in self.manifest["events"]},
            {(1, 3, 5, 10, 30), (1, 3, 6, 12, 30)},
        )
        a = self.manifest["events"][0]["athletes"]
        self.assertTrue(any(x["distribution"]["gam_variance_count"] > 0 for x in a))
        self.assertTrue(
            any(
                x["distribution"]["component_status"] == "incomplete_fallback"
                for x in a
            )
        )
        self.assertTrue(
            any(
                next(
                    c["value"]
                    for c in x["distribution"]["components"]
                    if c["key"] == "altitude"
                )
                > 0
                for x in a
            )
        )
        self.assertTrue(
            any(
                next(
                    c["value"]
                    for c in x["distribution"]["components"]
                    if c["key"] == "period"
                )
                > 0
                for x in a
            )
        )
        self.assertEqual(
            self.manifest["events"][0]["coverage"]["excluded_athlete_ids"], [106]
        )


if __name__ == "__main__":
    unittest.main()
