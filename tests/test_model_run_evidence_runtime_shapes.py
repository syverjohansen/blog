"""Typed real-runtime serialization shapes; constructed fixtures only, no fits."""
import copy
import json
import shutil
import tempfile
import unittest
from pathlib import Path

import test_model_run_evidence as fixture

e = fixture.e


@unittest.skipUnless(shutil.which("Rscript"), "Dedicated evidence CI requires R")
class RuntimeShapeTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # Reuse the constructed-object/RNG parity fixture, never a private real run.
        fixture.ExportTests.setUpClass()
        cls.fixture_root = fixture.ExportTests.root

    @classmethod
    def tearDownClass(cls):
        fixture.ExportTests.tearDownClass()

    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name) / "evidence"
        shutil.copytree(self.fixture_root, self.root)
        self.rawpath = self.root / "events/999999.json"
        self.raw = json.loads(self.rawpath.read_text())
        self.raw["schedule"].update(Country="Fixture", Race=7)
        self.raw["model"]["candidate_features"] = ["prev_points_weighted", "Pelo_pct"]
        for row in self.raw["roster"]:
            row["In_FIS_List"] = "False"
        for row in self.raw["athlete_inputs"].values():
            row["gam_prediction"] = [row["gam_prediction"]]
        self.save()

    def save(self):
        self.rawpath.write_text(json.dumps(self.raw))

    def test_actual_finalizer_accepts_multi_feature_singleton_predictions_and_source_booleans(self):
        m = e.finalize(self.root, "fixture-run")
        event = next(x for x in m["events"] if x["source_event_id"] == "999999")
        self.assertEqual(event["schedule"]["Country"], "Fixture")
        self.assertEqual(event["schedule"]["Race"], 7)
        self.assertEqual(event["model_artifact"]["candidate_features"], ["prev_points_weighted", "Pelo_pct"])
        self.assertTrue(all(r["In_FIS_List"] is False for r in event["roster"]))
        self.assertTrue(all(type(a["inputs"]["gam_prediction"]) in (int, float) for a in event["athletes"]))
        e.stage(self.root / "model-run-evidence.json", Path(self.temp.name) / "public", "fixture-run", allow_synthetic=True)

    def test_malformed_scalar_boolean_or_extra_schedule_key_still_rejects(self):
        for kind in ("scalar", "boolean", "extra_key"):
            with self.subTest(kind=kind):
                raw = copy.deepcopy(self.raw)
                if kind == "scalar":
                    next(iter(raw["athlete_inputs"].values()))["gam_prediction"] = [1, 2]
                elif kind == "boolean":
                    raw["roster"][0]["In_FIS_List"] = "maybe"
                else:
                    raw["schedule"]["UnapprovedField"] = "fixture"
                self.rawpath.write_text(json.dumps(raw))
                with self.assertRaises(e.EvidenceError):
                    e.finalize(self.root, "fixture-run")
                self.assertFalse(json.loads((self.root / "attempt-ledger.json").read_text())["export_ready"])

    def test_fractional_measurements_and_missing_samples_are_typed_without_relaxing_counts(self):
        import jsonschema
        schema = json.loads(Path(e.__file__).with_suffix(".schema.json").read_text())
        sample = {"sample_index": 1, "history_row_index": None, "kind": "gam_fill", "points": 47.25, "weight": .03125, "normalized_weight": .05, "contribution": 2.3625}
        contract = {"$defs": schema["$defs"], "$ref": "#/$defs/weighted_sample"}
        jsonschema.Draft202012Validator(contract).validate(sample)
        sample.update(points=None, weight=None, normalized_weight=None, contribution=None)
        jsonschema.Draft202012Validator(contract).validate(sample)
        sample["sample_index"] = 1.5
        with self.assertRaises(jsonschema.ValidationError):
            jsonschema.Draft202012Validator(contract).validate(sample)

    def test_repeated_failed_retention_reconciliation_preserves_prior_failure_reason(self):
        e.reconcile(self.root, "fixture-run", "failure", error="EvidenceError: export validation failed")
        e.reconcile(self.root, "fixture-run", "failure")
        ledger = json.loads((self.root / "attempt-ledger.json").read_text())
        self.assertEqual(ledger["errors"], ["EvidenceError: export validation failed"])
        self.assertFalse(ledger["export_ready"])

    def test_valid_legacy_110_manifest_remains_readable_without_relabeling(self):
        legacy = copy.deepcopy(fixture.ExportTests.manifest)
        legacy["schema_version"] = "1.1.0"
        for event in legacy["events"]:
            features = event["model_artifact"]["candidate_features"]
            self.assertEqual(len(features), 1)
            event["model_artifact"]["candidate_features"] = features[0]
        legacy["forecast_snapshot_id"] = e.hash_value(legacy["events"])
        e.validate_manifest(legacy, "fixture-run")
        # Current producer format remains strict rather than accepting the old shape.
        current = copy.deepcopy(legacy)
        current["schema_version"] = "1.1.1"
        with self.assertRaises(e.EvidenceError):
            e.validate_manifest(current, "fixture-run")
