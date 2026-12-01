"""Bounded import regressions for the exact public fitted snapshot; no R jobs."""

import copy
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from jsonschema import Draft202012Validator

from pipelines.model_fitted_scenario import APPROVED_COPIES, validate, validate_base

ROOT = Path(__file__).resolve().parents[1]


class FittedImportTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.payload = json.loads(
            (ROOT / "static/models/fitted-explorer.json").read_text()
        )
        cls.schema = json.loads(
            (ROOT / "static/models/schema/fitted-scenarios.schema.json").read_text()
        )
        cls.validator = Draft202012Validator(cls.schema)

    def reject(self, mutate):
        payload = copy.deepcopy(self.payload)
        mutate(payload["scenarios"][0])
        with self.assertRaises((ValueError, KeyError)):
            validate(payload)

    def test_exact_cohort_and_math(self):
        self.validator.validate(self.payload)
        report = validate(self.payload)
        self.assertEqual(report["supported_fitted"], 83)
        self.assertEqual(report["scenario_cells"], 830)
        self.assertFalse(report["scenario_probabilities"])

    def test_closed_schema_rejects_unallowlisted_fields(self):
        payload = copy.deepcopy(self.payload)
        payload["scenarios"][0]["athletes"][0]["unallowlisted"] = "not public evidence"
        self.assertTrue(list(self.validator.iter_errors(payload)))

    def test_never_join_event_by_sport_and_date(self):
        self.reject(lambda s: s["source_binding"].update(event_id="fis:CC:999:final"))

    def test_no_name_based_identity_substitution(self):
        self.reject(
            lambda s: next(a for a in s["athletes"] if not a["supported"]).update(
                id="12178", canonical_id="12178"
            )
        )

    def test_unresolved_row_cannot_get_a_total(self):
        self.reject(
            lambda s: next(a for a in s["athletes"] if not a["supported"]).update(
                base=0
            )
        )

    def test_reference_field_is_never_filtered(self):
        self.reject(lambda s: s["athletes"].pop())

    def test_fitted_does_not_mean_complete_history(self):
        self.reject(lambda s: s["coverage"].update(supported_complete_history=83))

    def test_no_relabeling_as_live_or_original_success(self):
        self.reject(lambda s: s.update(as_of="2026-12-01"))
        self.reject(
            lambda s: s["source_binding"].update(original_hosted_run_status="success")
        )
        self.reject(
            lambda s: s["source_binding"].update(
                independent_retention={"verified": True}
            )
        )

    def test_no_reassigned_model_or_retained_attempt(self):
        self.reject(lambda s: s["source_binding"].update(model_id="sj-individual"))
        self.reject(lambda s: s["source_binding"].update(capture_attempt=2))
        self.reject(
            lambda s: s["source_binding"].update(
                model_version=s["source_binding"]["model_version"] + "-different"
            )
        )
        self.reject(lambda s: s["source_binding"].update(forecast_snapshot_id=""))

    def test_no_probability_or_accuracy_inheritance(self):
        self.reject(
            lambda s: s["controls"].update(what_if_probabilities_available=True)
        )
        self.reject(
            lambda s: s["source_binding"].update(accuracy_metrics={"win_brier": 0.2})
        )
        self.reject(lambda s: s["source_binding"].update(new_random_draws=1))

    def test_denominator_and_sample_contributions_are_real(self):
        self.reject(
            lambda s: s["athletes"][0]["fixed_samples"][0].update(normalized_weight=1)
        )
        self.reject(
            lambda s: s["athletes"][0]["fixed_samples"][0].update(contribution=0)
        )
        self.reject(lambda s: s["athletes"][0].update(weight_denominator=1))

    def test_unknown_base_term_is_not_zero(self):
        athlete = copy.deepcopy(self.payload["scenarios"][0]["athletes"][0])
        athlete["base_components"]["gam_fill"] = None
        with self.assertRaises(ValueError):
            validate_base(athlete)

    def test_actual_fill_counts_and_observed_only_history_weights(self):
        self.reject(lambda s: s["athletes"][0]["coverage"].update(fill_count=0))
        self.reject(
            lambda s: s["athletes"][0]["history"][0].update(
                observed_normalized_weight=1
            )
        )

    def test_gated_addition_and_fixed_sd(self):
        self.reject(lambda s: s["athletes"][0]["targets"][0].update(period_delta=0))
        self.reject(lambda s: s["athletes"][0]["targets"][0].update(simulation_sd=1))

    def test_no_missing_cells_or_mixed_cohort_ranks(self):
        self.reject(lambda s: s["athletes"][0]["targets"].pop())
        self.reject(
            lambda s: s["athletes"][0]["targets"][0].update(
                mean_rank_supported_subset=84
            )
        )

    def test_explicit_fallback_reconciles_without_inventing_samples(self):
        validate_base(
            {
                "base": 10,
                "base_components": {
                    "history": 0,
                    "gam_fill": 0,
                    "gam_variance": 0,
                    "fallback": 10,
                },
                "fixed_samples": [],
            }
        )
        with self.assertRaises(ValueError):
            validate_base(
                {
                    "base": 10,
                    "base_components": {
                        "history": 10,
                        "gam_fill": 0,
                        "gam_variance": 0,
                        "fallback": 0,
                    },
                    "fixed_samples": [],
                }
            )

    def test_even_semantically_identical_new_bytes_need_review(self):
        with tempfile.TemporaryDirectory() as tmp:
            candidate = Path(tmp) / "candidate.json"
            candidate.write_bytes(
                (ROOT / "static/models/fitted-explorer.json").read_bytes() + b"\n"
            )
            result = subprocess.run(
                [
                    sys.executable,
                    str(ROOT / "pipelines/model_fitted_scenario.py"),
                    "check",
                    "--source",
                    str(candidate),
                ],
                check=False,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(result.returncode, 0)
            self.assertIn("Exact reviewed four-file hash mismatch", result.stderr)

    @unittest.skipUnless(
        shutil.which("hugo"), "Hugo is required for native digest-gate execution"
    )
    def test_actual_hugo_gate_rejects_each_changed_public_file(self):
        # One-page fixture executes the production gate verbatim. No theme/history build.
        template = (ROOT / "layouts/models/list.html").read_text()
        gate = template[
            template.index("{{ $fittedBytes :=") : template.index(
                '<main class="mz explorer"'
            )
        ]
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "layouts").mkdir()
            (root / "layouts/index.html").write_text(gate)
            (root / "hugo.toml").write_text('baseURL = "http://localhost/"\n')
            manifest = root / "data/models/fitted-manifest.json"
            manifest.parent.mkdir(parents=True)
            manifest.write_bytes(
                (ROOT / "data/models/fitted-manifest.json").read_bytes()
            )
            for path in APPROVED_COPIES:
                dst = root / path
                dst.parent.mkdir(parents=True, exist_ok=True)
                dst.write_bytes((ROOT / path).read_bytes())
            command = [
                "hugo",
                "--source",
                str(root),
                "--destination",
                str(root / "site"),
                "--noBuildLock",
            ]
            positive = subprocess.run(
                command, check=False, capture_output=True, text=True
            )
            self.assertEqual(positive.returncode, 0, positive.stderr)
            for path in APPROVED_COPIES:
                dst = root / path
                original = dst.read_bytes()
                dst.write_bytes(original + b"\n")
                negative = subprocess.run(
                    command, check=False, capture_output=True, text=True
                )
                self.assertNotEqual(negative.returncode, 0, path)
                self.assertIn("digest mismatch", negative.stdout + negative.stderr)
                dst.write_bytes(original)


if __name__ == "__main__":
    unittest.main()
