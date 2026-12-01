import copy
import json
import unittest
from pathlib import Path

from pipelines.model_zone import ModelZoneError, validate, validate_run_export

ROOT = Path(__file__).resolve().parents[1]


class ModelZoneTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.registry = json.loads((ROOT / "static/models/registry.json").read_text())
        cls.evaluation = json.loads(
            (ROOT / "static/models/evaluation.json").read_text()
        )

    def rejection(self, mutate_registry=None, mutate_evaluation=None):
        registry, evaluation = (
            copy.deepcopy(self.registry),
            copy.deepcopy(self.evaluation),
        )
        if mutate_registry:
            mutate_registry(registry)
        if mutate_evaluation:
            mutate_evaluation(evaluation)
        with self.assertRaises((ModelZoneError, KeyError)):
            validate(registry, evaluation)

    def test_retained_export_is_consistent(self):
        report = validate(self.registry, self.evaluation)
        self.assertEqual(report["routes"], 11)
        self.assertEqual(report["variants"], 37)
        self.assertEqual(report["evaluation_events"], 17)
        self.assertFalse(report["historical_metrics_attached_to_current_models"])

    def test_cannot_attach_diagnostic_by_model_family(self):
        self.rejection(
            mutate_evaluation=lambda e: e["model_binding"].update(
                model_id="xc-individual",
                model_version=self.registry["routes"][0]["model_version"],
            )
        )

    def test_cohort_must_keep_exact_snapshot(self):
        self.rejection(
            mutate_evaluation=lambda e: e["cohorts"][0].update(
                forecast_snapshot_id="same-sport-date"
            )
        )

    def test_forecast_revision_must_match_manifest(self):
        self.rejection(
            mutate_evaluation=lambda e: e["events"][0]["forecast"].update(
                publication_revision="0" * 40
            )
        )

    def test_metric_normalization_is_fixed(self):
        self.rejection(
            mutate_evaluation=lambda e: e["metric_definitions"]["win_brier"].update(
                normalization="sum"
            )
        )
        self.rejection(
            mutate_evaluation=lambda e: e["metric_definitions"]["win_brier"].update(
                is_percentage_accuracy=True
            )
        )
        self.rejection(
            mutate_evaluation=lambda e: e["cohorts"][0]["metrics"]["win_brier"].update(
                value=0.99
            )
        )

    def test_cohort_cannot_drop_unknown_entries(self):
        self.rejection(
            mutate_evaluation=lambda e: e["cohorts"][0]["sample"].update(
                n_unknown_status_entries=0
            )
        )

    def test_no_single_event_bootstrap_interval(self):
        self.rejection(
            mutate_evaluation=lambda e: e["events"][0]["metrics"]["win_brier"].update(
                interval_95={
                    "method": "event_bootstrap_percentile",
                    "lower": 0,
                    "upper": 1,
                }
            )
        )

    def test_event_identity_cannot_be_replaced_by_date(self):
        self.rejection(
            mutate_evaluation=lambda e: e["events"][0].update(
                source_event_key=[["date", "2026-11-29"]]
            )
        )

    def test_unsupported_current_accuracy_flag(self):
        self.rejection(
            mutate_evaluation=lambda e: e.update(is_current_code_evaluation=True)
        )

    def test_variant_version_must_match_route(self):
        self.rejection(
            mutate_registry=lambda r: r["variants"][0].update(
                model_version="unrelated-version"
            )
        )

    def test_unsupported_fitted_weights_are_rejected(self):
        self.rejection(
            mutate_registry=lambda r: r["variants"][0]["fitted"]["coefficients"].update(
                value=[1.0], status="source_verified"
            )
        )

    def test_unknown_is_not_zero(self):
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0]["random_seed"].update(
                value=0
            )
        )

    def test_archive_does_not_inherit_current_implementation(self):
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0].update(
                model_version=r["source_snapshots"]["audited"]["model_version"]
            )
        )

    def test_archive_event_run_and_snapshot_are_one_retained_binding(self):
        for changes in (
            {"event_id": "fis:CC:99999:final", "source_event_id": "99999"},
            {"forecast_snapshot_id": "unrelated"},
            {"run_id": "github-actions:syverjohansen/blog:99999"},
            {"source_namespace": "other"},
        ):
            with self.subTest(changes=changes):
                self.rejection(
                    mutate_registry=lambda r, changes=changes: r["historical_examples"][
                        0
                    ]["binding"].update(changes)
                )
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0]["source_ids"].remove(
                "original-published-men"
            )
        )
        self.rejection(
            mutate_registry=lambda r: next(
                s for s in r["sources"] if s["source_id"] == "original-published-men"
            ).update(sha256="0" * 64)
        )

    def test_outcome_membership_must_support_coverage_and_scores(self):
        for field, ids in (
            ("winner_ids", ["not-in-field"]),
            ("podium_ids", []),
            ("winner_ids", []),
            ("classified_result_ids", []),
            ("unknown_status_ids", []),
        ):
            with self.subTest(field=field):
                self.rejection(
                    mutate_evaluation=lambda e, field=field, ids=ids: e["events"][0][
                        "field_membership"
                    ].update({field: ids})
                )
        for field in self.evaluation["events"][0]["field_membership"]:
            self.rejection(
                mutate_evaluation=lambda e, field=field: e["events"][0][
                    "field_membership"
                ][field].append(e["events"][0]["field_membership"][field][0])
            )
        for count in (
            "n_classified_result_entries",
            "n_matched_entries",
            "n_unforecast_classified_entries",
            "winner_covered_events",
            "podium_covered_events",
        ):
            with self.subTest(count=count):
                self.rejection(
                    mutate_evaluation=lambda e, count=count: e["events"][0][
                        "sample"
                    ].update({count: -1})
                )

    def test_contributions_reconcile_on_same_scale(self):
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0]["athletes"][0][
                "components"
            ][0].update(value=0)
        )
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0]["athletes"][0][
                "components"
            ][0].update(unit="log_odds")
        )

    def test_dangling_source_rejected(self):
        self.rejection(
            mutate_registry=lambda r: r["variants"][0]["source_ids"].append(
                "missing-source"
            )
        )

    def test_history_rows_must_reconcile_to_components(self):
        self.rejection(
            mutate_registry=lambda r: r["historical_examples"][0]["athletes"][0][
                "history"
            ][0].update(base_contribution=0)
        )

    def test_future_run_requires_exact_receipt_not_sport_date(self):
        variant = self.registry["variants"][0]
        run = {
            "schema_version": "nordicnumbers.model-run/v1",
            "run_id": "test-only",
            "forecast_snapshot_id": "test-only",
            "model_id": variant["model_id"],
            "model_version": variant["model_version"],
            "variant_id": variant["variant_id"],
            "event_id": "test-event",
            "roster_sha256": "a" * 64,
            "information_cutoff_at": "2026-12-01T00:00:00Z",
            "artifact_sha256": "b" * 64,
        }
        run["immutable_retention_receipt"] = {
            **run,
            "url": "https://example.org/test-only/receipt",
            "retained_at": "2026-12-01T01:00:00Z",
        }
        self.assertEqual(validate_run_export(run, self.registry), run)
        weakened = copy.deepcopy(self.registry)
        weakened["latest_run_adapter_contract"]["required_binding"] = []
        broken = copy.deepcopy(run)
        broken["run_id"] = None
        broken["immutable_retention_receipt"]["run_id"] = None
        with self.assertRaises(ModelZoneError):
            validate_run_export(broken, weakened)
        for field in ("information_cutoff_at", "retained_at"):
            broken = copy.deepcopy(run)
            if field == "retained_at":
                broken["immutable_retention_receipt"][field] = "not-a-date"
            else:
                broken[field] = "2026-12-01T00:00:00"
                broken["immutable_retention_receipt"][field] = broken[field]
            with self.assertRaises(ModelZoneError):
                validate_run_export(broken, self.registry)
        run["immutable_retention_receipt"]["forecast_snapshot_id"] = "wrong-snapshot"
        with self.assertRaises(ModelZoneError):
            validate_run_export(run, self.registry)


if __name__ == "__main__":
    unittest.main()
