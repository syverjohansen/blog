import copy
import json
import unittest
from pathlib import Path

from pipelines.model_scenario import validate

ROOT = Path(__file__).resolve().parents[1]


class ScenarioImportTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.payload = json.loads((ROOT / "static/models/explorer.json").read_text())

    def reject(self, mutate):
        value = copy.deepcopy(self.payload)
        mutate(value["scenarios"][0])
        with self.assertRaises((ValueError, KeyError)):
            validate(value)

    def test_full_reference_cohort_and_current_lineage(self):
        result = validate(self.payload)
        self.assertEqual(result["athletes"], 84)
        self.assertEqual(result["supported"], 8)
        self.assertFalse(result["probabilities_recomputed"])

    def test_no_dropped_reference_rows(self):
        self.reject(lambda s: s["athletes"].pop())

    def test_no_stale_cached_elevation_as_current(self):
        self.reject(
            lambda s: s["provenance"]["preparation"].update(
                cached_elevation_csv_used=True
            )
        )

    def test_no_historical_probability_relabel(self):
        self.reject(
            lambda s: s["provenance"].update(original_forecast_probabilities_used=True)
        )

    def test_no_invented_sparse_score(self):
        self.reject(
            lambda s: next(a for a in s["athletes"] if not a["supported"]).update(
                base=0
            )
        )

    def test_source_test_gate_required(self):
        self.reject(
            lambda s: next(a for a in s["athletes"] if a["supported"])["targets"][
                0
            ].update(period_delta=10)
        )

    def test_score_rank_cannot_be_full_field_rank(self):
        self.reject(
            lambda s: next(a for a in s["athletes"] if a["supported"])["targets"][
                0
            ].update(mean_rank_supported_subset=84)
        )

    def test_nav_model_zone_follows_games_last(self):
        import tomllib

        menu = tomllib.loads((ROOT / "config.toml").read_text())["params"][
            "addtional_menus"
        ]
        self.assertEqual(
            [entry["title"] for entry in menu][-2:], ["Games", "Model Zone"]
        )


if __name__ == "__main__":
    unittest.main()
