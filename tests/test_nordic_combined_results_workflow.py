from __future__ import annotations

import csv
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/nordic-combined-results-update.yml"


class NordicCombinedResultsWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def test_is_explicitly_dispatched_and_has_manual_recovery(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertNotIn("workflow_run:", self.text)
        self.assertIn("gh workflow run nordic-combined-site-data-update.yml", self.text)
        self.assertIn("actions: write", self.text)

    def test_checkout_is_bounded_to_nordic_combined(self) -> None:
        self.assertIn("/elo/python/nordic-combined/polars/", self.text)
        self.assertNotIn("/elo/python/alpine/", self.text)
        fixture_path = "/elo/python/skijump/polars/tests/fixtures/"
        self.assertIn(fixture_path, self.text)
        shared_paths = [line.strip() for line in self.text.splitlines() if "/elo/python/skijump/" in line]
        self.assertEqual(shared_paths, [fixture_path])

    def test_shared_registry_checkout_includes_only_two_pure_dependencies(self):
        shared = [line.strip() for line in self.text.splitlines()
                  if "/elo/python/ski/" in line]
        self.assertEqual(shared, [
            "/elo/python/ski/polars/cross_country_athlete_registry.py",
            "/elo/python/ski/polars/cross_country_prediction_sources.py",
        ])
        self.assertNotIn("/elo/python/ski/polars/excel365/", self.text)

    def test_acquisition_precedes_batch_and_publication(self) -> None:
        positions = [self.text.index(command) for command in (
            "nordic_combined_results_gap.py", "nordic_combined_results_acquire.py",
            "python control/pipelines/nordic_combined_results_batch.py", "git -C external/ski add")]
        self.assertEqual(positions, sorted(positions))
        self.assertIn("--fail-on-unresolved", self.text)
        self.assertIn("if: always()", self.text)
        self.assertIn("retention-days: 30", self.text)

    def test_no_gap_run_succeeds_and_mutation_is_conditional(self) -> None:
        marker = "if: steps.gap.outputs.count != '0'"
        for name in ("Acquire missing FIS results", "Replay and apply supported events chronologically",
                     "Validate and publish accepted Nordic-combined results"):
            block = self.text.split("      - name: " + name, 1)[1].split("      - name:", 1)[0]
            self.assertIn(marker, block, name)
        # A no-gap site refresh is allowed; it is not a canonical history mutation.
        projection = self.text.split("      - name: Continue with Nordic Combined site publication", 1)[1].split("      - name:", 1)[0]
        self.assertNotIn("if: always()", projection)
        self.assertNotIn("--fail-on-gaps", self.text)

    def test_only_atomic_histories_and_receipt_are_staged(self) -> None:
        staged = self.text.split("git -C external/ski add", 1)[1].split(
            "if ! git", 1
        )[0]
        for name in (
            "men_chrono.csv", "ladies_chrono.csv", "men_team_chrono.csv",
            "team_sprint_chrono.csv", "mixed_team_chrono.csv",
        ):
            self.assertIn(name, staged)
        self.assertIn("results_promotion_receipts", staged)
        self.assertNotIn("excel365/races.csv", staged)
        self.assertNotIn("static/", staged)

    def test_no_site_publication_or_season_close_is_claimed(self) -> None:
        self.assertNotIn("hugo", self.text.casefold())
        self.assertNotIn("season_close", self.text)


if __name__ == "__main__":
    unittest.main()
