from __future__ import annotations

import unittest
import contextlib
import io
import re
import types
from datetime import datetime, timezone, timedelta
from unittest.mock import patch
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/nordic-numbers-nightly.yml"


class NordicNumbersNightlyWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WORKFLOW.read_text(encoding="utf-8")

    def test_one_schedule_dispatches_all_sport_roots_independently(self) -> None:
        self.assertIn('cron: "15 0 * * *"', self.source)
        self.assertIn("fail-fast: false", self.source)
        for workflow in (
            "alpine-site-data-update.yml",
            "cross-country-site-data-update.yml",
            "biathlon-site-data-update.yml",
            "ski-jumping-schedule-update.yml",
            "nordic-combined-schedule-update.yml",
        ):
            self.assertIn(f"workflow: {workflow}", self.source)
        self.assertIn('gh workflow run "$WORKFLOW"', self.source)
        self.assertIn("datetime.now(timezone.utc).date() - timedelta(days=1)", self.source)
        self.assertIn('-f as_of="$as_of"', self.source)
        self.assertIn("actions: write", self.source)

    def test_delayed_coordinator_keeps_the_previous_utc_day_cutoff(self):
        script = re.search(r"python3 -c '([^']+)'", self.source).group(1)
        for hour, minute in [(0, 15), (7, 31), (23, 59)]:
            class Clock:
                @staticmethod
                def now(zone):
                    return datetime(2026, 11, 29, hour, minute, tzinfo=timezone.utc)
            fake = types.SimpleNamespace(datetime=Clock, timezone=timezone, timedelta=timedelta)
            output = io.StringIO()
            with patch.dict('sys.modules', {'datetime': fake}), contextlib.redirect_stdout(output):
                exec(script, {})
            self.assertEqual(output.getvalue().strip(), '2026-11-28')

    def test_every_sport_root_accepts_the_shared_results_cutoff(self) -> None:
        for name in (
            "alpine-site-data-update.yml",
            "cross-country-site-data-update.yml",
            "biathlon-site-data-update.yml",
            "ski-jumping-schedule-update.yml",
            "nordic-combined-schedule-update.yml",
        ):
            source = (ROOT / ".github/workflows" / name).read_text(encoding="utf-8")
            trigger = source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]
            self.assertIn("as_of:", trigger)

    def test_former_roots_do_not_retain_cross_sport_or_duplicate_schedules(self) -> None:
        for name in (
            "alpine-site-data-update.yml",
            "cross-country-site-data-update.yml",
            "biathlon-site-data-update.yml",
            "ski-jumping-schedule-update.yml",
            "nordic-combined-schedule-update.yml",
        ):
            source = (ROOT / ".github/workflows" / name).read_text(encoding="utf-8")
            trigger = source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]
            self.assertIn("workflow_dispatch:", trigger)
            self.assertNotIn("schedule:", trigger)
            self.assertNotIn("workflow_run:", trigger)

    def test_schedule_stages_forward_cutoff_to_results_stages(self) -> None:
        workflows = ROOT / ".github/workflows"
        for name in (
            "ski-jumping-schedule-update.yml",
            "nordic-combined-schedule-update.yml",
        ):
            source = (workflows / name).read_text(encoding="utf-8")
            self.assertIn('-f as_of="${{ steps.parameters.outputs.as_of }}"', source)

    def test_direct_results_runs_default_to_current_site_date(self) -> None:
        workflows = ROOT / ".github/workflows"
        for name in (
            "alpine-site-data-update.yml",
            "cross-country-site-data-update.yml",
            "biathlon-site-data-update.yml",
            "ski-jumping-results-update.yml",
            "nordic-combined-results-update.yml",
        ):
            source = (workflows / name).read_text(encoding="utf-8")
            self.assertIn("TZ=America/New_York date +%F", source)
            self.assertNotIn("date -u -d 'yesterday' +%F", source)

    def test_startlist_pollers_remain_scheduled_and_publication_enabled(self) -> None:
        for name in (
            "biathlon-predictions.yml",
            "ski-jumping-prediction-shadow.yml",
            "nordic-combined-prediction-shadow.yml",
        ):
            source = (ROOT / ".github/workflows" / name).read_text(encoding="utf-8")
            trigger = source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]
            self.assertIn("schedule:", trigger)
        nordic = (
            ROOT / ".github/workflows/nordic-combined-prediction-shadow.yml"
        ).read_text(encoding="utf-8")
        jumping = (
            ROOT / ".github/workflows/ski-jumping-prediction-shadow.yml"
        ).read_text(encoding="utf-8")
        self.assertIn("github.event_name == 'schedule'", nordic)
        self.assertIn("github.event_name == 'schedule'", jumping)

    def test_each_sport_has_a_guarded_publication_path(self) -> None:
        workflows = ROOT / ".github/workflows"
        alpine_site = (workflows / "alpine-site-data-update.yml").read_text()
        alpine_prediction = (workflows / "alpine-production-shadow.yml").read_text()
        cross_individual = (
            workflows / "cross-country-individual-predictions.yml"
        ).read_text()
        cross_weekend = (
            workflows / "cross-country-weekend-shadow.yml"
        ).read_text()
        biathlon_site = (workflows / "biathlon-site-data-update.yml").read_text()
        biathlon_prediction = (workflows / "biathlon-predictions.yml").read_text()
        jumping_site = (
            workflows / "ski-jumping-site-data-update.yml"
        ).read_text()
        jumping_prediction = (
            workflows / "ski-jumping-prediction-shadow.yml"
        ).read_text()
        nordic_site = (
            workflows / "nordic-combined-site-data-update.yml"
        ).read_text()
        nordic_prediction = (
            workflows / "nordic-combined-prediction-shadow.yml"
        ).read_text()

        self.assertIn("-f publish_predictions=true", alpine_site)
        self.assertIn("Publish validated prediction post", alpine_prediction)
        self.assertIn("pipelines.artifact_publication_retry", cross_individual)
        self.assertIn('--receipt-sha256 "$NORDIC_PUBLICATION_RECEIPT_SHA256"', cross_individual)
        helper=(ROOT/'pipelines/artifact_publication_retry.py').read_text()
        self.assertIn("head+':refs/heads/main'",helper)
        self.assertNotIn("--force",helper)
        self.assertIn("Publish validated weekend predictions", cross_weekend)
        self.assertIn("gh workflow run biathlon-predictions.yml", biathlon_site)
        self.assertIn("Publish validated Biathlon predictions", biathlon_prediction)
        self.assertIn("-f publish_predictions=true", jumping_site)
        self.assertIn("Publish validated ski-jumping predictions", jumping_prediction)
        self.assertIn("-f publish_predictions=true", nordic_site)
        self.assertIn("Publish validated Nordic Combined predictions", nordic_prediction)

    def test_multistage_lifecycles_use_explicit_dispatches(self) -> None:
        workflows = ROOT / ".github/workflows"
        expected = {
            "cross-country-site-data-update.yml": "cross-country-fantasyxc-evidence.yml",
            "ski-jumping-schedule-update.yml": "ski-jumping-results-update.yml",
            "ski-jumping-results-update.yml": "ski-jumping-site-data-update.yml",
            "nordic-combined-schedule-update.yml": "nordic-combined-results-update.yml",
            "nordic-combined-results-update.yml": "nordic-combined-site-data-update.yml",
        }
        for source_name, target_name in expected.items():
            source = (workflows / source_name).read_text(encoding="utf-8")
            if source_name == "ski-jumping-results-update.yml":
                # The results caller selects an argv array so recovery can
                # suppress predictions without changing the normal dispatch.
                block = source.split("      - name: Continue with ski-jumping site publication\n", 1)[1].split("\n      - name:", 1)[0]
                self.assertIn(f"site_args=(workflow run {target_name}", block)
                self.assertEqual(block.count('gh "${site_args[@]}"'), 1)
                self.assertIn("RUN_PREDICTIONS: ${{ toJSON(inputs.run_predictions) }}", block)
                self.assertIn('site_args+=(-f ski_ref=main)', block)
                self.assertIn('-f "as_of=$RESULTS_AS_OF" -f run_predictions=false)', block)
                self.assertNotIn("if: always()", block)
            else:
                self.assertIn(f"gh workflow run {target_name}", source)
            self.assertIn("actions: write", source)
        for name in (
            "cross-country-fantasyxc-evidence.yml",
            "ski-jumping-results-update.yml",
            "ski-jumping-site-data-update.yml",
            "nordic-combined-results-update.yml",
            "nordic-combined-site-data-update.yml",
        ):
            source = (workflows / name).read_text(encoding="utf-8")
            trigger = source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]
            self.assertNotIn("workflow_run:", trigger)


if __name__ == "__main__":
    unittest.main()
