from __future__ import annotations

import unittest
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/biathlon-site-data-update.yml"


class BiathlonSiteDataWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def test_is_dispatched_nightly_and_has_manual_recovery(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertNotIn("workflow_run:", self.text)
        self.assertNotIn("schedule:", self.text.split("on:\n", 1)[1].split("\npermissions:", 1)[0])
        coordinator = (
            ROOT / ".github/workflows/nordic-numbers-nightly.yml"
        ).read_text(encoding="utf-8")
        self.assertIn("workflow: biathlon-site-data-update.yml", coordinator)

    def test_site_validation_continues_to_guarded_prediction_publication(self) -> None:
        trigger = self.text.index("gh workflow run biathlon-predictions.yml")
        publication = self.text.index("name: Publish validated biathlon site artifacts")
        self.assertLess(publication, trigger)
        self.assertIn("run_predictions:", self.text)
        self.assertIn("if: inputs.run_predictions == true", self.text)
        dispatch = self.text[trigger:].split("- name:", 1)[0]
        self.assertNotIn("ski_ref", dispatch)

    def test_checkout_is_pinned_and_bounded_to_required_histories(self) -> None:
        self.assertIn("repos/syverjohansen/ski/commits/$SKI_REF", self.text)
        self.assertIn("ref: ${{ steps.ski.outputs.sha }}", self.text)
        for path in (
            "/elo/python/biathlon/polars/relay/excel365/",
            "/ranks/biathlon/excel365/men_scrape_update.csv",
            "/ranks/biathlon/excel365/ladies_scrape_update.csv",
            "/elo/python/biathlon/polars/*.py",
            "/elo/python/biathlon/polars/excel365/",
        ):
            self.assertIn(path, self.text)
        self.assertNotIn("/elo/python/alpine/", self.text)
        self.assertNotIn("/elo/python/ski/polars/", self.text)

    def test_results_are_acquired_before_resolving_and_publishing_site_season(self) -> None:
        acquisition = self.text.index("python biathlon_results_update.py")
        publication = self.text.index("name: Publish validated accepted biathlon data")
        season = self.text.index("name: Resolve accepted history and schedule seasons")
        self.assertLess(acquisition, publication)
        self.assertLess(publication, season)
        self.assertIn("--allow-network --apply", self.text)
        self.assertIn("SKI_SHA: ${{ steps.publish_ski.outputs.sha }}", self.text)

    def test_may_first_close_is_guarded_and_evidence_is_retained(self) -> None:
        close = self.text.index("name: Verify guarded Biathlon season close")
        generation = self.text.index("python3 -m pipelines.biathlon_site_data")
        self.assertLess(close, generation)
        self.assertIn("Resolve accepted history and schedule seasons", self.text)
        self.assertIn('echo "schedule_season=$schedule_season"', self.text)
        self.assertIn('[[ "$SEASON" != "$SCHEDULE_SEASON"', self.text)
        self.assertIn("accepted schedule is for active season", self.text)
        self.assertIn('close_date="$SEASON-05-01"', self.text)
        self.assertIn("python3 \"$root/biathlon_season_close.py\"", self.text)
        self.assertIn("biathlon-season-close-${{ github.run_id }}", self.text)

    def test_generation_is_isolated_then_validated(self) -> None:
        generation = self.text.index("python3 -m pipelines.biathlon_site_data")
        contract = self.text.index("name: Validate candidate contract")
        materialization = self.text.index("name: Materialize candidate into owned site root")
        tests = self.text.index("python3 -m unittest discover")
        render = self.text.index("python3 -m pipelines.sport_site_smoke")
        publication = self.text.index("pipelines.biathlon_publication_retry publish", self.text.index("name: Publish validated biathlon site artifacts"))
        self.assertLess(generation, contract)
        self.assertLess(contract, materialization)
        self.assertLess(materialization, tests)
        self.assertLess(tests, render)
        self.assertLess(render, publication)
        self.assertIn("$RUNNER_TEMP/biathlon-site-candidate", self.text)
        self.assertIn("--sport biathlon", self.text)

    def test_current_season_is_regenerated_without_deleting_history(self) -> None:
        self.assertIn('rm -rf "$artifact_root/M/$SEASON"', self.text)
        self.assertIn('"$artifact_root/L/$SEASON"', self.text)
        self.assertNotIn('rsync --delete', self.text)
        self.assertIn('rsync -a "$CANDIDATE_ROOT/" "$artifact_root/"', self.text)

    def test_publication_is_strictly_bounded_to_owned_root(self) -> None:
        helper = (ROOT / "pipelines/biathlon_publication_retry.py").read_text()
        self.assertIn('SITE = \'static/python/biathlon/excel365/\'', helper)
        self.assertIn('GIT_INDEX_FILE', helper)
        self.assertIn('commit-tree', helper)
        self.assertNotIn("git add .", self.text)
        self.assertNotIn("git pull --rebase", self.text)
        self.assertNotIn("git push origin HEAD:main", self.text)

    def test_publication_seals_original_validation_and_retains_evidence(self) -> None:
        self.assertIn('BIO_RESULTS_PUBLICATION_SHA256', self.text)
        self.assertIn('BIO_SITE_PUBLICATION_SHA256', self.text)
        acquisition = self.text.index('--allow-network --apply')
        seal = self.text.index('biathlon_publication_retry.py" seal')
        publish = self.text.index('biathlon_publication_retry.py" publish')
        self.assertEqual(1, self.text.count('python biathlon_results_update.py'))
        self.assertLess(acquisition, seal)
        self.assertLess(seal, publish)
        contract = self.text.index('name: Validate candidate contract')
        site_seal = self.text.index('pipelines.biathlon_publication_retry seal')
        materialize = self.text.index('name: Materialize candidate')
        self.assertLess(contract, site_seal)
        self.assertLess(site_seal, materialize)
        self.assertIn('if: always()', self.text)
        self.assertIn('actions/upload-artifact@v4', self.text)
        self.assertIn('retention-days: 30', self.text)

    def test_generation_receives_rankings_and_deterministic_as_of(self) -> None:
        self.assertIn("--men-ranking-history", self.text)
        self.assertIn("--ladies-ranking-history", self.text)
        self.assertIn("--as-of", self.text)
        self.assertIn("TZ=America/New_York date +%F", self.text)


if __name__ == "__main__":
    unittest.main()

