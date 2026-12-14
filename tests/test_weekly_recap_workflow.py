import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/weekly-recap.yml"


class WeeklyRecapWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def test_runs_after_daily_prediction_chain_and_is_manually_runnable(self) -> None:
        self.assertIn('cron: "30 3 * * 1"', self.text)
        self.assertIn("workflow_run:", self.text)
        self.assertIn("needs: dependency-readiness", self.text)
        self.assertIn("pipelines.weekly_recap_readiness prepared", self.text)
        team = (ROOT / ".github/workflows/cross-country-team-predictions.yml").read_text()
        self.assertIn("gh workflow run weekly-recap.yml", team)
        self.assertIn('-f logical_date="$LOGICAL_DATE"', team)
        self.assertIn("workflow_dispatch:", self.text)

    def test_fresh_histories_and_complete_coverage_are_required(self):
        self.assertIn("pipelines.weekly_recap_publication prepare-histories", self.text)
        self.assertIn("/elo/python/skijump/polars/relay/excel365/men_chrono.csv", self.text)
        self.assertIn("${#successful[@]} -ne ${#sports[@]}", self.text)
        self.assertIn("NORDIC_RECAP_INPUT_ROOT", self.text)
        self.assertIn("model.log", self.text)
        self.assertIn("verify-results", self.text)
        self.assertIn("working-directory: publication", self.text)
        self.assertIn("path: publication", self.text)

    def test_checkout_contains_shared_standings_contract_and_all_sports(self) -> None:
        self.assertIn("/elo/python/standings_contract.py", self.text)
        self.assertIn("/elo/python/alpine/polars/standings_scrape.py", self.text)
        self.assertIn("/elo/python/ski/polars/standings_scrape.py", self.text)
        self.assertIn("/elo/python/skijump/polars/standings_scrape.py", self.text)
        self.assertIn("/elo/python/biathlon/polars/standings_scrape.py", self.text)

    def test_recap_checkout_fetches_exact_inputs_instead_of_archive_directories(self):
        block = self.text.split("name: Check out bounded recap inputs", 1)[1].split("name: Resolve logical date", 1)[0]
        for sport in ("alpine", "ski", "skijump", "biathlon"):
            prefix = f"/elo/python/{sport}/polars/excel365/"
            self.assertNotIn(prefix + "\n", block)
            self.assertIn(prefix + "races.csv", block)
        for sport in ("alpine", "ski", "biathlon"):
            for gender in ("men", "ladies"):
                self.assertIn(f"/elo/python/{sport}/polars/excel365/{gender}_chrono.csv", block)
        for gender in ("men", "ladies"):
            self.assertIn(f"/elo/python/skijump/polars/relay/excel365/{gender}_chrono.csv", block)

    def test_generation_uses_isolated_outputs_and_validates_before_publish(
        self,
    ) -> None:
        self.assertLess(
            self.text.index("name: Generate and validate per-sport recap artifacts"),
            self.text.index("name: Render site candidate"),
        )
        self.assertLess(
            self.text.index("name: Render site candidate"),
            self.text.index("name: Publish validated weekly recap"),
        )
        self.assertIn("$RUNNER_TEMP/weekly-recap-xlsx", self.text)
        self.assertIn("$RUNNER_TEMP/weekly-recap-json", self.text)
        self.assertIn("validate_sport_artifacts", self.text)
        self.assertNotIn("git add .", self.text)

    def test_render_checks_candidate_with_real_templates_and_data(self):
        block = self.text.split("name: Render site candidate", 1)[1].split("name: Check out publication base", 1)[0]
        self.assertIn('content/post/weekly-recap/${{ steps.parameters.outputs.date_key }}.md', block)
        self.assertIn('--contentDir "$render_root/content"', block)
        self.assertIn('--config "config.toml,$render_root/override.toml"', block)
        self.assertIn('dataDir = "%s/data"', block)
        self.assertIn('staticDir = ["%s/static"]', block)
        self.assertIn('test -s "$RUNNER_TEMP/weekly-recap-site/post/weekly-recap/', block)

    def test_source_revisions_are_resolved_to_exact_commits(self) -> None:
        self.assertIn("ski_sha", self.text)
        self.assertIn("blog_sha", self.text)
        self.assertIn("^[0-9a-f]{40}$", self.text)

    def test_python_runtime_is_pinned_before_system_install(self) -> None:
        setup = self.text.index("actions/setup-python@v5")
        install = self.text.index("uv pip install --system")
        self.assertLess(setup, install)
        self.assertIn('python-version: "3.12"', self.text[setup:install])

    def test_recap_scripts_use_injected_roots_and_logical_date(self) -> None:
        for sport in ("alpine", "cross-country", "skijump", "biathlon"):
            script = (
                ROOT / "content" / "post" / sport / "drafts" / "race-recap2.R"
            ).read_text(encoding="utf-8")
            self.assertIn("NORDIC_RECAP_DATA_ROOT", script)
            self.assertIn("NORDIC_RECAP_OUTPUT_ROOT", script)
            self.assertIn("NORDIC_LOGICAL_DATE", script)
            self.assertNotIn("as.Date(Sys.time()", script)

    def test_recovery_refreshes_and_receipts_all_inputs_before_reuse(self):
        steps = ["Prepare accepted histories through recap cutoff", "Prepare elevation-enriched recap histories", "Refresh standings for input compatibility", "Record complete model input compatibility", "Recover validated model artifacts", "Generate and validate per-sport recap artifacts"]
        positions = [self.text.index("name: " + name) for name in steps]
        self.assertEqual(positions, sorted(positions))
        refresh = self.text.split("name: Refresh standings for input compatibility", 1)[1].split("name: Record complete", 1)[0]
        self.assertNotIn("reuse_run_id", refresh)
        generation = self.text.split("name: Generate and validate per-sport recap artifacts", 1)[1].split("name: Verify complete recap coverage", 1)[0]
        self.assertIn("steps.resume.outputs.reuse_run_id == ''", generation)
        self.assertIn("pipelines.weekly_recap_inputs seal", generation)
        self.assertLess(generation.index("Rscript"), generation.index("weekly_recap_inputs seal"))


if __name__ == "__main__":
    unittest.main()
