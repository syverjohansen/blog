import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/cross-country-weekend-shadow.yml"


class CrossCountryWeekendShadowWorkflowTests(unittest.TestCase):
    def test_bounded_identity_archive_dependency_closure(self) -> None:
        self.assertIn(
            "/elo/python/ski/polars/cross_country_archive_identity.py", self.source
        )
        # The actual archive reader requires all four configured catalogs;
        # all_* identity references do not replace this catalog contract.
        for kind in ("combined", "russia"):
            for gender in ("men", "ladies"):
                with self.subTest(kind=kind, gender=gender):
                    self.assertIn(
                        f"/elo/python/ski/polars/excel365/{kind}_{gender}_scrape.csv",
                        self.source,
                    )

    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WORKFLOW.read_text(encoding="utf-8")
        cls.trigger = cls.source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]

    def test_workflow_is_explicitly_dispatched_manual_and_github_hosted(self) -> None:
        self.assertNotIn("workflow_run:", self.trigger)
        self.assertIn("workflow_dispatch:", self.trigger)
        self.assertNotIn("schedule:", self.trigger)
        self.assertIn("runs-on: ubuntu-latest", self.source)
        self.assertNotIn("self-hosted", self.source)
        self.assertIn("permissions:\n  contents: write", self.source)

    def test_cross_repository_source_is_resolved_and_bounded(self) -> None:
        self.assertIn("repos/syverjohansen/ski/commits/$SKI_REF", self.source)
        self.assertIn("ref: ${{ steps.ski.outputs.sha }}", self.source)
        self.assertEqual(self.source.count("fetch-depth: 1"), 2)
        self.assertNotIn("fetch-depth: 0", self.source)
        self.assertIn("/cross_country_weekend_inputs.py", self.source)
        self.assertIn("/cross_country_weekend_consumer.py", self.source)
        self.assertIn("/pipelines/requirements-snapshot.txt", self.source)

    def test_pipeline_builds_validates_runs_and_retains_evidence(self) -> None:
        build = self.source.index("name: Build isolated weekend input bundle")
        materialize = self.source.index("name: Materialize validated model runtime")
        simulate = self.source.index(
            "name: Run publication-disabled weekend simulation"
        )
        validate = self.source.index("name: Validate shadow workbook and manifest")
        prices = self.source.index("name: Capture optional Fantasy XC prices")
        optimize = self.source.index("name: Optimize optional fantasy teams")
        candidate = self.source.index("name: Build publication-disabled Hugo candidate")
        render = self.source.index("name: Render publication-disabled Hugo candidate")
        install = self.source.index("name: Install validated weekend candidate")
        publish = self.source.index("name: Publish validated weekend predictions")
        upload = self.source.index("name: Retain complete shadow evidence")
        self.assertLess(build, materialize)
        self.assertLess(materialize, simulate)
        self.assertLess(simulate, validate)
        self.assertLess(validate, prices)
        self.assertLess(prices, optimize)
        self.assertLess(optimize, candidate)
        self.assertLess(validate, candidate)
        self.assertLess(candidate, render)
        self.assertLess(render, install)
        self.assertLess(install, publish)
        self.assertLess(publish, upload)
        self.assertIn("retention-days: 30", self.source)
        self.assertIn("if: always()", self.source)
        self.assertIn("run_metadata.json", self.source)
        self.assertIn('"ski_commit": os.environ["SKI_SHA"]', self.source)
        self.assertIn('--fantasy-report "$FANTASY_OPTIMIZER_REPORT"', self.source)
        self.assertIn('--fantasy-teams "$FANTASY_ROOT/fantasy_teams.json"', self.source)
        self.assertIn(
            "--schedule external/ski/elo/python/ski/polars/excel365/weekends.csv",
            self.source,
        )

    def test_no_work_date_avoids_expensive_r_runtime(self) -> None:
        condition = "if: steps.bundle.outputs.has_work == 'true'"
        self.assertGreaterEqual(self.source.count(condition), 11)
        inspect = self.source.index("name: Inspect bundle decision")
        setup_r = self.source.index("r-lib/actions/setup-r@v2")
        self.assertLess(inspect, setup_r)

    def test_candidate_is_disabled_until_guarded_narrow_publication(self) -> None:
        self.assertIn('publication") != {"status": "disabled"}', self.source)
        self.assertIn("publication-disabled weekend simulation", self.source)
        self.assertIn("Validate shadow workbook and manifest", self.source)
        self.assertIn('hugo-version: "0.134.1"', self.source)
        self.assertIn("cross_country_weekend_publication render", self.source)
        self.assertIn('--candidate-root "$CANDIDATE_ROOT"', self.source)
        self.assertIn("cross_country_weekend_publication install", self.source)
        self.assertIn('"data/cross-country/weekly-picks/$date_key"', self.source)
        self.assertIn('"content/post/weekly-picks/$date_key.md"', self.source)
        self.assertIn("nordicnumbers.cross-country-weekend-publication/v1", self.source)
        self.assertIn("status=published", self.source)
        self.assertIn("status=unchanged", self.source)
        self.assertNotIn("git add .", self.source)
        self.assertLess(
            self.source.index("cross_country_weekend_publication render"),
            self.source.index("git push origin HEAD:main"),
        )

    def test_active_weekend_reruns_keep_the_stable_group_date(self) -> None:
        self.assertIn("cross_country_weekend_publication resolve-date", self.source)
        self.assertIn('--as-of "$as_of"', self.source)
        self.assertIn('"as_of_date": sys.argv[3]', self.source)
        self.assertIn('date_key="${LOGICAL_DATE//-/}"', self.source)


if __name__ == "__main__":
    unittest.main()
