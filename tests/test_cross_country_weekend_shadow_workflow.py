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

    def test_fresh_no_email_roster_precedes_bundle_and_public_fantasy(self):
        acquire = self.source.index("name: Acquire and validate fresh participation evidence without email")
        bundle = self.source.index("name: Build isolated weekend input bundle")
        gate = self.source.index("name: Require participation dependency before model or public fantasy")
        model = self.source.index("name: Run publication-disabled weekend simulation")
        recheck = self.source.index("name: Recheck participation dependency before optimizer/publication")
        optimize = self.source.index("name: Optimize optional fantasy teams")
        self.assertLess(acquire, bundle)
        self.assertLess(bundle, gate)
        self.assertLess(gate, model)
        self.assertLess(model, recheck)
        self.assertLess(recheck, optimize)
        self.assertIn("--prefer-profile --allow-network --resolve-public-replies", self.source)
        self.assertIn("/cross_country_fantasyxc_reply_context.py", self.source)
        self.assertIn("cross_country_fantasyxc_review.py validate-handoff", self.source)
        self.assertIn('roster="$SHADOW_ROOT/roster/automated-announced-rosters.json"', self.source)
        self.assertNotIn('roster="$GITHUB_WORKSPACE/.fantasyxc-handoff/automated-announced-rosters.json"', self.source)
        self.assertNotIn("roster_digest.py send", self.source)
        self.assertIn("pipelines.cross_country_participation_gate", self.source)

    def test_source_only_phase_never_runs_models_or_publication(self):
        import yaml
        workflow = yaml.safe_load(self.source)
        steps = workflow['jobs']['shadow']['steps']
        model_index = next(i for i,s in enumerate(steps) if s['name']=='Set up R')
        for step in steps[model_index:]:
            if step['name']=='Retain complete shadow evidence':
                continue
            self.assertIn('inputs.participation_only != true', step['if'], step['name'])
        inspection = next(s for s in steps if s['name']=='Retain exact pre-model participation masks')
        self.assertIn('inputs.participation_only != true',inspection['if'])
        source_inspection=next(s for s in steps if s['name']=='Inspect source-only participation masks without model readiness')
        self.assertIn('inputs.participation_only == true',source_inspection['if'])
        self.assertNotIn('--runtime-root',source_inspection['run'])
        self.assertIn('--runtime-root "$RUNTIME_ROOT"',inspection['run'])
        materialize = next(s for s in steps if s['name']=='Materialize validated model runtime')
        self.assertIn('inputs.participation_only }}" != "true"',materialize['run'])
        self.assertIn('default: false', self.trigger.split('participation_only:',1)[1].split('official_quota_shadow:',1)[0])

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
