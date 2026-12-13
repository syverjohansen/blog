import ast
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
        model = self.source.index("name: Deliver one normal model with independent product readiness")
        self.assertLess(self.delivery_run.index('model_once(args'), self.delivery_run.index('after = validate_participation('))
        self.assertLess(self.delivery_run.index('after = validate_participation('), self.delivery_run.index('fantasy_product(args)'))
        self.assertLess(acquire, bundle)
        self.assertLess(bundle, gate)
        self.assertLess(gate, model)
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
        cls.delivery_source=(ROOT/'pipelines/cross_country_weekend_delivery.py').read_text()
        tree=ast.parse(cls.delivery_source)
        cls.delivery_run=ast.get_source_segment(cls.delivery_source,next(n for n in tree.body if isinstance(n,ast.FunctionDef) and n.name=='run'))
        cls.delivery_fantasy=ast.get_source_segment(cls.delivery_source,next(n for n in tree.body if isinstance(n,ast.FunctionDef) and n.name=='fantasy_product'))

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
        deliver = self.source.index("name: Deliver one normal model with independent product readiness")
        body=self.delivery_run
        self.assertLess(body.index('model_once(args'),body.index('validate_weekend_shadow('))
        self.assertLess(body.index('validate_weekend_shadow('),body.index('fantasy_product(args)'))
        self.assertLess(body.index('fantasy_product(args)'),body.index('build_weekend_candidate('))
        self.assertLess(self.delivery_fantasy.index('capture_and_enrich_prices('),self.delivery_fantasy.index('seal_optional_capture(args)'))
        self.assertLess(self.delivery_fantasy.index('seal_optional_capture(args)'),self.delivery_fantasy.index('optimize_fantasy_teams('))
        render = self.source.index("name: Render publication-disabled Hugo candidate")
        install = self.source.index("name: Install validated weekend candidate")
        publish = self.source.index("name: Publish validated weekend predictions")
        upload = self.source.index("name: Retain complete shadow evidence")
        self.assertLess(build, materialize)
        self.assertLess(materialize, deliver)
        self.assertLess(deliver, render)
        self.assertLess(render, install)
        self.assertLess(install, publish)
        self.assertLess(publish, upload)
        self.assertIn("retention-days: 30", self.source)
        self.assertIn("if: always()", self.source)
        self.assertIn("run_metadata.json", self.source)
        self.assertIn('"ski_commit": os.environ["SKI_SHA"]', self.source)
        self.assertIn("fantasy_report_path=args.root / 'reports/fantasy_optimizer_report.json' if fantasy else None",body)
        self.assertIn("fantasy_teams_path=args.root / 'fantasy/fantasy_teams.json' if fantasy else None",body)
        self.assertIn(
            "--schedule external/ski/elo/python/ski/polars/excel365/weekends.csv",
            self.source,
        )

    def test_no_work_date_avoids_expensive_r_runtime(self) -> None:
        condition = "if: steps.bundle.outputs.has_work == 'true'"
        self.assertGreaterEqual(self.source.count(condition), 11)
        import yaml
        steps=yaml.safe_load(self.source)['jobs']['shadow']['steps']
        inspect=next(i for i,s in enumerate(steps) if s['name']=='Inspect bundle decision')
        setup_r=next(i for i,s in enumerate(steps) if s['name']=='Set up R')
        self.assertLess(inspect,setup_r)
        self.assertIn("steps.bundle.outputs.has_work == 'true'",steps[setup_r]['if'])

    def test_candidate_is_disabled_until_guarded_narrow_publication(self) -> None:
        self.assertIn('publication") != {"status": "disabled"}', self.source)
        self.assertIn("Deliver one normal model with independent product readiness",self.source)
        self.assertIn("validate_weekend_shadow(",self.delivery_run)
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
            self.source.index("name: Publish validated weekend predictions"),
        )

    def test_active_weekend_reruns_keep_the_stable_group_date(self) -> None:
        self.assertIn("cross_country_weekend_publication resolve-date", self.source)
        self.assertIn('--as-of "$as_of"', self.source)
        self.assertIn('"as_of_date": sys.argv[3]', self.source)
        self.assertIn('date_key="${LOGICAL_DATE//-/}"', self.source)


if __name__ == "__main__":
    unittest.main()
