from __future__ import annotations

import unittest
import ast
import json
import os
import subprocess
import tempfile
import yaml
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/ski-jumping-site-data-update.yml"


class SkiJumpingSiteDataWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def parsed_workflow(self):
        return yaml.safe_load(self.text)

    def test_prediction_switch_has_typed_true_default_and_only_gates_prediction(self):
        workflow = self.parsed_workflow()
        inputs = workflow[True]['workflow_dispatch']['inputs']
        self.assertEqual(inputs['run_predictions']['type'], 'boolean')
        self.assertIs(inputs['run_predictions']['default'], True)
        self.assertIs(inputs['run_predictions']['required'], False)
        steps = workflow['jobs']['publish']['steps']
        downstream = next(s for s in steps if s.get('name') == "Continue with today's guarded prediction pipeline")
        self.assertEqual(downstream['if'], "success() && (github.event_name != 'workflow_dispatch' || inputs.run_predictions)")
        self.assertEqual([s.get('name') for s in steps if 'run_predictions' in json.dumps(s)], [downstream['name']])
        # Manual false cannot suppress upstream generation/validation/publication.
        for name in ('Generate isolated ski-jumping site candidate', 'Validate candidate contract',
                     'Materialize candidate into owned site root', 'Run complete blog test suite',
                     'Render site candidate', 'Publish validated ski-jumping site artifacts'):
            step = next(s for s in steps if s.get('name') == name)
            self.assertNotIn('run_predictions', json.dumps(step))
            self.assertNotIn('if', step)
        self.assertLess(next(i for i,s in enumerate(steps) if s.get('name')=='Publish validated ski-jumping site artifacts'),steps.index(downstream))

    def test_parsed_guard_and_actual_dispatch_command_matrix(self):
        workflow = self.parsed_workflow()
        spec = workflow[True]['workflow_dispatch']['inputs']['run_predictions']
        downstream = next(s for s in workflow['jobs']['publish']['steps'] if s.get('name') == "Continue with today's guarded prediction pipeline")
        expression = downstream['if'].replace('success()', 'successful').replace('github.event_name', 'event').replace('inputs.run_predictions', 'predictions').replace('&&',' and ').replace('||',' or ')
        # Offline evaluation of this closed boolean expression, not a hosted
        # GitHub expression-engine certification. Execute the unchanged shell
        # body against a local gh stub to check exact dispatched arguments.
        tree=ast.parse(expression,mode='eval')
        self.assertTrue(all(isinstance(n,(ast.Expression,ast.BoolOp,ast.And,ast.Or,ast.Compare,ast.NotEq,ast.Name,ast.Load,ast.Constant)) for n in ast.walk(tree)))
        cases=[('schedule',{},True,True),('workflow_run',{},True,True),
               ('workflow_dispatch',{},True,True),('workflow_dispatch',{'run_predictions':True},True,True),
               ('workflow_dispatch',{'run_predictions':False},True,False),
               ('schedule',{},False,False),('workflow_dispatch',{'run_predictions':True},False,False)]
        for event, supplied, successful, expected in cases:
            with self.subTest(event=event, supplied=supplied, successful=successful), tempfile.TemporaryDirectory() as temp:
                root=Path(temp);calls=root/'calls.json';summary=root/'summary'
                stub=root/'gh';stub.write_text('#!/usr/bin/env python3\nimport json,os,sys\nopen(os.environ["CALLS"],"w").write(json.dumps(sys.argv[1:]))\n');stub.chmod(0o755)
                predictions=supplied.get('run_predictions',spec['default']) if event=='workflow_dispatch' else False
                allowed=eval(compile(tree,'parsed-workflow-condition','eval'),{'__builtins__':{}},dict(event=event,successful=successful,predictions=predictions))
                self.assertIs(allowed,expected)
                if allowed:
                    env={**os.environ,'PATH':str(root)+os.pathsep+os.environ['PATH'],'CALLS':str(calls),
                         'GITHUB_REPOSITORY':'syverjohansen/blog','GITHUB_STEP_SUMMARY':str(summary)}
                    subprocess.run(['bash','-e','-c',downstream['run']],env=env,check=True,capture_output=True,text=True)
                    self.assertEqual(json.loads(calls.read_text()),['workflow','run','ski-jumping-prediction-shadow.yml','--repo','syverjohansen/blog','--ref','main','-f','ski_ref=main','-f','publish_predictions=true'])
                else:self.assertFalse(calls.exists())

    def test_results_caller_preserves_normal_default_and_explicit_recovery_false(self):
        caller=(ROOT/'.github/workflows/ski-jumping-results-update.yml').read_text()
        workflow=yaml.safe_load(caller)
        calls=[s for job in workflow['jobs'].values() for s in job['steps'] if s.get('name') == 'Continue with ski-jumping site publication']
        self.assertEqual(len(calls),1)
        call=calls[0]
        self.assertEqual(call['env']['RUN_PREDICTIONS'], '${{ toJSON(inputs.run_predictions) }}')
        self.assertIn('site_args=(workflow run ski-jumping-site-data-update.yml',call['run'])
        self.assertEqual(call['run'].count('gh "${site_args[@]}"'),1)
        normal=call['run'].split("true|null|'\"\"'|\"\")",1)[1].split(';;',1)[0]
        self.assertIn('site_args+=(-f ski_ref=main)',normal)
        self.assertNotIn('run_predictions=',normal)
        recovery=call['run'].split('false)',1)[1].split(';;',1)[0]
        self.assertIn('-f "ski_ref=$published_ski_sha"',recovery)
        self.assertIn('-f "as_of=$RESULTS_AS_OF" -f run_predictions=false',recovery)
        self.assertNotIn('if',call)
        self.assertIs(workflow[True]['workflow_dispatch']['inputs']['run_predictions']['default'],True)
        self.assertIs(self.parsed_workflow()[True]['workflow_dispatch']['inputs']['run_predictions']['default'],True)

    def test_is_explicitly_dispatched_and_has_manual_recovery(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertNotIn("workflow_run:", self.text)

    def test_checkout_is_pinned_and_bounded_to_required_histories(self) -> None:
        self.assertIn("repos/syverjohansen/ski/commits/$SKI_REF", self.text)
        self.assertIn("ref: ${{ steps.ski.outputs.sha }}", self.text)
        for path in (
            "/elo/python/skijump/polars/relay/excel365/men_chrono.csv",
            "/elo/python/skijump/polars/relay/excel365/ladies_chrono.csv",
            "/ranks/skijump/excel365/men_scrape_update.csv",
            "/ranks/skijump/excel365/ladies_scrape_update.csv",
        ):
            self.assertIn(path, self.text)
        self.assertNotIn("/elo/python/alpine/", self.text)
        self.assertNotIn("/elo/python/ski/polars/", self.text)

    def test_generation_is_isolated_then_validated(self) -> None:
        generation = self.text.index("python3 -m pipelines.skijump_site_data")
        contract = self.text.index("name: Validate candidate contract")
        materialization = self.text.index("name: Materialize candidate into owned site root")
        tests = self.text.index("python3 -m unittest discover")
        render = self.text.index("python3 -m pipelines.sport_site_smoke")
        publication = self.text.index("git push origin HEAD:main")
        self.assertLess(generation, contract)
        self.assertLess(contract, materialization)
        self.assertLess(materialization, tests)
        self.assertLess(tests, render)
        self.assertLess(render, publication)
        self.assertIn("$RUNNER_TEMP/ski-jumping-site-candidate", self.text)

    def test_current_season_is_regenerated_without_deleting_history(self) -> None:
        self.assertIn('rm -rf "$artifact_root/M/$SEASON"', self.text)
        self.assertIn('"$artifact_root/L/$SEASON"', self.text)
        self.assertNotIn('rsync --delete', self.text)
        self.assertIn('rsync -a "$CANDIDATE_ROOT/" "$artifact_root/"', self.text)

    def test_publication_is_strictly_bounded_to_owned_root(self) -> None:
        root = "static/python/skijump/excel365"
        self.assertIn(f'artifact_root="{root}"', self.text)
        self.assertIn('git add -- "$artifact_root"', self.text)
        self.assertIn("git diff --cached --name-only", self.text)
        self.assertIn("Refusing to publish staged files outside", self.text)
        self.assertNotIn("git add .", self.text)
        self.assertNotIn("--force", self.text)

    def test_publication_rebases_and_retains_evidence(self) -> None:
        self.assertIn("git pull --rebase origin main", self.text)
        self.assertIn("if: always()", self.text)
        self.assertIn("actions/upload-artifact@v4", self.text)
        self.assertIn("retention-days: 30", self.text)

    def test_generation_receives_rankings_and_deterministic_as_of(self) -> None:
        self.assertIn("--men-ranking-history", self.text)
        self.assertIn("--ladies-ranking-history", self.text)
        self.assertIn("--as-of", self.text)
        self.assertIn("date -u +%F", self.text)


if __name__ == "__main__":
    unittest.main()
