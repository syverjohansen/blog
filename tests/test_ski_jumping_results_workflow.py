from __future__ import annotations

import unittest
import json
import os
import subprocess
import sys
import tempfile
import textwrap
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/ski-jumping-results-update.yml"


class SkiJumpingResultsWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def test_workflow_is_explicitly_dispatched_and_has_manual_recovery(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertNotIn("workflow_run:", self.text)
        self.assertIn("site_args=(workflow run ski-jumping-site-data-update.yml", self.text)
        self.assertIn("actions: write", self.text)

    def test_checkout_is_bounded_to_ski_jumping(self) -> None:
        self.assertIn("/elo/python/skijump/polars/", self.text)
        self.assertNotIn("/elo/python/alpine/", self.text)

    def test_shared_registry_checkout_includes_queue_and_pure_dependencies(self):
        shared = [line.strip() for line in self.text.splitlines()
                  if "/elo/python/ski/" in line]
        self.assertEqual(shared, [
            "/elo/python/ski/polars/cross_country_athlete_registry.py",
            "/elo/python/ski/polars/cross_country_prediction_sources.py",
            "/elo/python/ski/polars/athlete_registry_tools.py",
            "/elo/python/ski/polars/athlete_identity_queue.py",
            "/elo/python/ski/polars/identity_review_queue.json",
        ])
        self.assertNotIn("/elo/python/ski/polars/excel365/", self.text)

    def test_normal_sparse_layout_covers_native_cli_fixture_reads(self):
        import yaml
        workflow = yaml.safe_load(self.text)
        checkouts = [step for job in workflow["jobs"].values()
                     for step in job["steps"]
                     if step.get("uses", "").startswith("actions/checkout@")
                     and step.get("with", {}).get("repository") == "syverjohansen/ski"]
        self.assertEqual(len(checkouts), 1)
        paths = set(checkouts[0]["with"]["sparse-checkout"].splitlines())
        # Every shared file copied by the genuine NativeCliFixture is explicit.
        for name in ("athlete_identity_queue.py", "athlete_registry_tools.py",
                     "cross_country_athlete_registry.py", "cross_country_prediction_sources.py"):
            self.assertIn("/elo/python/ski/polars/" + name, paths)
        self.assertIn("/elo/python/skijump/polars/", paths)

    def test_pipeline_runs_every_guarded_stage_in_order(self) -> None:
        commands = [
            "skijump_results_gap.py",
            "skijump_results_acquire.py",
            "skijump_results_intake.py map",
            "skijump_results_elo_replay.py",
            "skijump_results_promote.py",
            "skijump_results_apply.py",
        ]
        positions = [self.text.index(command) for command in commands]
        self.assertEqual(positions, sorted(positions))
        self.assertIn("--fail-on-unresolved", self.text)
        self.assertIn("--expected-report-sha256", self.text)

    def test_no_gap_run_is_successful_and_mutation_steps_are_conditional(self) -> None:
        marker = "if: steps.gap.outputs.count != '0'"
        self.assertGreaterEqual(self.text.count(marker), 6)
        self.assertNotIn("--fail-on-gaps", self.text)

    def test_season_close_runs_after_results_and_is_manual_recoverable(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertIn("as_of:", self.text)
        results = self.text.index("skijump_results_apply.py")
        close = self.text.index("skijump_season_close.py")
        self.assertLess(results, close)
        self.assertIn('close_date="$SEASON-05-01"', self.text)
        self.assertIn("steps.season_close.outputs.status == 'candidate'", self.text)

    def test_season_close_validates_all_histories_but_mutates_only_individuals(self) -> None:
        close = self.text.split("python3 skijump_season_close.py", 1)[1].split(
            "- name: Validate and publish ski-jumping season close", 1
        )[0]
        for argument in (
            "--men-chrono",
            "--ladies-chrono",
            "--men-team-chrono",
            "--ladies-team-chrono",
            "--mixed-team-chrono",
            "--policy-exclusions",
        ):
            self.assertIn(argument, close)
        publish = self.text.split(
            "- name: Validate and publish ski-jumping season close", 1
        )[1].split("- name: Upload results evidence", 1)[0]
        self.assertIn('pytest -q "$root"/test_skijump_*.py', publish)
        self.assertIn("men_chrono.csv", publish)
        self.assertIn("ladies_chrono.csv", publish)
        self.assertNotIn("men_team_chrono.csv", publish)
        self.assertNotIn("ladies_team_chrono.csv", publish)
        self.assertNotIn("mixed_team_chrono.csv", publish)

    def test_season_close_evidence_is_retained(self) -> None:
        self.assertIn("season_close_root", self.text)
        self.assertIn("season_close_root }}/report.json", self.text)
        self.assertIn("season_close_root }}/candidate/men_chrono.csv", self.text)
        self.assertIn("season_close_root }}/candidate/ladies_chrono.csv", self.text)

    def test_only_atomic_five_history_set_is_committed(self) -> None:
        staged = self.text.split("git -C external/ski add", 1)[1].split(
            "if ! git", 1
        )[0]
        for name in (
            "men_chrono.csv",
            "ladies_chrono.csv",
            "men_team_chrono.csv",
            "ladies_team_chrono.csv",
            "mixed_team_chrono.csv",
        ):
            self.assertIn(name, staged)
        self.assertNotIn("excel365/races.csv", staged)
        self.assertNotIn("static/", staged)

    def test_verified_ids_are_reused_and_published_with_validated_histories(self):
        self.assertIn("--registry excel365/fis_identity_registry.csv", self.text)
        self.assertIn("--allow-network", self.text)
        validation = self.text.index('pytest -q "$root"/test_skijump_*.py')
        registry = self.text.index('cp "$RESULTS_ROOT/intake/identity/source_id_registry.csv"')
        commit = self.text.index('git -C external/ski commit')
        self.assertLess(validation, registry)
        self.assertLess(registry, commit)
        self.assertIn("elo/python/skijump/polars/excel365/fis_identity_registry.csv", self.text)

    def test_failure_evidence_is_retained_without_site_publication(self) -> None:
        self.assertIn("if: always()", self.text)
        self.assertIn("actions/upload-artifact@v4", self.text)
        self.assertIn("retention-days: 30", self.text)
        self.assertNotIn("hugo", self.text.casefold())


class SkiJumpingResultsRecoveryDispatchTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = WORKFLOW.read_text(encoding="utf-8")
        cls.block = cls.text.split(
            "      - name: Continue with ski-jumping site publication\n", 1
        )[1].split("\n      - name:", 1)[0]
        cls.script = textwrap.dedent(cls.block.split("        run: |\n", 1)[1])

    def invoke(self, choice="true", cutoff="2026-12-20", sha="a" * 40,
               git_exit=0, gh_exit=0):
        # Execute the actual workflow shell, replacing only external transports.
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            argv = root / "argv.json"
            for name, body in {
                "gh": "import json,os,sys\nfrom pathlib import Path\n"
                      "Path(os.environ['ARGV_PATH']).write_text(json.dumps(sys.argv[1:]))\n"
                      "sys.exit(int(os.environ['GH_EXIT']))\n",
                "git": "import os,sys\n"
                       "assert sys.argv[1:]==['-C','external/ski','rev-parse','HEAD']\n"
                       "code=int(os.environ['GIT_EXIT'])\n"
                       "if code: sys.exit(code)\n"
                       "print(os.environ['PUBLISHED_SHA'])\n",
            }.items():
                executable = root / name
                executable.write_text(f"#!{sys.executable}\n" + body)
                executable.chmod(0o755)
            env = dict(os.environ, PATH=str(root) + os.pathsep + os.defpath,
                       ARGV_PATH=str(argv), GITHUB_REPOSITORY="example/blog",
                       RUN_PREDICTIONS=choice, RESULTS_AS_OF=cutoff,
                       PUBLISHED_SHA=sha, GIT_EXIT=str(git_exit), GH_EXIT=str(gh_exit))
            process = subprocess.run(
                ["/bin/bash", "--noprofile", "--norc", "-e", "-o", "pipefail",
                 "-c", self.script], env=env, capture_output=True, text=True,
                timeout=10,
            )
            return process, json.loads(argv.read_text()) if argv.exists() else None

    def test_new_boolean_preserves_normal_default(self):
        header = self.text.split("permissions:", 1)[0]
        flag = header.split("      run_predictions:\n", 1)[1]
        self.assertIn("default: true", flag)
        self.assertIn("type: boolean", flag)
        self.assertIn("toJSON(inputs.run_predictions)", self.block)

    def test_true_and_legacy_absence_use_exact_old_argv(self):
        expected = ["workflow", "run", "ski-jumping-site-data-update.yml",
                    "--repo", "example/blog", "--ref", "main", "-f", "ski_ref=main"]
        for choice in ("true", "null", "", json.dumps("")):
            with self.subTest(choice=choice):
                process, argv = self.invoke(choice=choice, cutoff="", git_exit=9)
                self.assertEqual(process.returncode, 0, process.stderr)
                self.assertEqual(argv, expected)

    def test_false_forwards_exact_cutoff_commit_and_suppression(self):
        process, argv = self.invoke(choice="false")
        self.assertEqual(process.returncode, 0, process.stderr)
        self.assertEqual(argv, ["workflow", "run", "ski-jumping-site-data-update.yml",
                               "--repo", "example/blog", "--ref", "main",
                               "-f", "ski_ref=" + "a" * 40,
                               "-f", "as_of=2026-12-20", "-f", "run_predictions=false"])

    def test_invalid_cutoff_stops_before_dispatch(self):
        for cutoff in ("", "today", "2026-12-20; echo bad"):
            with self.subTest(cutoff=cutoff):
                process, argv = self.invoke(choice="false", cutoff=cutoff)
                self.assertNotEqual(process.returncode, 0)
                self.assertIsNone(argv)

    def test_invalid_publication_or_git_failure_stops_dispatch(self):
        for options in ({"sha": "main"}, {"sha": "b" * 39}, {"git_exit": 7}):
            with self.subTest(options=options):
                process, argv = self.invoke(choice="false", **options)
                self.assertNotEqual(process.returncode, 0)
                self.assertIsNone(argv)

    def test_invalid_boolean_is_not_silent_normal_dispatch(self):
        process, argv = self.invoke(choice="FALSE")
        self.assertNotEqual(process.returncode, 0)
        self.assertIsNone(argv)

    def test_transport_failure_still_fails_step(self):
        process, argv = self.invoke(choice="false", gh_exit=9)
        self.assertEqual(process.returncode, 9)
        self.assertIsNotNone(argv)

    def test_existing_site_boundary_uses_forwarded_flag(self):
        site = (ROOT / ".github/workflows/ski-jumping-site-data-update.yml").read_text()
        self.assertIn("      run_predictions:", site)
        self.assertIn("if: success() && (github.event_name != 'workflow_dispatch' || inputs.run_predictions)", site)
        self.assertIn("REQUESTED_AS_OF: ${{ inputs.as_of || '' }}", site)
        self.assertIn("as_of=\"${REQUESTED_AS_OF:-$(date -u +%F)}\"", site)
        self.assertIn('--as-of "${{ steps.parameters.outputs.as_of }}"', site)

    def test_site_still_follows_successful_publication_without_always(self):
        self.assertNotIn("if: always()", self.block)
        self.assertNotIn("continue-on-error", self.block)
        self.assertLess(self.text.index("git -C external/ski push origin HEAD:main"),
                        self.text.index("- name: Continue with ski-jumping site publication"))


class NonfatalIdentityWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text=WORKFLOW.read_text()

    def block(self,name):
        return self.text.split('      - name: '+name+'\n',1)[1].split('\n      - name:',1)[0]

    def test_accepted_runtime_floor_precedes_any_acquisition(self):
        block=self.block('Verify accepted shared identity intake runtime')
        self.assertIn('PUBLICATION_SCHEMA',block)
        for flag in ['--accepted-ski-commit','--queue-input','--raw-ledger-input','--accepted-dir']:
            self.assertIn(flag,block)
        self.assertLess(self.text.index('- name: Verify accepted shared identity intake runtime'),self.text.index('- name: Acquire missing FIS results'))
        self.assertNotIn('--allow-network',block)

    def test_raw_publication_precedes_rating_and_identity_is_not_fail_all(self):
        intake=self.block('Preserve raw results and queue canonical identity review')
        self.assertNotIn('--allow-network',intake)
        self.assertNotIn('--fail-on-unresolved',intake)
        for flag in ['--queue-input','--raw-ledger-input','--athlete-registry','--accepted-ski-commit','--accepted-dir']:
            self.assertIn(flag,intake)
        self.assertLess(self.text.index('skijump_results_intake.py apply'),self.text.index('skijump_results_elo_replay.py'))
        self.assertIn('git add ../../ski/polars/identity_review_queue.json excel365/raw_result_contexts.json',self.text)

    def test_zero_eligible_skips_every_rating_transaction_but_not_raw_or_site(self):
        for step in ['Build deterministic five-history replay','Build guarded promotion candidate','Apply atomic results candidate','Validate and publish accepted ski-jumping results']:
            block=self.block(step)
            self.assertIn("if: steps.gap.outputs.count != '0' && steps.intake.outputs.rows != '0'",block)
        for step in ['Atomically publish raw contexts and shared identity queue','Finalize accepted raw and canonical coverage receipt']:
            self.assertNotIn("if: steps.gap.outputs.count != '0' && steps.intake.outputs.rows",self.block(step))
        self.assertNotIn('continue-on-error',self.text)
        self.assertNotIn('if: always()',self.block('Continue with ski-jumping site publication'))
        self.assertIn("steps.intake.outputs.withheld == '0' || steps.gap.outputs.count == '0'",self.block('Build and stage guarded ski-jumping season close'))

    def test_final_receipt_binds_actual_remote_and_application_not_green_alone(self):
        block=self.block('Finalize accepted raw and canonical coverage receipt')
        for token in ['--observed-remote-commit "$remote_sha"','--published-ski-commit "$published_sha"','--intake-application','--rating-application','--expected-report-sha256']:
            self.assertIn(token,block)
        self.assertNotIn('if: always()',block)
        self.assertIn('if [[ "$ELIGIBLE_ROWS" != "0" ]]',block)


    def test_component_guard_runs_before_apply_and_calculated_data_is_not_rebased(self):
        block=self.block('Apply atomic results candidate')
        self.assertLess(block.index('skijump_results_intake.py guard-rating'),block.index('python3 skijump_results_apply.py'))
        self.assertIn('--intake-application "$RESULTS_ROOT/intake-application.json"',block)
        self.assertNotIn('continue-on-error',block)
        publication=self.block('Validate and publish accepted ski-jumping results')
        self.assertNotIn('pull --rebase',publication)
        self.assertNotIn('--force',publication)
        self.assertIn('git -C external/ski push origin HEAD:main',publication)
        self.assertIn('--queue-identity-conflicts',self.block('Acquire missing FIS results'))

    def test_actual_apply_shell_never_calls_apply_after_guard_rejection(self):
        block=self.block('Apply atomic results candidate');script=textwrap.dedent(block.split('        run: |\n',1)[1])
        for rejected in [False,True]:
            with self.subTest(rejected=rejected),tempfile.TemporaryDirectory() as directory:
                root=Path(directory);events=root/'events';results=root/'results'
                for name in ['promotion','intake']:(results/name).mkdir(parents=True);(results/name/'report.json').write_text('{}')
                bodies={
                    'sha256sum':"import hashlib,sys\nfrom pathlib import Path\nprint(hashlib.sha256(Path(sys.argv[1]).read_bytes()).hexdigest()+'  '+sys.argv[1])\n",
                    'python3':"import os,sys\nfrom pathlib import Path\nkind='guard' if 'guard-rating' in sys.argv else 'apply'\nPath(os.environ['EVENTS']).open('a').write(kind+'\\n')\nif kind=='guard' and os.environ['REJECTED']=='1':sys.exit(7)\n",
                }
                for name,body in bodies.items():
                    path=root/name;path.write_text('#!'+sys.executable+'\n'+body);path.chmod(0o755)
                env=dict(os.environ,PATH=str(root)+os.pathsep+os.defpath,EVENTS=str(events),RESULTS_ROOT=str(results),SEASON='2027',REJECTED='1' if rejected else '0')
                result=subprocess.run(['/bin/bash','-e','-o','pipefail','-c',script],env=env,capture_output=True,text=True,timeout=10)
                self.assertEqual(result.returncode,7 if rejected else 0,result.stderr)
                self.assertEqual(events.read_text().splitlines(),['guard'] if rejected else ['guard','apply'])

    def test_legacy_artifact_search_paths_unchanged(self):
        block=self.block('Upload results evidence')
        self.assertIn('path: |\n            ${{ steps.parameters.outputs.results_root }}/\n            ${{ steps.parameters.outputs.season_close_root }}/report.json\n            ${{ steps.parameters.outputs.season_close_root }}/candidate/men_chrono.csv\n            ${{ steps.parameters.outputs.season_close_root }}/candidate/ladies_chrono.csv',block)
        self.assertNotIn('intake-application',block)

    def test_actual_raw_shell_cas_apply_and_push_failures_stop(self):
        block=self.block('Atomically publish raw contexts and shared identity queue')
        script=textwrap.dedent(block.split('        run: |\n',1)[1])
        for fail in ['remote','apply','push','none']:
            with self.subTest(fail=fail),tempfile.TemporaryDirectory() as directory:
                d=Path(directory);events=d/'events';results=d/'results';(results/'intake').mkdir(parents=True);(results/'intake/report.json').write_text('{}')
                for name,body in {
                    'gh':"import os\nprint(('b' if os.environ['FAIL']=='remote' else 'a')*40)\n",
                    'sha256sum':"import hashlib,sys\nfrom pathlib import Path\nprint(hashlib.sha256(Path(sys.argv[1]).read_bytes()).hexdigest()+'  '+sys.argv[1])\n",
                    'python3':"import os,sys\nfrom pathlib import Path\np=Path(os.environ['EVENTS']);p.open('a').write('apply\\n');sys.exit(8 if os.environ['FAIL']=='apply' else 0)\n",
                    'git':"import os,sys\nfrom pathlib import Path\na=sys.argv[1:];Path(os.environ['EVENTS']).open('a').write('git '+str(a)+'\\n');sys.exit(1 if a[:2]==['diff','--cached'] else 9 if a[:1]==['push'] and os.environ['FAIL']=='push' else 0)\n",
                }.items():
                    p=d/name;p.write_text('#!'+sys.executable+'\n'+body);p.chmod(0o755)
                env=dict(os.environ,PATH=str(d)+os.pathsep+os.defpath,FAIL=fail,EVENTS=str(events),RESULTS_ROOT=str(results),INPUT_SKI_SHA='a'*40)
                run=subprocess.run(['/bin/bash','-e','-o','pipefail','-c',script],env=env,capture_output=True,text=True,timeout=10)
                log=events.read_text() if events.exists() else ''
                self.assertEqual(run.returncode==0,fail=='none',(run.stderr,run.stdout,log))
                if fail=='remote':self.assertEqual(log,'')
                if fail=='apply':self.assertNotIn("['commit'",log)
                if fail=='none':self.assertIn("['push', 'origin', 'HEAD:main']",log)


if __name__ == "__main__":
    unittest.main()
