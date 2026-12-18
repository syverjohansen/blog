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
        shared = [line.strip() for line in self.text.splitlines() if line.strip().startswith('/elo/python/ski/polars/')]
        self.assertEqual(shared, [
            '/elo/python/ski/polars/cross_country_athlete_registry.py',
            '/elo/python/ski/polars/cross_country_prediction_sources.py',
        ])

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



class BiathlonRegistryWorkflowTests(unittest.TestCase):
    """Execute embedded normal workflow shell/verifier on tiny local Git inputs."""
    PATHS = (
        'elo/python/biathlon/polars/excel365/athlete_registry.csv',
        'elo/python/biathlon/polars/ibu_identity_aliases.csv',
        'elo/python/biathlon/polars/biathlon_registry_identity.py',
        'elo/python/biathlon/polars/biathlon_athlete_registry.py',
        'elo/python/biathlon/polars/biathlon_additive_result_adapter.py',
        'elo/python/biathlon/polars/biathlon_results_update.py',
        'elo/python/ski/polars/cross_country_athlete_registry.py',
        'elo/python/ski/polars/cross_country_prediction_sources.py',
    )

    def setUp(self):
        import json, os, subprocess, tempfile
        self.json, self.os, self.subprocess = json, os, subprocess
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.base = Path(self.tmp.name).resolve()
        self.workspace = self.base / 'workspace'
        self.root = self.workspace / 'external/ski'
        self.root.mkdir(parents=True)
        self.temp = self.base / 'runner-temp'
        self.temp.mkdir()
        self.text = WORKFLOW.read_text()
        self.git('init', '-q')
        self.git('config', 'user.email', 'fixture@example.invalid')
        self.git('config', 'user.name', 'Fixture')
        for relative in self.PATHS:
            path = self.root / relative
            path.parent.mkdir(parents=True, exist_ok=True)
            source = '# fictional source\n' if path.suffix == '.py' else 'fictional,registry\n'
            if relative.endswith('/biathlon_results_update.py'):
                source = "parser.add_argument('--athlete-registry')\nparser.add_argument('--identity-source-role')\n"
            path.write_text(source)
        self.git('add', '.')
        self.git('commit', '-qm', 'Fictional accepted sources')
        self.sha = self.git('rev-parse', 'HEAD')
        self.receipt = self.temp / 'biathlon-registry-authority.json'
        self.env = {**os.environ, 'SKI_SHA': self.sha, 'RUNNER_TEMP': str(self.temp),
                    'GITHUB_WORKSPACE': str(self.workspace), 'UPDATER_OUTCOME': 'success',
                    'GIT_NO_LAZY_FETCH': '1', 'GIT_ALLOW_PROTOCOL': '', 'GIT_TERMINAL_PROMPT': '0'}

    def git(self, *args):
        return self.subprocess.check_output(['git', '-C', str(self.root), *args], stderr=self.subprocess.PIPE).decode().strip()

    def section(self, name):
        return self.text.split('      - name: ' + name + '\n', 1)[1].split('\n      - ', 1)[0]

    def run_step(self, name, **extra):
        import textwrap
        script = textwrap.dedent(self.section(name).split('        run: |\n', 1)[1])
        script = script.replace('${{ steps.parameters.outputs.as_of }}', '2026-12-17')
        script = script.replace('${{ steps.parameters.outputs.results_root }}', str(self.temp / 'results'))
        return self.subprocess.run(['bash', '-e', '-o', 'pipefail', '-c', script],
                                   env={**self.env, **extra}, cwd=self.root / 'elo/python/biathlon/polars',
                                   capture_output=True, text=True, timeout=10)

    def precheck(self):
        return self.run_step('Pin accepted registry identity authority')

    def postcheck(self, outcome='success'):
        return self.run_step('Verify registry authority after updater', UPDATER_OUTCOME=outcome)

    def make_uv(self):
        executable = self.base / 'uv'
        executable.write_text('#!/usr/bin/env python3\nimport json,os,sys\nfrom pathlib import Path\nPath(os.environ["ARGV_LOG"]).write_text(json.dumps(sys.argv[1:]))\nraise SystemExit(int(os.environ.get("UV_EXIT","0")))\n')
        executable.chmod(0o755)
        return {'PATH': str(self.base) + self.os.pathsep + self.env['PATH'], 'ARGV_LOG': str(self.base / 'argv.json')}

    def test_exact_eight_accepted_tree_and_byte_pins_and_outside_output_root(self):
        self.assertEqual(self.precheck().returncode, 0)
        document = self.json.loads(self.receipt.read_text())
        self.assertEqual(set(document['files']), set(self.PATHS))
        self.assertEqual(document['ski_commit'], self.sha)
        self.assertEqual(document['source_role'], 'accepted_individual_updater')
        self.assertFalse((self.temp / 'results').exists())
        self.assertEqual(self.postcheck().returncode, 0)
        after = self.json.loads(self.receipt.with_name('biathlon-registry-authority.after.json').read_text())
        self.assertEqual(after['files'], document['files'])
        self.assertTrue(after['updater_succeeded'])

    def test_each_changed_input_rejects_before_provider_or_receipt(self):
        for relative in self.PATHS:
            path = self.root / relative
            old = path.read_bytes()
            path.write_bytes(old + b'# drift')
            result = self.precheck()
            self.assertNotEqual(result.returncode, 0, relative)
            self.assertFalse(self.receipt.exists())
            path.write_bytes(old)

    def test_missing_untracked_symlink_and_wrong_revision_hold(self):
        path = self.root / self.PATHS[0]
        old = path.read_bytes()
        path.unlink()
        self.assertNotEqual(self.precheck().returncode, 0)
        target = self.base / 'outside.csv'
        target.write_bytes(old)
        path.symlink_to(target)
        self.assertNotEqual(self.precheck().returncode, 0)
        path.unlink()
        path.write_bytes(old)
        self.git('rm', '--cached', self.PATHS[0])
        self.git('commit', '-qm', 'No longer tracked')
        self.env['SKI_SHA'] = self.git('rev-parse', 'HEAD')
        self.assertNotEqual(self.precheck().returncode, 0)
        self.env['SKI_SHA'] = '0' * 40
        self.assertNotEqual(self.precheck().returncode, 0)

    def test_accepted_older_command_without_flags_rejects(self):
        path = self.root / 'elo/python/biathlon/polars/biathlon_results_update.py'
        path.write_text('# accepted older source without registry flags\n')
        self.git('add', str(path))
        self.git('commit', '-qm', 'Older parser fixture')
        self.env['SKI_SHA'] = self.git('rev-parse', 'HEAD')
        result = self.precheck()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn('merged source required', result.stderr)
        self.assertFalse(self.receipt.exists())

    def test_postcheck_failure_blocks_seal_and_all_publication(self):
        self.assertEqual(self.precheck().returncode, 0)
        self.assertEqual(self.run_step('Acquire finalized IBU results and rebuild ratings', **self.make_uv(), USE_REGISTRY_IDENTITY='true').returncode, 0)
        path = self.root / self.PATHS[2]
        path.write_text('# changed source')
        self.assertNotEqual(self.postcheck().returncode, 0)
        failed = self.json.loads(self.receipt.with_name('biathlon-registry-authority.after.json').read_text())
        self.assertEqual(failed['status'], 'postcheck_failed')
        self.assertTrue(failed['updater_succeeded'])
        seal = self.section('Seal validated accepted biathlon results')
        self.assertIn("success() && steps.results_update.outcome == 'success'", seal)
        self.assertIn("steps.registry_postcheck.outcome == 'success'", seal)
        for name in ['Publish validated accepted biathlon data', 'Publish validated biathlon site artifacts']:
            self.assertNotIn('always()', self.section(name))
            self.assertNotIn('continue-on-error:', self.section(name))
        self.assertLess(self.text.index('name: Verify registry authority after updater'), self.text.index('name: Seal validated accepted biathlon results'))

    def test_updater_failure_stays_failed_when_finalizer_passes(self):
        self.assertEqual(self.precheck().returncode, 0)
        result = self.run_step('Acquire finalized IBU results and rebuild ratings', **self.make_uv(), USE_REGISTRY_IDENTITY='true', UV_EXIT='7')
        self.assertEqual(result.returncode, 7)
        self.assertEqual(self.postcheck('failure').returncode, 0)
        after = self.json.loads(self.receipt.with_name('biathlon-registry-authority.after.json').read_text())
        self.assertEqual(after['updater_outcome'], 'failure')
        self.assertFalse(after['updater_succeeded'])
        self.assertNotIn('continue-on-error:', self.section('Acquire finalized IBU results and rebuild ratings'))
        self.assertIn("steps.results_update.outcome == 'success'", self.section('Seal validated accepted biathlon results'))

    def test_finalizer_requires_completed_precheck_and_initialized_bindings(self):
        condition = self.section('Verify registry authority after updater').split('        env:', 1)[0]
        self.assertIn("always() && inputs.use_registry_identity == true && steps.registry_precheck.outcome == 'success'", condition)
        self.assertNotEqual(self.postcheck().returncode, 0)
        self.assertFalse(self.receipt.with_name('biathlon-registry-authority.after.json').exists())
        self.assertEqual(self.precheck().returncode, 0)
        document = self.json.loads(self.receipt.read_text())
        document['status'] = 'running'
        self.receipt.write_text(self.json.dumps(document))
        self.assertNotEqual(self.postcheck().returncode, 0)

    def test_default_old_argv_and_enabled_exact_pair(self):
        uv = self.make_uv()
        for enabled in ['false', 'true']:
            result = self.run_step('Acquire finalized IBU results and rebuild ratings', **uv, USE_REGISTRY_IDENTITY=enabled)
            self.assertEqual(result.returncode, 0, result.stderr)
            argv = self.json.loads((self.base / 'argv.json').read_text())
            expected = ['run', '--isolated', '--python', '3.12', '--with', 'polars==0.20.31', '--with', 'pandas==2.2.3', '--with', 'numpy==2.1.1', 'python', 'biathlon_results_update.py', '--as-of', '2026-12-17', '--output-root', str(self.temp / 'results'), '--allow-network', '--apply']
            if enabled == 'true':
                expected += ['--athlete-registry', 'excel365/athlete_registry.csv', '--identity-source-role', 'accepted_individual_updater']
            self.assertEqual(argv, expected)
        block = self.text.split('      use_registry_identity:', 1)[1].split('      run_season_close:', 1)[0]
        self.assertIn('default: false', block)
        self.assertIn('if: inputs.use_registry_identity == true', self.section('Pin accepted registry identity authority'))

    def test_receipt_tamper_and_missing_updater_outcome_reject(self):
        self.assertEqual(self.precheck().returncode, 0)
        document = self.json.loads(self.receipt.read_text())
        document['files'][self.PATHS[0]]['sha256'] = '0' * 64
        self.receipt.write_text(self.json.dumps(document))
        self.assertNotEqual(self.postcheck().returncode, 0)
        self.receipt.unlink()
        self.assertEqual(self.precheck().returncode, 0)
        self.assertNotEqual(self.postcheck('').returncode, 0)

    def retain(self, pre='success', updater='success', post='success'):
        return self.run_step('Retain registry authority within results evidence',
            RESULTS_ROOT=str(self.temp / 'results'), PRECHECK_OUTCOME=pre,
            UPDATER_OUTCOME=updater, POSTCHECK_OUTCOME=post)

    def existing_results(self):
        root = self.temp / 'results'
        (root / 'adapter').mkdir(parents=True)
        (root / 'report.json').write_text('{"status":"fixture"}\n')
        (root / 'adapter/identity_map.csv').write_text('IBUId,ID\nfixture,42\n')
        return {path.relative_to(root).as_posix(): path.read_bytes() for path in root.rglob('*') if path.is_file()}

    def archive(self):
        import zipfile
        # The action receives ONE directory; preserve its relative member names.
        section = self.section('Upload biathlon results and identity evidence')
        path_line = next(line.strip() for line in section.splitlines() if line.strip().startswith('path:'))
        self.assertEqual(path_line, 'path: ${{ steps.parameters.outputs.results_root }}/')
        root = self.temp / 'results'
        zipped = self.base / 'logical-results.zip'
        with zipfile.ZipFile(zipped, 'w') as stream:
            for path in root.rglob('*'):
                if path.is_file():
                    stream.write(path, path.relative_to(root).as_posix())
        with zipfile.ZipFile(zipped) as stream:
            return {name: stream.read(name) for name in stream.namelist()}

    def test_existing_artifact_retains_single_legacy_root(self):
        section = self.section('Upload biathlon results and identity evidence')
        self.assertIn('if: always()', section)
        self.assertIn('          path: ${{ steps.parameters.outputs.results_root }}/\n', self.text)
        self.assertNotIn('${{ runner.temp }}/biathlon-registry-authority', section)
        self.assertNotIn('path: |', section)
        self.assertIn('biathlon-results-${{ steps.parameters.outputs.as_of }}-${{ github.run_id }}', section)
        self.assertEqual(self.text.count('python biathlon_results_update.py'), 1)
        evidence = self.section('Retain registry authority within results evidence')
        self.assertIn("always() && inputs.use_registry_identity == true && steps.parameters.outcome == 'success'", evidence)
        self.assertLess(self.text.index('name: Verify registry authority after updater'), self.text.index('name: Retain registry authority within results evidence'))
        self.assertLess(self.text.index('name: Retain registry authority within results evidence'), self.text.index('name: Seal validated accepted biathlon results'))

    def test_disabled_archive_has_exact_original_members_and_bytes(self):
        originals = self.existing_results()
        self.assertEqual(self.archive(), originals)
        self.assertNotIn('registry-identity-authority', self.archive())
        self.assertIn('inputs.use_registry_identity == true', self.section('Retain registry authority within results evidence'))

    def test_enabled_archive_preserves_legacy_layout_and_adds_nested_receipts(self):
        self.assertEqual(self.precheck().returncode, 0)
        self.assertFalse((self.temp / 'results').exists())
        originals = self.existing_results()
        self.assertEqual(self.postcheck().returncode, 0)
        self.assertEqual(self.retain().returncode, 0)
        members = self.archive()
        self.assertEqual({name: members[name] for name in originals}, originals)
        expected = {'registry-identity-authority/before.json', 'registry-identity-authority/after.json', 'registry-identity-authority/outcomes.json'}
        self.assertEqual(set(members) - set(originals), expected)
        self.assertEqual(members['registry-identity-authority/before.json'], self.receipt.read_bytes())
        self.assertEqual(members['registry-identity-authority/after.json'], self.receipt.with_name('biathlon-registry-authority.after.json').read_bytes())
        self.assertFalse(any(name.startswith('results/') or name.startswith('biathlon-results-update/') for name in members))

    def test_updater_failure_archive_retains_root_members_and_failed_outcome(self):
        self.assertEqual(self.precheck().returncode, 0)
        update = self.run_step('Acquire finalized IBU results and rebuild ratings', **self.make_uv(), USE_REGISTRY_IDENTITY='true', UV_EXIT='7')
        self.assertEqual(update.returncode, 7)
        originals = self.existing_results()
        self.assertEqual(self.postcheck('failure').returncode, 0)
        self.assertEqual(self.retain(updater='failure').returncode, 0)
        members = self.archive()
        self.assertEqual({name: members[name] for name in originals}, originals)
        outcome = self.json.loads(members['registry-identity-authority/outcomes.json'])
        self.assertEqual(outcome['step_outcomes']['UPDATER_OUTCOME'], 'failure')
        after = self.json.loads(members['registry-identity-authority/after.json'])
        self.assertFalse(after['updater_succeeded'])
        self.assertNotIn('continue-on-error:', self.section('Retain registry authority within results evidence'))
        self.assertIn("success() && steps.results_update.outcome == 'success'", self.section('Seal validated accepted biathlon results'))

    def test_precheck_failure_archive_contains_only_truthful_final_evidence(self):
        (self.root / self.PATHS[0]).unlink()
        self.assertNotEqual(self.precheck().returncode, 0)
        self.assertFalse(self.receipt.exists())
        self.assertFalse((self.temp / 'results').exists())
        self.assertEqual(self.retain(pre='failure', updater='skipped', post='skipped').returncode, 0)
        members = self.archive()
        self.assertEqual(set(members), {'registry-identity-authority/outcomes.json'})
        outcome = self.json.loads(next(iter(members.values())))
        self.assertEqual(outcome['copied_receipts'], {})
        self.assertEqual(outcome['step_outcomes'], {'PRECHECK_OUTCOME':'failure', 'UPDATER_OUTCOME':'skipped', 'POSTCHECK_OUTCOME':'skipped'})
        self.assertTrue(outcome['evidence_only'])
        self.assertNotIn('status', outcome)

    def test_evidence_conflict_fails_without_changing_reports_or_bypassing_seal(self):
        self.assertEqual(self.precheck().returncode, 0)
        originals = self.existing_results()
        self.assertEqual(self.postcheck().returncode, 0)
        reserved = self.temp / 'results/registry-identity-authority'
        reserved.mkdir()
        marker = reserved / 'before.json'
        marker.write_bytes(b'preexisting evidence must not be replaced')
        result = self.retain()
        self.assertNotEqual(result.returncode, 0)
        members = self.archive()
        self.assertEqual({name: members[name] for name in originals}, originals)
        self.assertEqual(marker.read_bytes(), b'preexisting evidence must not be replaced')
        self.assertNotIn('continue-on-error:', self.section('Retain registry authority within results evidence'))
        self.assertIn('success()', self.section('Seal validated accepted biathlon results'))

    def test_evidence_step_rejects_running_or_uninitialized_outcomes_before_root_creation(self):
        for values in [('success','running','skipped'), ('','skipped','skipped')]:
            result = self.retain(*values)
            self.assertNotEqual(result.returncode, 0)
            self.assertFalse((self.temp / 'results').exists())

if __name__ == "__main__":
    unittest.main()

