"""Runtime contracts: actual non-cone sparse checkout and real CLI/tool probes."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from pipelines.workflow_runtime import RuntimeDefect, main, preflight

ROOT = Path(__file__).resolve().parents[1]
FC = ROOT / '.github/workflows/cross-country-final-climb-shadow.yml'
NC = ROOT / '.github/workflows/nordic-combined-site-data-update.yml'


class WorkflowRuntimeTests(unittest.TestCase):
    def test_missing_hugo_is_runtime_defect_and_retained_receipt(self):
        with tempfile.TemporaryDirectory() as d, patch('shutil.which', return_value=None):
            report = Path(d) / 'report.json'
            self.assertEqual(main(['--hugo-version', '0.134.1', '--report', str(report)]), 1)
            result = json.loads(report.read_text())
            self.assertEqual(result['failure_class'], 'runtime_defect')
            self.assertEqual(result['stage'], 'runtime_preflight')
            self.assertEqual(result['error_code'], 'required_runtime_unavailable')

    def test_wrong_hugo_version_and_nonextended_are_rejected(self):
        for version in ['hugo v0.134.2+extended linux/amd64', 'hugo v0.134.1 linux/amd64']:
            with self.subTest(version=version), patch('shutil.which', return_value='/toy/hugo'), patch(
                    'pipelines.workflow_runtime.run_check', return_value=version):
                with self.assertRaisesRegex(RuntimeDefect, 'expected Hugo'):
                    preflight(hugo_version='0.134.1')

    def test_official_hugo_release_build_hash_preserves_exact_version_guard(self):
        official = ('hugo v0.134.1-2f89169baa87a9db47e288b60705f4e99e21a945+extended '
                    'linux/amd64 BuildDate=2024-09-05T10:17:50Z VendorInfo=gohugoio')
        with patch('shutil.which', return_value='/toy/hugo'), patch(
                'pipelines.workflow_runtime.run_check', return_value=official):
            self.assertEqual(preflight(hugo_version='0.134.1')['status'], 'passed')
        for invalid in [official.replace('0.134.1-', '0.134.2-'),
                        official.replace('+extended', ''),
                        official.replace('2f89169baa87a9db47e288b60705f4e99e21a945', 'unknown'),
                        official.replace('0.134.1-', '0.134.10-')]:
            with self.subTest(invalid=invalid), patch('shutil.which', return_value='/toy/hugo'), patch(
                    'pipelines.workflow_runtime.run_check', return_value=invalid):
                with self.assertRaisesRegex(RuntimeDefect, 'expected Hugo'):
                    preflight(hugo_version='0.134.1')

    def test_actual_hugo_version_and_render(self):
        self.assertEqual(preflight(hugo_version='0.134.1')['status'], 'passed')
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            (root / 'content').mkdir(); (root / 'layouts/_default').mkdir(parents=True)
            (root / 'config.toml').write_text('baseURL="https://example.invalid/"\n')
            (root / 'content/probe.md').write_text('---\ntitle: Runtime\n---\nVisible runtime probe')
            (root / 'layouts/_default/single.html').write_text('{{ .Content }}')
            result = subprocess.run(['hugo', '--source', d, '--destination', str(root / 'public'),
                                     '--noBuildLock'], text=True, capture_output=True)
            self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
            self.assertIn('Visible runtime probe', (root / 'public/probe/index.html').read_text())

    def test_no_empty_preflight_and_no_hidden_pythonpath(self):
        with self.assertRaisesRegex(RuntimeDefect, 'at least one'):
            preflight()
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / 'entry.py'
            path.write_text('import argparse,os\nassert "PYTHONPATH" not in os.environ\nargparse.ArgumentParser().parse_args()\n')
            with patch.dict(os.environ, PYTHONPATH='/unavailable/full/checkout'):
                self.assertEqual(preflight(entrypoints=[path])['status'], 'passed')

    def test_missing_transitive_import_has_failure_receipt(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / 'entry.py'; path.write_text('import missing_runtime_dependency\n')
            report = Path(d) / 'report.json'
            self.assertEqual(main(['--python-entrypoint', str(path), '--report', str(report)]), 1)
            self.assertIn('missing_runtime_dependency', json.loads(report.read_text())['error'])

    def test_nc_setup_precedes_generation_and_full_suite_and_is_shared_with_ci(self):
        source = NC.read_text()
        setup = source.index('uses: ./.github/actions/setup-blog-test-runtime')
        for later in ['name: Verify cross-repository', 'name: Generate isolated', 'python3 -m unittest discover']:
            self.assertLess(setup, source.index(later))
        action = (ROOT / '.github/actions/setup-blog-test-runtime/action.yml').read_text()
        self.assertIn('hugo-version: "0.134.1"', action)
        self.assertIn('extended: true', action)
        self.assertIn('pipelines.workflow_runtime --hugo-version', action)
        self.assertIn('uses: ./.github/actions/setup-blog-test-runtime',
                      (ROOT / '.github/workflows/workflow-runtime-tests.yml').read_text())
        self.assertIn('${{ runner.temp }}/blog-test-runtime.json', source)

    def test_nc_site_only_recovery_can_disable_exact_downstream_dispatch(self):
        import ast
        import re
        source = NC.read_text()
        definition = source.split('      run_predictions:\n', 1)[1].split('      ski_ref:', 1)[0]
        parsed = dict(re.findall(r'^        (required|default|type): (.+)$', definition, re.M))
        self.assertEqual(parsed, {'required': 'true', 'default': 'true', 'type': 'boolean'})
        step = source.split('- name: Continue with guarded Nordic Combined predictions\n', 1)[1]
        step = step.split('\n      - name:', 1)[0]
        condition = re.search(r'^        if: (.+)$', step, re.M).group(1)
        tree = ast.parse(condition, mode='eval')
        self.assertEqual(ast.dump(tree.body),
                         ast.dump(ast.Attribute(value=ast.Name(id='inputs', ctx=ast.Load()),
                                                attr='run_predictions', ctx=ast.Load())))
        for value in (False, True):
            from types import SimpleNamespace
            admitted = eval(compile(tree, '<workflow if>', 'eval'), {'__builtins__': {}},
                            {'inputs': SimpleNamespace(run_predictions=value)})
            self.assertIs(admitted, value)
        self.assertIn('-f publish_predictions=true', step)
        # The new option guards only prediction continuation, never validation or site publication.
        self.assertEqual(source.count('if: inputs.run_predictions'), 1)
        self.assertLess(source.index('git push origin HEAD:main'), source.index('if: inputs.run_predictions'))

    def test_final_climb_preflight_precedes_any_plan_or_input_open(self):
        source = FC.read_text()
        pre = source.index('name: Preflight sparse Python entrypoints')
        self.assertLess(pre, source.index('name: Prepare immutable shadow parameters'))
        self.assertLess(pre, source.index('name: Build isolated Final Climb bundle'))
        self.assertIn('/pipelines/workflow_runtime.py', source)
        self.assertIn('${{ runner.temp }}/final-climb-runtime.json', source)



if __name__ == '__main__':
    unittest.main()
