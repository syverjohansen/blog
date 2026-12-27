"""Runtime contracts: actual non-cone sparse checkout and real CLI/tool probes."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

from pipelines.workflow_runtime import RuntimeDefect, main, preflight

ROOT = Path(__file__).resolve().parents[1]
FC = ROOT / '.github/workflows/cross-country-final-climb-shadow.yml'
NC = ROOT / '.github/workflows/nordic-combined-site-data-update.yml'
NEW_IMPORTS = ('cross_country_athlete_registry', 'cross_country_prediction_sources',
               'cross_country_archive_identity', 'cross_country_source_identity_curation')


def sparse_rules():
    text = FC.read_text().split('- name: Check out bounded ski runtime', 1)[1]
    block = text.split('sparse-checkout: |\n', 1)[1].split('\n\n', 1)[0]
    return '\n'.join(line.strip() for line in block.splitlines()) + '\n'


class SparseWorkflowRuntimeTests(unittest.TestCase):
    def test_actual_accepted_ski_entrypoints_in_actual_sparse_git_layout(self):
        # This fixture root contains ONLY the accepted source-code closure, never data.
        fixture = os.environ.get('RUNTIME_SKI_SOURCE')
        self.assertTrue(fixture, 'RUNTIME_SKI_SOURCE is required; do not silently skip sparse validation')
        expected = [Path(line[1:]) for line in sparse_rules().splitlines() if line.endswith('.py')]
        for path in expected:
            self.assertTrue((Path(fixture) / path).is_file(), path)
        with tempfile.TemporaryDirectory() as d:
            repo = Path(d)
            def git(*args):
                return subprocess.run(['git', '-C', d, *args], text=True, capture_output=True, check=True)
            git('init', '-q')
            for path in expected:
                target = repo / path; target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(Path(fixture) / path, target)
            git('add', '.')
            git('-c', 'user.name=Runtime fixture', '-c', 'user.email=fixture@example.invalid',
                'commit', '-qm', 'Accepted source-code-only runtime fixture')
            git('config', 'core.sparseCheckout', 'true')
            git('config', 'core.sparseCheckoutCone', 'false')
            pattern = repo / '.git/info/sparse-checkout'
            entries = [repo / 'elo/python/ski/polars' / (name + '.py') for name in
                       ['cross_country_final_climb_contract', 'cross_country_final_climb_inputs']]
            def checkout(rules):
                pattern.write_text(rules); git('read-tree', '-mu', 'HEAD')
            old = '\n'.join(line for line in sparse_rules().splitlines()
                            if not any(name + '.py' in line for name in NEW_IMPORTS)) + '\n'
            checkout(old)
            with self.assertRaisesRegex(RuntimeDefect, 'cross_country_athlete_registry'):
                preflight(entrypoints=entries)
            checkout(sparse_rules())
            self.assertEqual(preflight(entrypoints=entries)['status'], 'passed')
            self.assertEqual(git('config', '--get', 'core.sparseCheckout').stdout.strip(), 'true')
            # Each newly required transitive module is necessary; no full-tree fallback.
            for name in NEW_IMPORTS:
                with self.subTest(omitted=name):
                    checkout('\n'.join(line for line in sparse_rules().splitlines()
                                       if not line.endswith('/' + name + '.py')) + '\n')
                    with self.assertRaisesRegex(RuntimeDefect, name):
                        preflight(entrypoints=entries)
            checkout(sparse_rules())
            self.assertFalse(list(repo.rglob('*.csv')))


if __name__ == '__main__':
    unittest.main()
