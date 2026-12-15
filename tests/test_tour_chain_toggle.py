"""Tour continuation control; synthetic commands only, no Actions dispatch."""
from pathlib import Path
import os
import subprocess
import tempfile
import unittest

import yaml

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / '.github/workflows/cross-country-tour-shadow.yml'


class TourChainToggleTests(unittest.TestCase):
    def setUp(self):
        self.doc = yaml.load(WORKFLOW.read_text(), Loader=yaml.BaseLoader)
        self.steps = self.doc['jobs']['shadow']['steps']
        self.chain = next(s for s in self.steps if s.get('name') == 'Continue with Final Climb predictions')

    def enabled(self, event, value=None):
        # Evaluate only the actual supported expression; unknown edits fail closed.
        expression = self.chain['if']
        self.assertEqual(expression, "github.event_name != 'workflow_dispatch' || inputs.run_final_climb != false")
        expression = expression.replace('github.event_name', 'event').replace('inputs.run_final_climb', 'value')
        return eval(expression.replace('||', 'or').replace('false', 'False'),
                    {'__builtins__': {}}, {'event': event, 'value': value})

    def run_chain(self, event, value=None):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            gh = root / 'gh'
            gh.write_text('#!/bin/sh\nprintf "%s\\n" "$@" > "$CALL_RECEIPT"\n')
            gh.chmod(0o700)
            receipt = root / 'called.txt'
            if self.enabled(event, value):
                command = self.chain['run'].replace('${{ github.token }}', 'synthetic')
                self.assertNotIn('${{', command)
                subprocess.run(['bash', '-eu', '-c', command], check=True, timeout=5,
                               env={**os.environ, 'PATH': directory + os.pathsep + os.environ['PATH'],
                                    'CALL_RECEIPT': str(receipt), 'GITHUB_REPOSITORY': 'fixture/repo'})
            return receipt.read_text().splitlines() if receipt.exists() else []

    def test_input_is_explicit_default_true_boolean(self):
        field = self.doc['on']['workflow_dispatch']['inputs']['run_final_climb']
        self.assertEqual(field['type'], 'boolean')
        self.assertEqual(field['default'], 'true')
        self.assertEqual(field['required'], 'true')

    def test_manual_false_never_calls_downstream_command(self):
        self.assertEqual(self.run_chain('workflow_dispatch', False), [])

    def test_manual_true_and_omitted_preserve_exact_command(self):
        expected = ['workflow', 'run', 'cross-country-final-climb-shadow.yml',
                    '--repo', 'fixture/repo', '--ref', 'main', '-f', 'ski_ref=main']
        for value in (True, None):
            with self.subTest(value=value):
                self.assertEqual(self.run_chain('workflow_dispatch', value), expected)

    def test_nonmanual_behavior_preserved_without_new_schedule(self):
        self.assertNotIn('schedule', self.doc['on'])
        for event in ('schedule', 'workflow_run'):
            with self.subTest(event=event):
                self.assertTrue(self.enabled(event, False))

    def test_toggle_only_guards_continuation(self):
        references = [(s.get('name'), str(s)) for s in self.steps if 'run_final_climb' in str(s)]
        self.assertEqual([name for name, _ in references], ['Continue with Final Climb predictions'])
        for name in ('Validate Tour shadow workbooks and manifest', 'Enforce publication lock',
                     'Install validated Tour candidate', 'Publish validated Tour predictions'):
            step = next(s for s in self.steps if s.get('name') == name)
            self.assertEqual(step['if'], "steps.bundle.outputs.has_work == 'true'")
        imports = next(s for s in self.steps if s.get('name') == 'Verify Tour input entrypoint imports')
        self.assertNotIn('if', imports)
        bundle = next(s for s in self.steps if s.get('name') == 'Inspect Tour bundle decision')
        self.assertIn('"no_work"', bundle['run'])


if __name__ == '__main__':
    unittest.main()
