"""Execute the actual hosted temp-file command without a Blog package."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
ROOT = Path(__file__).resolve().parents[1]

class StandaloneDetectTests(unittest.TestCase):
    def invoke(self, mode):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            tmp = root / 'runner-temp'; tmp.mkdir()
            script = tmp / 'weekly_recap_publication.py'
            shutil.copyfile(ROOT / 'pipelines/weekly_recap_publication.py', script)
            cwd = root / 'work/blog/blog'; cwd.mkdir(parents=True)
            ski = cwd / 'external/ski/elo/python'
            for sport in ('alpine', 'ski', 'skijump', 'biathlon'):
                if mode == 'missing' and sport == 'biathlon': continue
                d = '12/20/2026' if sport in ('alpine', 'skijump') else '12/13/2026'
                if mode == 'empty_week': d = '12/13/2026'
                if mode == 'corrupt' and sport == 'biathlon': d = 'bad-date'
                p = ski / sport / 'polars/excel365/races.csv'
                p.parent.mkdir(parents=True); p.write_text('Date,City\n'+d+',Fixture\n')
            out = tmp / 'github-output'
            env = dict(os.environ, GITHUB_OUTPUT=str(out), PYTHONDONTWRITEBYTECODE='1')
            env.pop('PYTHONPATH', None)
            r = subprocess.run([sys.executable, str(script), 'detect', '--ski-root', str(ski),
                '--logical-date', '2026-12-21'], cwd=cwd, env=env, capture_output=True,
                text=True, timeout=10)
            return r, out.read_text() if out.exists() else None

    def test_actual_temp_invocation_without_package(self):
        r, out = self.invoke('normal')
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(json.loads(r.stdout), dict(should_run='true', date_key='20261221', sports='alpine,skijump'))
        self.assertIn('sports=alpine,skijump\n', out)

    def test_empty_week_is_valid_no_work(self):
        r, out = self.invoke('empty_week')
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(json.loads(r.stdout)['should_run'], 'false')
        self.assertIn('should_run=false\n', out)

    def test_missing_and_corrupt_remain_fatal(self):
        for mode in ('missing', 'corrupt'):
            with self.subTest(mode=mode):
                r, out = self.invoke(mode)
                self.assertNotEqual(r.returncode, 0)
                self.assertIsNone(out)
                self.assertNotIn('ModuleNotFoundError', r.stderr)

    def test_workflow_still_pins_exact_script(self):
        source = (ROOT / '.github/workflows/weekly-recap.yml').read_text()
        block = source.split('- name: Detect Monday recap work', 1)[1].split('- name:', 1)[0]
        self.assertIn('?ref=${{ steps.source.outputs.blog_sha }}', block)
        self.assertIn('python3 "$RUNNER_TEMP/weekly_recap_publication.py" detect', block)
        self.assertNotIn('PYTHONPATH', block)
