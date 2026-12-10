"""Date propagation and notification controls; no production model execution."""
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TEAM = ROOT / '.github/workflows/cross-country-team-predictions.yml'

class RequestedPredictionDateTests(unittest.TestCase):
    def resolve(self, value):
        source = TEAM.read_text()
        program = source.split("python3 - <<'PYDATE'\n", 1)[1].split('          PYDATE', 1)[0]
        program = '\n'.join(line[10:] for line in program.splitlines())
        with tempfile.TemporaryDirectory() as directory:
            output, envfile = Path(directory)/'output', Path(directory)/'env'
            result = subprocess.run(['python3', '-c', program], env={**os.environ, 'LOGICAL_DATE_INPUT': value, 'GITHUB_OUTPUT':str(output), 'GITHUB_ENV':str(envfile)}, capture_output=True, text=True)
            return result, output.read_text() if output.exists() else '', envfile.read_text() if envfile.exists() else ''

    def test_explicit_date_shared_by_detection_output_and_r(self):
        result, output, env = self.resolve('2026-12-11')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(output, 'logical_date=2026-12-11\ndate_key=20261211\n')
        self.assertEqual(env, 'NORDIC_LOGICAL_DATE=2026-12-11\n')

    def test_invalid_dates_fail_before_outputs(self):
        for value in ['2026-02-30','20261211','2026-12-11; echo bad']:
            result, output, env = self.resolve(value)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual((output,env), ('',''))

    def test_default_is_utc_today(self):
        from datetime import datetime, timezone
        result, output, _ = self.resolve('')
        self.assertEqual(result.returncode, 0)
        self.assertIn('logical_date='+datetime.now(timezone.utc).date().isoformat(), output)

    def test_r_override_and_utc_default(self):
        import shutil
        if not shutil.which('Rscript'):
            self.skipTest('Rscript unavailable')
        for filename in ['race-picks-team-sprint.R','race-picks-relay.R']:
            with self.subTest(filename=filename):
                source = (ROOT/'content/post/cross-country/drafts'/filename).read_text()
                function = 'get_today_date <- function() {' + source.split('get_today_date <- function() {',1)[1].split('\n}',1)[0] + '\n}'
                program = function + '''
        Sys.setenv(NORDIC_LOGICAL_DATE="2026-12-11")
        stopifnot(as.character(get_today_date()) == "2026-12-11")
        Sys.setenv(NORDIC_LOGICAL_DATE="2026-02-30")
        stopifnot(inherits(try(get_today_date(),silent=TRUE),"try-error"))
        Sys.unsetenv("NORDIC_LOGICAL_DATE")
        stopifnot(get_today_date() == as.Date(format(Sys.time(),tz="UTC"),"%Y-%m-%d"))
        '''
                result=subprocess.run(['Rscript','-e',program],capture_output=True,text=True)
                self.assertEqual(result.returncode,0,result.stderr)
    def test_retention_is_four_explicit_team_csvs_without_history(self):
        source=TEAM.read_text()
        retained=source.split('      - name: Retain team prediction evidence',1)[1]
        csvs=[line.strip() for line in retained.splitlines() if '.csv' in line]
        self.assertEqual(len(csvs),4)
        for line in csvs:
            self.assertIn('/relay/excel365/startlist_team_sprint_races_',line)
            self.assertNotIn('*',line)
            self.assertNotIn('chrono',line)
        self.assertNotIn('/excel365/\n',retained)

    def test_optional_chain_and_notifications_preserve_defaults(self):
        source=TEAM.read_text()
        self.assertEqual(source.count('if: inputs.continue_prediction_chain != false'),2)
        self.assertIn('default: true\n        type: boolean',source)
        alpine=(ROOT/'.github/workflows/alpine-production-shadow.yml').read_text()
        self.assertIn("if: always() && (github.event_name != 'workflow_dispatch' || inputs.send_email != false)",alpine)
        self.assertIn('--sync-issues --send',alpine)
        self.assertIn('- name: Enforce retained shadow result\n        if: always()',alpine)

if __name__ == '__main__':
    unittest.main()
