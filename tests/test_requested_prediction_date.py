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

    def test_all_component_hold_notifies_unknown_counts_from_clean_cli(self):
        """Intentional unavailable sections are not missing identity evidence."""
        import importlib.util
        import json
        import sys
        from unittest.mock import patch
        spec = importlib.util.spec_from_file_location('component_notice_digest', ROOT/'.github/scripts/daily_results_digest.py')
        module = importlib.util.module_from_spec(spec)
        with patch.object(sys, 'path', [str(ROOT/'.github/scripts'), *sys.path]):
            spec.loader.exec_module(module)
        event = {'Sex':'M','Distance':'Super G','Date':'12/11/2026','Startlist':'https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=999'}
        scope = {'schema_version':'nordicnumbers.alpine-prediction-component-scope/v1',
                 'logical_date':'2026-12-11','status':'unavailable',
                 'original_scheduled_events':[event], 'selected_scheduled_events':[],
                 'pending_rating_events':[{**event,'reason':'dependent_rating_component_pending','native_field_status':'not_acquired'}],
                 'rating_components':[{'sex':'M','season':2027,'reasons':['identity_pending']}],
                 'native_counts_for_unacquired_sections':None,'accepted_histories_modified':False,
                 'ledger_git_oid':'a'*40,'ledger_sha256':'b'*64,'original_schedule_sha256':'c'*64}
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);source=root/'scope';source.mkdir();path=source/'scope.json';path.write_text(json.dumps(scope))
            args=['--sport','alpine','--as-of','2026-12-11','--status','unavailable',
                  '--phase','predictions','--expected-evidence',str(path),
                  '--root',str(source),'--output',str(root/'notice')]
            env={**os.environ,'PYTHONPATH':'','GITHUB_REPOSITORY':'fixture/repo','GITHUB_RUN_ID':'1',
                 'FANTASYXC_EMAIL_ADDRESS':'fixture@example.invalid','FANTASYXC_SMTP_PASSWORD':'synthetic'}
            result=subprocess.run([sys.executable,str(ROOT/'.github/scripts/daily_results_digest.py'),*args],
                                  cwd=ROOT,env=env,capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr)
            self.assertEqual(json.loads((root/'notice/notification-status.json').read_text())['collection'],'complete')
            with patch.object(sys,'argv',['digest',*args,'--send']),patch.dict(os.environ,env),patch.object(module,'send_digest') as email:
                module.main()
                email.assert_called_once()
                body=email.call_args.kwargs['text_body']
                self.assertIn('athlete counts and probabilities are unknown',body)
                self.assertIn('dependent_rating_component_pending',body)
                self.assertNotIn('EVIDENCE INCOMPLETE',body)
            bad={**scope,'selected_scheduled_events':[event]};path.write_text(json.dumps(bad))
            with self.assertRaises(ValueError):
                module.validate_expected_identity_evidence([path],required_alpine=True)

if __name__ == '__main__':
    unittest.main()
