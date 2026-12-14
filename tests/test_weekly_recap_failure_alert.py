"""Actual notifier with stub SMTP; no external email or workflow execution."""
import importlib.util
import io
import json
from pathlib import Path
import smtplib
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from unittest import mock

import yaml

ROOT = Path(__file__).resolve().parents[1]
SCRIPTS = ROOT / '.github/scripts'
sys.path.insert(0, str(SCRIPTS))
spec = importlib.util.spec_from_file_location('weekly_recap_failure_alert', SCRIPTS / 'weekly_recap_failure_alert.py')
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)


class RecapFailureAlertTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.evidence = self.root / 'evidence'
        self.evidence.mkdir()
        self.output = self.root / 'status.json'
        self.kwargs = dict(evidence=self.evidence, output=self.output,
                           repo='syverjohansen/blog', run_id='123', attempt='1',
                           logical_date='2026-12-07', address='fixture@example.invalid', password='fixture-password')

    def report(self):
        (self.evidence / 'results-receipts.json').write_text(json.dumps({
            'schema_id': 'nordicnumbers.weekly-recap-results/v1', 'logical_date': '2026-12-07',
            'receipts': {'alpine': {'status': 'failure'}, 'biathlon': {'status': 'failure'},
                         'cross-country': {'status': 'success'}, 'skijump': {'status': 'success'}}}))

    def test_actual_send_retains_pending_then_confirmed_and_names_blocking_sports(self):
        self.report()
        def sent(**kwargs):
            self.assertEqual('pending', json.loads(self.output.read_text())['status'])
            self.assertIn('Alpine: failure', kwargs['text_body'])
            self.assertIn('Biathlon: failure', kwargs['text_body'])
            self.assertIn('/runs/123/attempts/1', kwargs['text_body'])
            self.assertIn('Publication is not confirmed', kwargs['text_body'])
        with mock.patch.object(m, 'send_digest', side_effect=sent) as send:
            self.assertEqual(0, m.notify(**self.kwargs))
        send.assert_called_once()
        self.assertEqual('smtp_submission_confirmed', json.loads(self.output.read_text())['delivery'])

    def test_failed_preflight_is_labeled_diagnostic_with_stubbed_SMTP(self):
        self.report()
        with mock.patch.object(m, 'send_digest') as send:
            self.assertEqual(0, m.notify(**self.kwargs, preflight_only=True))
        self.assertIn('preflight failed', send.call_args.kwargs['subject'])
        self.assertIn('does not generate or publish', send.call_args.kwargs['text_body'])
        self.assertNotIn('The weekly recap workflow failed.', send.call_args.kwargs['text_body'])
        self.assertTrue(json.loads(self.output.read_text())['preflight_only'])
        default = m.message(self.evidence, 'syverjohansen/blog', '123', '1', '2026-12-07')
        self.assertEqual(default, m.message(self.evidence, 'syverjohansen/blog', '123', '1', '2026-12-07', False))

    def test_missing_or_corrupt_results_still_sends_generic_failure(self):
        for value in (None, '[]', '{', '{"schema_id":"wrong"}'):
            with self.subTest(value=value):
                p = self.evidence / 'results-receipts.json'
                if value is not None: p.write_text(value)
                with mock.patch.object(m, 'send_digest') as send:
                    self.assertEqual(0, m.notify(**self.kwargs))
                self.assertIn('Detailed results evidence was unavailable', send.call_args.kwargs['text_body'])
                self.assertEqual('unavailable', json.loads(self.output.read_text())['collection'])

    def test_terminal_upstream_conclusions_preserve_all_sport_details(self):
        for conclusion in ('cancelled', 'timed_out', 'neutral', 'skipped',
                           'action_required', 'stale', 'startup_failure'):
            with self.subTest(conclusion=conclusion):
                self.report()
                path = self.evidence / 'results-receipts.json'
                report = json.loads(path.read_text())
                report['receipts']['biathlon']['status'] = conclusion
                path.write_text(json.dumps(report))
                with mock.patch.object(m, 'send_digest') as send:
                    self.assertEqual(0, m.notify(**self.kwargs))
                self.assertIn('Biathlon: ' + conclusion, send.call_args.kwargs['text_body'])
                self.assertIn('Cross-country: success', send.call_args.kwargs['text_body'])
                self.assertEqual('complete', json.loads(self.output.read_text())['collection'])

    def test_smtp_failure_and_receipt_io_do_not_expose_server_body(self):
        original = m.retain
        def write(path, status):
            if status['status'] != 'pending': raise OSError('private-path-in-fixture')
            original(path, status)
        out = io.StringIO()
        with redirect_stdout(out), mock.patch.object(m, 'retain', side_effect=write), \
                mock.patch.object(m, 'send_digest', side_effect=smtplib.SMTPException('secret-server-fixture')):
            self.assertEqual(1, m.notify(**self.kwargs))
        self.assertNotIn('secret-server-fixture', out.getvalue())
        self.assertNotIn('private-path-in-fixture', out.getvalue())
        self.assertEqual('pending', json.loads(self.output.read_text())['status'])

    def test_pending_receipt_io_prevents_send_and_final_io_does_not_retry(self):
        with mock.patch.object(m, 'retain', side_effect=OSError()), mock.patch.object(m, 'send_digest') as send:
            self.assertEqual(1, m.notify(**self.kwargs))
            send.assert_not_called()
        original = m.retain
        def write(path, status):
            if status['status'] == 'sent': raise OSError()
            original(path, status)
        with mock.patch.object(m, 'retain', side_effect=write), mock.patch.object(m, 'send_digest') as send:
            self.assertEqual(0, m.notify(**self.kwargs))
            send.assert_called_once()

    def test_workflow_independent_failure_job_and_status_retained_on_send_failure(self):
        workflow = yaml.safe_load((ROOT / '.github/workflows/weekly-recap.yml').read_text())
        job = workflow['jobs']['notify-failure']
        self.assertEqual({'dependency-readiness','recap-and-publish'},set(job['needs']))
        self.assertIn('always()',job['if'])
        self.assertIn("needs.dependency-readiness.result == 'failure'",job['if'])
        self.assertIn("needs.recap-and-publish.result == 'failure'",job['if'])
        self.assertEqual('read', job['permissions']['contents'])
        self.assertEqual('always()', job['steps'][-1]['if'])
        self.assertIn('github.run_attempt', job['steps'][-1]['with']['name'])
        self.assertIn('/.github/scripts/fantasyxc_roster_digest.py', job['steps'][0]['with']['sparse-checkout'])
        self.assertNotIn('continue-on-error', job['steps'][2])
        self.assertTrue(job['steps'][1]['continue-on-error'])
        for step in job['steps']:
            if 'run' in step:
                subprocess.run(['bash', '-n'], input=step['run'], text=True, capture_output=True, check=True)


if __name__ == '__main__':
    unittest.main()
