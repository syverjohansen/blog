"""Offline storage/workflow controls; no real key, provider request or GitHub write."""
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

import yaml
from pipelines import odds_github_archive as m

RECIPIENT = 'age1' + 'q' * 58  # Structural fixture only; real age validates its checksum.


class GithubArchiveTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.private = self.root / 'private'
        self.private.mkdir(mode=0o700)
        self.member = self.private / 'response.json'
        self.member.write_text('{"invented-private-response":true}')
        self.member.chmod(0o600)

    def test_rolling_profile_is_bounded_and_stops_at_entitlement_expiry(self):
        adapter = self.member
        value = m.profile(adapter, datetime(2026, 12, 6, 21, tzinfo=timezone.utc))
        self.assertEqual('2026-12-06T00:00:00Z', value['window_start_utc'])
        self.assertEqual('2026-12-13T00:00:00Z', value['window_end_utc'])
        self.assertEqual((13, 10), (value['max_request_attempts'], value['max_priced_races']))
        self.assertEqual(hashlib.sha256(adapter.read_bytes()).hexdigest(), value['adapter_sha256'])
        self.assertEqual('2027-04-01T00:00:00Z', m.profile(adapter, datetime(2027, 3, 30, tzinfo=timezone.utc))['window_end_utc'])
        for now in (datetime(2027, 4, 1, tzinfo=timezone.utc), datetime(2026, 12, 6)):
            with self.assertRaises(ValueError):
                m.profile(adapter, now)

    def test_links_permissions_and_oversize_reject_before_encryption(self):
        for kind in ('symlink', 'hardlink', 'permissions', 'size', 'directory'):
            with self.subTest(kind=kind), tempfile.TemporaryDirectory() as t:
                root = Path(t)
                p = root / 'sample'
                p.write_bytes(b'private')
                p.chmod(0o600)
                if kind == 'symlink': (root / 'alias').symlink_to(p)
                elif kind == 'hardlink': os.link(p, root / 'alias')
                elif kind == 'permissions': p.chmod(0o644)
                elif kind == 'directory': root.chmod(0o755)
                with mock.patch.object(m, 'MAX_INPUT', 1 if kind == 'size' else m.MAX_INPUT):
                    with self.assertRaises(ValueError): m.inventory(root)

    def fake_age(self, args, **kwargs):
        self.assertEqual(subprocess.DEVNULL, kwargs['stderr'])
        self.assertNotIn('ODDS_API_KEY', kwargs['env'])
        self.assertNotIn('GH_TOKEN', kwargs['env'])
        Path(args[args.index('-o') + 1]).write_bytes(b'FAKE-CIPHERTEXT-FIXTURE')

    def test_encryption_chunks_manifest_and_no_plaintext_outputs(self):
        destination = self.root / 'sealed'
        with mock.patch.dict(os.environ, {'ODDS_API_KEY': 'fixture-secret', 'GH_TOKEN': 'fixture-token'}), \
                mock.patch.object(m.subprocess, 'run', side_effect=self.fake_age), \
                mock.patch.object(m, 'CHUNK', 7):
            result = m.seal(self.private, destination, RECIPIENT)
        combined = b''.join((destination / part['file']).read_bytes() for part in result['parts'])
        self.assertEqual(b'FAKE-CIPHERTEXT-FIXTURE', combined)
        self.assertEqual(hashlib.sha256(combined).hexdigest(), result['sha256'])
        for part in result['parts']:
            raw = (destination / part['file']).read_bytes()
            self.assertEqual(hashlib.sha256(raw).hexdigest(), part['sha256'])
            self.assertEqual(len(raw), part['bytes'])
        self.assertEqual(result, json.loads((destination / 'manifest.json').read_text()))
        self.assertNotIn(self.member.read_text(), ''.join(p.read_text() for p in destination.iterdir()))
        with self.assertRaises(FileExistsError): m.seal(self.private, destination, RECIPIENT)

    def test_encryption_failure_has_no_plaintext_or_partial_upload_directory(self):
        destination = self.root / 'sealed'
        with mock.patch.object(m.subprocess, 'run', side_effect=subprocess.CalledProcessError(1, 'age')):
            with self.assertRaises(subprocess.CalledProcessError): m.seal(self.private, destination, RECIPIENT)
        self.assertFalse(destination.exists())
        self.assertTrue(self.member.exists())

    def test_only_public_recipient_accepted_and_no_empty_archive(self):
        with self.assertRaises(ValueError): m.seal(self.private, self.root / 'sealed', 'AGE-SECRET-KEY-fixture')
        self.member.unlink()
        with self.assertRaises(ValueError): m.inventory(self.private)

    def test_expiry_checked_for_every_transport_request(self):
        before = datetime(2027, 3, 31, 23, 59, 59, tzinfo=timezone.utc)
        for clock in (before, m.EXPIRY):
            with self.subTest(clock=clock), mock.patch.object(m, 'datetime') as dt, \
                    mock.patch.object(m.http.client.HTTPSConnection, 'request') as request:
                dt.now.return_value = clock
                connection = m.EntitlementConnection('fixture.invalid')
                if clock < m.EXPIRY:
                    connection.request('GET', '/fixture')
                    request.assert_called_once()
                else:
                    with self.assertRaises(ValueError): connection.request('GET', '/fixture')
                    request.assert_not_called()

    def test_actual_collector_stops_discovery_after_midnight_and_retains_failure(self):
        from pipelines import odds_api_private as api
        before = datetime(2027, 3, 31, 23, 59, 59, tzinfo=timezone.utc)
        config = m.profile(Path(api.__file__), before)
        path = self.root / 'profile.json'
        path.write_text(json.dumps(config))
        response = mock.Mock(status=200)
        response.read.return_value = b'{"bookmakers":["FixtureBook"],"count":1}'
        response.getheader.side_effect = lambda key, default=None: default
        store = (self.root / 'collector').resolve()
        with mock.patch.object(m, 'datetime') as dt, \
                mock.patch.dict(os.environ, {'ODDS_API_KEY': 'invented-fixture-only-key'}), \
                mock.patch.object(m.http.client.HTTPSConnection, 'request') as request, \
                mock.patch.object(m.http.client.HTTPSConnection, 'getresponse', return_value=response), \
                mock.patch('socket.socket', side_effect=AssertionError('No network in test')):
            dt.now.return_value = before
            def first_request(*args, **kwargs): dt.now.return_value = m.EXPIRY
            request.side_effect = first_request
            with self.assertRaises(api.CaptureError): m.collect_private(path, store)
        self.assertEqual(1, request.call_count)
        outcomes = list(store.glob('*/failure.json'))
        self.assertEqual(1, len(outcomes))
        outcome = json.loads(outcomes[0].read_text())
        self.assertEqual('failed_no_retry', outcome['status'])
        self.assertEqual(2, outcome['request_attempts_charged'])

    def test_actual_cli_preserves_interruption_exit_codes(self):
        from pipelines import odds_api_private as api
        path = self.root / 'profile.json'
        path.write_text(json.dumps(m.profile(Path(api.__file__))))
        program = '''
import runpy, sys, socket
from pipelines import odds_api_collector as c
code = int(sys.argv[1])
def interrupted(*args, **kwargs):
    raise c.CollectorInterrupted(code, failure_durable=True)
c.collect = interrupted
socket.socket = lambda *a, **k: (_ for _ in ()).throw(AssertionError('network forbidden'))
sys.argv = ['odds_github_archive', 'collect', '--profile', sys.argv[2], '--store-root', sys.argv[3], '--execute']
runpy.run_module('pipelines.odds_github_archive', run_name='__main__')
'''
        for code in (130, 7):
            with self.subTest(code=code):
                result = subprocess.run([sys.executable, '-B', '-c', program, str(code),
                                         str(path), str(self.root / 'unused')],
                                        env={**os.environ, 'ODDS_API_KEY': 'invented-test-key'},
                                        capture_output=True, text=True, check=False)
                self.assertEqual(code, result.returncode, result.stderr)
                self.assertIn('interrupted; no retry', result.stdout)
                self.assertNotIn('invented-test-key', result.stdout + result.stderr)

    def test_actual_workflow_private_gate_secret_scope_ciphertext_and_failure_retention(self):
        path = Path(__file__).resolve().parents[1] / 'deployment/odds-github/collect-odds.yml.in'
        text = path.read_text()
        workflow = yaml.safe_load(text)
        job = workflow['jobs']['capture']
        self.assertIn('repository.private == true', job['if'])
        self.assertIn("vars.ODDS_SCHEDULE_ENABLED == 'true'", job['if'])
        self.assertEqual(False, workflow['concurrency']['cancel-in-progress'])
        steps = job['steps']
        secret_steps = [s['name'] for s in steps if 'ODDS_API_KEY' in s.get('env', {})]
        self.assertEqual(['Capture current winter markets'], secret_steps)
        capture = next(s for s in steps if s.get('id') == 'collect')
        self.assertIn('-m pipelines.odds_github_archive collect', capture['run'])
        self.assertIn('--execute', capture['run'])
        seal = next(s for s in steps if s.get('id') == 'seal')
        self.assertIn("steps.collect.outcome == 'failure'", seal['if'])
        upload = next(s for s in steps if s.get('uses', '').startswith('actions/upload-artifact@'))
        self.assertEqual('${{ runner.temp }}/sealed-odds/', upload['with']['path'])
        self.assertIn("steps.seal.outcome == 'success'", upload['if'])
        self.assertNotIn('pull_request', text)
        self.assertIn('rm -rf -- "$RUNNER_TEMP/odds-private"', text)
        self.assertIn('git push origin HEAD:main', text)
        self.assertNotIn('--force', text)
        self.assertNotIn('continue-on-error', text)
        for step in steps:
            if step.get('shell') == 'bash':
                subprocess.run(['bash', '-n'], input=step['run'], text=True, check=True, capture_output=True)


if __name__ == '__main__':
    unittest.main()
