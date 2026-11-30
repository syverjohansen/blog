from __future__ import annotations

import copy
import importlib.util
import json
import tempfile
import unittest
from datetime import UTC, date, datetime, timedelta
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('release_supervisor', ROOT / '.github/scripts/release_supervisor.py')
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)


class ReleaseSupervisorTests(unittest.TestCase):
    def setUp(self):
        self.now = datetime(2026, 11, 29, 3, tzinfo=UTC)
        self.policy = dict(deadline_hour_utc=6, max_recoveries=3, retry_minutes=20, stalled_minutes=120)
        self.state = {'date': '2026-11-29', 'attempts': {}}
        self.snapshot = {
            'date': '2026-11-29', 'cutoff': '2026-11-28',
            'results': {s: {'status': 'success', 'completed_at': '2026-11-29T01:00:00Z'} for s in m.SPECS},
            'site': {s: {'status': 'success'} for s in m.SITE_WORKFLOWS},
            'active': {}, 'required': {s: [{'skijump': 'ski-jumping'}.get(s, s)] for s in m.SPECS},
            'fragments': ['alpine', 'cross-country', 'biathlon', 'ski-jumping', 'nordic-combined'],
            'post': True, 'public': True, 'public_url': 'https://example.test/',
        }

    def evaluate(self):
        return m.evaluate(self.snapshot, self.state, self.now, self.policy)

    def test_complete_requires_public_page(self):
        self.assertEqual(self.evaluate()['status'], 'complete')
        self.snapshot['public'] = False
        self.assertEqual(self.evaluate()['status'], 'deploying')
        self.assertEqual(self.evaluate()['actions'], [])

    def test_failed_results_restart_at_entry_with_explicit_cutoff(self):
        self.snapshot['results']['skijump'] = {'status': 'failure', 'run_url': 'failed-run'}
        action, = self.evaluate()['actions']
        self.assertEqual(action['workflow'], 'ski-jumping-schedule-update.yml')
        self.assertEqual(action['inputs'], {'as_of': '2026-11-28'})

    def test_xc_retry_rebuilds_site_after_results_were_already_committed(self):
        self.snapshot['results']['cross-country'] = {'status': 'failure', 'run_url': 'failed-site-run'}
        action, = self.evaluate()['actions']
        self.assertEqual(action['inputs'], {'as_of': '2026-11-28', 'force_site_refresh': 'true'})
        workflow = (ROOT / '.github/workflows' / action['workflow']).read_text()
        self.assertIn('      force_site_refresh:', workflow)

    def test_forecast_dispatches_match_workflow_input_contracts(self):
        self.snapshot['fragments'] = []
        for action in self.evaluate()['actions']:
            text = (ROOT / '.github/workflows' / action['workflow']).read_text()
            for name in action['inputs']:
                self.assertIn('\n      ' + name + ':', text)
            self.assertEqual(action['inputs']['logical_date'], '2026-11-29')
        bia = next(a for a in self.evaluate()['actions'] if a['key'] == 'biathlon/forecasts')
        self.assertNotIn('ski_ref', bia['inputs'])

    def test_failed_site_publication_recovers_before_forecasting(self):
        self.snapshot['site']['skijump'] = {'status': 'failure', 'run_url': 'site-run'}
        action, = self.evaluate()['actions']
        self.assertEqual(action['key'], 'skijump/site')
        self.assertEqual(action['inputs']['as_of'], '2026-11-28')
        self.assertEqual(action['workflow'], m.SITE_WORKFLOWS['skijump'])

    def test_team_and_individual_fragments_are_both_required(self):
        self.snapshot['required']['cross-country'] = ['cross-country-individual', 'cross-country-team']
        self.snapshot['fragments'] += ['cross-country-individual']
        self.assertEqual(len(self.evaluate()['actions']), 1)
        self.snapshot['fragments'] += ['cross-country-team']
        self.assertEqual(self.evaluate()['status'], 'complete')

    def test_active_work_suppresses_duplicate_dispatch(self):
        self.snapshot['results']['alpine'] = {}
        self.snapshot['active']['alpine'] = [{'created_at': '2026-11-29T02:00:00Z', 'html_url': 'run'}]
        self.assertEqual(self.evaluate()['actions'], [])
        self.assertEqual(self.evaluate()['sports']['alpine'], 'running')

    def test_stalled_writer_escalates_without_cancellation(self):
        self.snapshot['active']['alpine'] = [{'created_at': '2026-11-29T00:00:00Z', 'html_url': 'run'}]
        report = self.evaluate()
        self.assertEqual(report['actions'], [])
        self.assertEqual(report['status'], 'needs_attention')
        self.assertEqual(report['problems'][0]['reason'], 'stalled_run')

    def test_retry_budget_and_cooldown(self):
        self.snapshot['results']['alpine'] = {}
        self.state['attempts']['alpine/results'] = {'count': 1, 'at': self.now.isoformat()}
        self.assertEqual(self.evaluate()['actions'], [])
        self.now += timedelta(minutes=21)
        self.assertEqual(len(self.evaluate()['actions']), 1)
        self.state['attempts']['alpine/results']['count'] = 3
        report = self.evaluate()
        self.assertEqual(report['actions'], [])
        self.assertEqual(report['problems'][0]['reason'], 'automatic_recovery_exhausted')

    def test_missing_post_dispatches_combined_once(self):
        self.snapshot['post'] = False
        action, = self.evaluate()['actions']
        self.assertEqual(action['workflow'], 'combined-race-picks.yml')
        self.snapshot['combined_active'] = True
        self.assertEqual(self.evaluate()['actions'], [])

    def test_deadline_failure_is_explicit(self):
        self.now += timedelta(hours=4)
        self.snapshot['public'] = False
        report = self.evaluate()
        self.assertEqual(report['status'], 'needs_attention')
        self.assertEqual(report['problems'][0]['reason'], 'publication_deadline_missed')

    def test_monday_is_incomplete_until_the_required_weekly_recap_is_live(self):
        self.snapshot['weekly'] = {'required': ['alpine'], 'post': False, 'public': False, 'active': False}
        action, = self.evaluate()['actions']
        self.assertEqual(action['workflow'], 'weekly-recap.yml')
        self.snapshot['weekly']['active'] = True
        self.assertEqual(self.evaluate()['actions'], [])
        self.snapshot['weekly'].update(active=False, post=True)
        self.assertEqual(self.evaluate()['status'], 'deploying_weekly_recap')
        self.snapshot['weekly']['public'] = True
        self.assertEqual(self.evaluate()['status'], 'complete')

    def test_quiet_day_needs_no_post(self):
        self.snapshot.update(required={}, fragments=[], post=False, public=False)
        self.assertEqual(self.evaluate()['status'], 'complete')

    def test_public_check_uses_article_headings(self):
        body = '<h1>Race Picks 11/29/2026</h1><nav>Alpine</nav>'
        self.assertFalse(m.public_ready(body, date(2026, 11, 29), ['alpine']))
        self.assertTrue(m.public_ready(body + '<h2>Alpine</h2>', date(2026, 11, 29), ['alpine']))
        self.assertFalse(m.public_ready(body + '<h2>Alpine</h2>', date(2026, 11, 30), ['alpine']))

    @patch.object(m, 'api')
    def test_incident_dedup_and_recovery_close(self, api):
        api.return_value = []
        self.snapshot['public'] = False
        self.now += timedelta(hours=4)
        report = self.evaluate()
        m.incident('owner/repo', report, self.state, None)
        self.assertEqual(api.call_count, 2)
        api.reset_mock()
        m.incident('owner/repo', report, self.state, None)
        self.assertEqual(api.call_count, 1)
        api.reset_mock()
        api.return_value = [{'number': 9, 'state': 'open', 'body': '<!-- daily-release:2026-11-29 -->'}]
        report['status'] = 'complete'
        m.incident('owner/repo', report, self.state, None)
        self.assertEqual(api.call_args.kwargs['payload']['state'], 'closed')

    @patch.object(m, 'api')
    def test_durable_state_does_not_silently_reset_corruption(self, api):
        api.return_value = [{'number': 8, 'body': '<!-- daily-release-state:2026-11-29 -->\n```json\n{"date":"wrong","attempts":{}}\n```'}]
        with self.assertRaises(ValueError):
            m.remote_state('owner/repo', date(2026, 11, 29))

    @patch.object(m, 'api')
    def test_state_survives_runner_restart(self, api):
        self.state['attempts']['alpine/results'] = {'count': 3}
        api.return_value = [{'number': 8, 'body': '<!-- daily-release-state:2026-11-29 -->\n```json\n' + json.dumps(self.state) + '\n```'}]
        state, number = m.remote_state('owner/repo', date(2026, 11, 29))
        self.assertEqual(number, 8)
        self.assertEqual(state['attempts']['alpine/results']['count'], 3)
        api.reset_mock()
        self.assertEqual(m.persist_remote('owner/repo', date(2026, 11, 29), state, number), 8)
        self.assertEqual(api.call_args.kwargs['method'], 'PATCH')
        self.assertEqual(api.call_args.kwargs['payload']['state'], 'closed')

    @patch.object(m, 'api')
    def test_state_lookup_paginates_past_identity_queue(self, api):
        api.side_effect = [[{'body': 'athlete review'}] * 100, [{'body': 'marker', 'number': 8}]]
        self.assertEqual(m.find_issues('owner/repo', 'marker')[0]['number'], 8)
        self.assertIn('page=2', api.call_args.args[1])


if __name__ == '__main__':
    unittest.main()
