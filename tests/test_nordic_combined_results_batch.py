from __future__ import annotations

import csv
import hashlib
import sys
from types import SimpleNamespace
from unittest.mock import patch
import json
import tempfile
import unittest
from pathlib import Path

from pipelines.nordic_combined_results_batch import EVENT_FIELDS, events, run_batch


def row(day='2026-11-27', race='1', sex='M', kind='individual', race_type='Individual', championship='0'):
    return dict(zip(EVENT_FIELDS, [day, sex, '2027', race, kind, race_type, championship]))


class NordicCombinedBatchTests(unittest.TestCase):
    def test_missed_days_and_same_day_sexes_sort_chronologically(self):
        values = [row('2026-11-28', '2'), row(sex='L'), row()]
        keys = [key for key, _ in events(values)]
        self.assertEqual([(k[0], k[1]) for k in keys], [('2026-11-27', 'L'), ('2026-11-27', 'M'), ('2026-11-28', 'M')])

    def test_supported_shapes_and_unknown_event_rejection(self):
        for sex, kind, race_type in [('M', 'individual', 'IndividualCompact'), ('L', 'individual', 'Mass Start'), ('M', 'team', 'Team'), ('Mixed', 'team', 'Team'), ('Mixed', 'team_sprint', 'Team Sprint')]:
            self.assertEqual(len(events([row(sex=sex, kind=kind, race_type=race_type)])), 1)
        for bad in [row(sex='L', kind='team', race_type='Team'), row(championship='2'), row(kind='team_sprint', race_type='Individual')]:
            with self.assertRaisesRegex(ValueError, 'unsupported'):
                events([bad])
        with self.assertRaises(ValueError):
            events([])

    def execute(self, rows, blocked_event=None):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        root = Path(temporary.name)
        source = root / 'source'
        source.mkdir()
        raw = root / 'results.csv'
        with raw.open('w', newline='') as handle:
            writer = csv.DictWriter(handle, EVENT_FIELDS)
            writer.writeheader(); writer.writerows(rows)
        calls = []
        self.commands = []
        def runner(command, **kwargs):
            self.commands.append(command)
            script = Path(command[1]).name
            args = dict(zip(command[2::2], command[3::2]))
            calls.append(script)
            if script.endswith('identity.py'):
                target = Path(args['--output-dir'])
                target.mkdir()
                # The actual identity guard rejects output inside any input directory.
                self.assertNotIn(Path(args['--results']).parent, target.parents)
                blocked = blocked_event == target.parent.name
                (target / 'identity_report.json').write_text(json.dumps({'status': 'blocked' if blocked else 'mapped'}))
                (target / 'mapped_results.csv').write_text('mapped')
            elif script.endswith('replay.py'):
                target = Path(args['--output-dir']); target.mkdir()
                (target / 'replay_report.json').write_text('{}')
            elif script.endswith('promote.py'):
                self.assertEqual(len(args['--expected-report-sha256']), 64)
                target = Path(args['--output-dir']); target.mkdir()
                (target / 'report.json').write_text('{}')
            else:
                self.assertEqual(len(args['--expected-report-sha256']), 64)
                target = Path(args['--receipt']); target.parent.mkdir(exist_ok=True)
                target.write_text('{}')
        kwargs = dict(source=source, results=raw, output=root/'batch', receipt_dir=root/'receipts', runner=runner)
        return root, calls, kwargs

    def test_all_four_guarded_stages_run_for_every_event_with_unique_receipts(self):
        root, calls, kwargs = self.execute([row('2026-11-28', '2'), row()])
        report = run_batch(**kwargs)
        self.assertEqual(report['status'], 'accepted')
        self.assertEqual(len(list((root/'receipts').glob('*.json'))), 2)
        stages = [f'nordic_combined_results_{stage}.py' for stage in ['identity', 'replay', 'promote', 'apply']]
        self.assertEqual(calls, stages * 2)
        self.assertEqual(report['accepted'][0]['event']['date'], '2026-11-27')

    def test_mixed_team_passes_exact_fifth_history_only_to_replay_and_promote(self):
        root, calls, kwargs = self.execute([row('2026-12-13', sex='Mixed', kind='team', race_type='Team'), row()])
        result = run_batch(**kwargs)
        self.assertEqual(len(result['accepted']), 2)
        for command in self.commands:
            script = Path(command[1]).name
            # Ordinary individual event keeps the legacy four-product arguments.
            is_mixed = 'event-002' in ' '.join(command)
            wanted = is_mixed and script.endswith(('replay.py', 'promote.py'))
            self.assertEqual('--mixed-team-history' in command, wanted)
            if wanted:
                self.assertEqual(command[command.index('--mixed-team-history') + 1], str(kwargs['source'].resolve() / 'relay/excel365/mixed_team_chrono.csv'))

    def test_identity_stage_receives_registry_from_source_excel_not_relay_parent(self):
        root, calls, kwargs = self.execute([row(), row(sex='L')])
        report = run_batch(**kwargs)
        self.assertEqual(report['status'], 'accepted')
        expected = str(kwargs['source'].resolve() / 'excel365/athlete_registry.csv')
        identities = 0
        for command in self.commands:
            identity = Path(command[1]).name.endswith('identity.py')
            self.assertEqual('--athlete-registry' in command, identity)
            if identity:
                identities += 1
                self.assertEqual(command[command.index('--athlete-registry') + 1], expected)
                self.assertNotIn('/relay/excel365/', expected)
        self.assertEqual(identities, 2)

    def test_blocked_identity_stops_later_stages_and_preserves_evidence(self):
        root, calls, kwargs = self.execute([row(), row('2026-11-28', '2')], blocked_event='event-002')
        with self.assertRaisesRegex(ValueError, 'identity resolution blocked'):
            run_batch(**kwargs)
        report = json.loads((root/'batch/report.json').read_text())
        self.assertEqual(report['status'], 'blocked')
        self.assertEqual(len(report['accepted']), 1)
        self.assertEqual(len(calls), 5)

    def test_whole_batch_is_validated_before_any_stage_runs(self):
        root, calls, kwargs = self.execute([row(), row(championship='2')])
        with self.assertRaises(ValueError):
            run_batch(**kwargs)
        self.assertEqual(calls, [])
        self.assertFalse((root/'batch').exists())


    def test_optional_receipt_routes_only_to_exact_event_all_four_stages(self):
        # Orchestration unit fixture. Full real loader + four CLIs are qualified separately.
        root, calls, kwargs = self.execute([row('2026-11-27', '1'), row('2026-11-28', '2')])
        source = root / 'elo/python/nordic-combined/polars'; source.mkdir(parents=True)
        kwargs['source'] = source
        (source / 'nordic_combined_historical_metadata.py').write_text(
            'import json,hashlib\n'
            'def load_receipt(path,sha):\n'
            ' raw=path.read_bytes();assert hashlib.sha256(raw).hexdigest()==sha\n'
            ' data=json.loads(raw);assert data["execution_authorized"] is True;return data\n'
            'def select(data,member,bindings):\n'
            ' return data["descriptors"][0]\n')
        event = {k:v for k,v in row('2026-11-28', '2').items() if k != 'championship'}
        receipt = root / 'descriptor.json';receipt.write_text(json.dumps({'execution_authorized':True,'event':event,'descriptors':[{'native':'fictional'}]}))
        kwargs.update(historical_metadata_receipt=receipt,historical_metadata_sha256=hashlib.sha256(receipt.read_bytes()).hexdigest())
        with patch.dict(sys.modules, {'cross_country_athlete_registry':SimpleNamespace(load_provider_bindings=lambda *a,**k:{})}):
            report=run_batch(**kwargs)
        self.assertEqual(report['status'],'accepted')
        self.assertEqual(len(self.commands),8)
        for command in self.commands[:4]:
            self.assertNotIn('--historical-metadata-receipt',command)
        for command in self.commands[4:]:
            self.assertEqual(command[command.index('--historical-metadata-receipt')+1],str(receipt))
            if not command[1].endswith('identity.py'):
                self.assertEqual(command[command.index('--athlete-registry')+1],str((source/'excel365/athlete_registry.csv').resolve()))

    def test_optional_receipt_missing_pair_rejected_before_runner(self):
        root,calls,kwargs=self.execute([row()])
        kwargs['historical_metadata_receipt']=root/'missing.json'
        with self.assertRaisesRegex(ValueError,'external SHA'):
            run_batch(**kwargs)
        self.assertEqual(calls,[])
        self.assertFalse(kwargs['output'].exists())

if __name__ == '__main__':
    unittest.main()
