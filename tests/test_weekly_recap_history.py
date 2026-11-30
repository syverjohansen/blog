import csv
import json
import tempfile
import unittest
from unittest.mock import patch
from types import SimpleNamespace
from datetime import date
from pathlib import Path
from pipelines.weekly_recap_publication import prepare_recap_histories, verify_results_receipts, WeeklyRecapError


class WeeklyRecapHistoryTests(unittest.TestCase):
    @patch('pipelines.weekly_recap_publication.subprocess.run')
    def test_completed_results_receipt_is_required_even_if_a_schedule_exists(self, run):
        with tempfile.TemporaryDirectory() as directory:
            report = Path(directory)/'receipts.json'
            def response(value):return SimpleNamespace(stdout=json.dumps(value))
            runs={'workflow_runs':[{'id':1,'conclusion':'success','html_url':'run-url'}]}
            run.side_effect=[response(runs),response({'artifacts':[]})]
            with self.assertRaisesRegex(WeeklyRecapError,'receipts missing'):
                verify_results_receipts('owner/repo',date(2026,11,30),('alpine',),report)
            run.side_effect=[response(runs),response({'artifacts':[{'name':'alpine-daily-pipeline-2026-11-29-1'}]})]
            verify_results_receipts('owner/repo',date(2026,11,30),('alpine',),report)
            self.assertEqual(json.loads(report.read_text())['receipts']['alpine']['status'],'success')

    def test_uses_accepted_ski_jumping_and_excludes_later_results_without_mutating_source(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source = root/'ski/skijump/polars'
            flat = source/'excel365'; flat.mkdir(parents=True)
            accepted = source/'relay/excel365'; accepted.mkdir(parents=True)
            for gender in ['men', 'ladies']:
                (flat/f'{gender}_chrono.csv').write_text('stale cache')
                with (accepted/f'{gender}_chrono.csv').open('w',newline='') as handle:
                    writer=csv.DictWriter(handle,['Date','Event','ID']);writer.writeheader()
                    writer.writerows([{'Date':d,'Event':'World Cup','ID':1} for d in ['2026-11-27','2026-11-29','2026-11-30']])
            (flat/'races.csv').write_text('Date,Sex\n11/29/2026,M\n')
            before={p:p.read_bytes() for p in source.rglob('*.csv')}
            prepare_recap_histories(root/'ski', date(2026,11,30), ('skijump',), root/'report.json', root/'prepared')
            for gender in ['men','ladies']:
                with (root/f'prepared/skijump/{gender}_chrono.csv').open() as handle:
                    rows=list(csv.DictReader(handle))
                self.assertEqual([r['Date'] for r in rows],['2026-11-27','2026-11-29'])
            self.assertEqual(before,{p:p.read_bytes() for p in before})
            report=json.loads((root/'report.json').read_text())
            self.assertEqual(report['histories'][0]['latest_result_date'],'2026-11-29')
            with self.assertRaises(WeeklyRecapError):
                prepare_recap_histories(root/'ski',date(2026,11,30),('skijump',),root/'report.json',root/'ski/unsafe')
