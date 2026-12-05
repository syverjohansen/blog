"""Focused review reproductions: exact event discipline and durable review evidence."""
import contextlib
import copy
import csv
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

try:
    from .alpine_identity_fixture import write_fixture
except ImportError:
    from alpine_identity_fixture import write_fixture
from pipelines.alpine_prediction_quality import validate_identity_report, IdentityQualityError, exact_alpine_discipline


def load_digest():
    scripts=Path(__file__).resolve().parents[1]/'.github/scripts'
    spec=importlib.util.spec_from_file_location('alpine_digest_correction',scripts/'daily_results_digest.py')
    module=importlib.util.module_from_spec(spec)
    with patch.object(sys,'path',[str(scripts),*sys.path]):spec.loader.exec_module(module)
    return module


def write_queue(path, report):
    fields=['sex','fis_competitor_id','fis_code','fis_name','fis_nation','reason','candidate_identities','race_id','source_url','source_sha256']
    with path.open('w',newline='') as f:
        writer=csv.DictWriter(f,fieldnames=fields);writer.writeheader()
        for event in report['events']:
            for row in event['omitted_identities']:
                writer.writerow(dict(row,candidate_identities=json.dumps(row['candidate_identities']),race_id=event['race_id'],source_url=event['source_url'],source_sha256=event['source_sha256']))


class CorrectionTests(unittest.TestCase):
    def test_exact_four_disciplines_and_closed_rejections(self):
        for name,code in [('Slalom','SL'),('Giant Slalom','GS'),('Super G','SG'),('Downhill','DH')]:
            self.assertEqual(code,exact_alpine_discipline(name))
            self.assertEqual(code,exact_alpine_discipline(f"14.11.2026 Ladies' {name}",source_label=True))
        for name in ['Parallel Slalom','Combined','Unknown','Slalom / Giant Slalom']:
            self.assertIsNone(exact_alpine_discipline(name,source_label=True))

    def test_actual_blog_boundary_exact_disciplines_and_overlap_mutations(self):
        cases=[('Slalom','Slalom',True),('Giant Slalom','Giant Slalom',True),('Super G','Super G',True),('Downhill','Downhill',True),('Slalom','Giant Slalom',False),('Giant Slalom','Slalom',False),('Unknown','Unknown',False),('Slalom','Parallel Slalom',False),('Slalom','Slalom / Giant Slalom',False)]
        for expected,label,valid in cases:
            with self.subTest(expected=expected,label=label),tempfile.TemporaryDirectory() as t:
                root=Path(t);path=write_fixture(root);r=json.loads(path.read_text());event=r['events'][0]
                event['schedule_context']['Distance']=expected
                schedule=root/'races.csv'
                with schedule.open(newline='') as f:rows=list(csv.DictReader(f))
                rows[0]['Distance']=expected
                with schedule.open('w',newline='') as f:
                    w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
                raw=root/'reports/sources/L-999.html';raw.write_text(raw.read_text().replace("Ladies' Slalom",f"Ladies' {label}"))
                event['source_sha256']=hashlib.sha256(raw.read_bytes()).hexdigest();event['source_bytes']=raw.stat().st_size
                write_queue(path.parent/'unresolved_identities.csv',r)
                path.write_text(json.dumps(r));rp=path.parent/'replay.json';replay=json.loads(rp.read_text());replay['races'][0].update(event);replay['prediction_identity_report_sha256']=hashlib.sha256(path.read_bytes()).hexdigest();rp.write_text(json.dumps(replay))
                if valid:self.assertEqual('warning',validate_identity_report(path,'2026-11-21')['status'])
                else:
                    with self.assertRaisesRegex(IdentityQualityError,'source event context mismatch'):validate_identity_report(path,'2026-11-21')

    def test_actual_notifier_requires_full_event_queue_even_before_model(self):
        digest=load_digest()
        cases=['valid','repeat-person','blocked','missing-report','undeclared-report','wrong-schema','missing-sidecar','header-only','changed-name','changed-code','changed-event','changed-source','changed-url','changed-native','changed-reason','changed-candidates','duplicate-row']
        for case in cases:
            with self.subTest(case=case),tempfile.TemporaryDirectory() as t:
                root=Path(t);path=write_fixture(root/'acquisition');report=json.loads(path.read_text());queue=path.parent/'unresolved_identities.csv'
                if case=='repeat-person':
                    event=copy.deepcopy(report['events'][0]);event['race_id']='998';event['source_url']=event['source_url'].replace('999','998');event['source_sha256']='a'*64;report['events'].append(event);path.write_text(json.dumps(report));write_queue(queue,report)
                elif case=='blocked':report['status']='blocked';report['prediction_eligible']=False;path.write_text(json.dumps(report))
                elif case=='missing-report':path.unlink()
                elif case=='wrong-schema':report['schema_version']='wrong';path.write_text(json.dumps(report))
                elif case=='missing-sidecar':queue.unlink()
                elif case=='header-only':queue.write_text(queue.read_text().splitlines()[0]+'\n')
                elif case.startswith('changed-'):
                    field={'changed-name':'fis_name','changed-code':'fis_code','changed-event':'race_id','changed-source':'source_sha256','changed-url':'source_url','changed-native':'fis_competitor_id','changed-reason':'reason','changed-candidates':'candidate_identities'}[case]
                    with queue.open(newline='') as f:rows=list(csv.DictReader(f))
                    rows[0][field]='["999"]' if field=='candidate_identities' else 'changed'
                    with queue.open('w',newline='') as f:
                        w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
                elif case=='duplicate-row':queue.write_text(queue.read_text()+queue.read_text().splitlines()[1]+'\n')
                args=['digest','--sport','alpine','--phase','predictions','--as-of','2026-11-21','--status','failure','--root',str(root/'acquisition'),'--output',str(root/'digest'),'--sync-issues','--send']
                if case!='undeclared-report':args+=['--expected-evidence',str(path)]
                valid=case in {'valid','repeat-person','blocked'}
                with patch.object(sys,'argv',args),patch.dict(os.environ,{'GITHUB_REPOSITORY':'fixture/repo','GITHUB_RUN_ID':'1','FANTASYXC_EMAIL_ADDRESS':'fixture@example.invalid','FANTASYXC_SMTP_PASSWORD':'synthetic'}),patch.object(digest,'sync_issues',return_value=[]) as sync,patch.object(digest,'send_digest') as send,contextlib.redirect_stdout(io.StringIO()):
                    if valid:digest.main()
                    else:
                        with self.assertRaises(RuntimeError):digest.main()
                    send.assert_called_once()  # Evidence failure still sends an explicit incomplete-evidence notice.
                    if valid:sync.assert_called_once()
                    else:sync.assert_not_called()
                status=json.loads((root/'digest/notification-status.json').read_text())
                self.assertEqual('complete' if valid else 'failed',status['collection']);self.assertEqual(valid,status['complete'])
                text=(root/'digest/digest.txt').read_text()
                if not valid:self.assertIn('IDENTITY EVIDENCE INCOMPLETE',text)
                if case=='repeat-person':self.assertEqual(1,status['unresolved_or_review_rows'])
