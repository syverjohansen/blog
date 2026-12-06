"""Tiny accepted-data and quarantine decisions; no network, models or dispatch."""
from datetime import date
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location('continuation',ROOT/'pipelines/results_identity_continuation.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)
DAY=date(2026,12,6)

class ContinuationTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
        self.env=patch.dict(os.environ,{'GITHUB_RUN_ID':'777','GITHUB_RUN_ATTEMPT':'1','GITHUB_REPOSITORY':'fixture/repo'});self.env.start();self.addCleanup(self.env.stop)
        self.ski=self.root/'ski';self.ski.mkdir();m.git(self.ski,'init','-q')
        for sport in m.HISTORY_DIR:
            base=self.ski/f'elo/python/{sport}/polars'
            for gender in ('men','ladies'):
                p=base/m.HISTORY_DIR[sport]/f'{gender}_chrono.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,ID\n2026-12-04,1\n')
            p=base/'excel365/races.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,Sex\n12/06/2026,M\n')
        self.commit()
    def commit(self):
        m.git(self.ski,'add','.');m.git(self.ski,'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','tiny fixture');self.sha=m.git(self.ski,'rev-parse','HEAD')
    def save(self,path,value):
        path.parent.mkdir(parents=True,exist_ok=True);path.write_text(json.dumps(value))
    def case(self,sport):
        snap=m.snapshot(sport=sport,ski_root=self.ski,ski_commit=self.sha,logical_date=DAY,as_of=date(2026,12,5));sp=self.root/(sport+'-snapshot.json');self.save(sp,snap)
        r=self.root/sport;r.mkdir();raw=b'date,sex,name\n2026-12-05,M,Fictional Athlete\n';p=r/'acquisition/results.csv';p.parent.mkdir();p.write_bytes(raw)
        acq={'schema_version':'nordicnumbers.alpine-results-backfill/v1' if sport=='alpine' else 'nordicnumbers.nordic-combined-results-acquisition/v1','as_of':'2026-12-05','identity_status':'unmapped','acquired_result_rows':1}
        if sport=='alpine':
            acq.update(requires_rating_performance_view_migration=False,rating_publication_ready=True)
            self.save(r/'report.json',{'status':'failed','error':'IdentityError: missing identity'})
            self.save(r/'identity/report.json',{'schema_version':'nordicnumbers.alpine-results-identity/v1','input_sha256':m.digest(raw),'status':'blocked','unresolved_rows':1,'review_required':[{'sex':'M','fis_competitor_id':'99','fis_code':'101','fis_name':'Fictional Athlete','status':'unresolved','reason':"fixture.csv:2: missing identity for M/99 'Fictional Athlete'; candidates=[]"}]})
            stage='results_candidate'
        else:
            acq.update(unresolved_race_count=0,replay_eligible=True,accepted_histories_modified=False)
            self.save(r/'batch/report.json',{'status':'blocked','input_sha256':m.digest(raw),'accepted':[]})
            f=r/'batch/event-001';(f/'acquired').mkdir(parents=True);(f/'acquired/results.csv').write_bytes(raw)
            self.save(f/'identity/identity_report.json',{'schema_version':'nordicnumbers.nordic-combined-results-identity/v1','input_sha256':m.digest(raw),'status':'blocked','accepted_histories_modified':False,'replay_eligible':False,'unresolved_fis_athletes':1})
            (f/'identity/unresolved_identities.csv').write_text('event_sex,fis_competitor_id,fis_code,fis_name,reason\nM,99,101,Fictional Athlete,missing\n');stage='results_batch'
        self.save(r/'acquisition/report.json',acq)
        return dict(sport=sport,snapshot_path=sp,snapshot_sha256=m.digest(sp.read_bytes()),expected_ski_commit=self.sha,results_root=r,failed_stage=stage)
    def test_both_actual_identity_quarantine_decisions_use_original_accepted_commit(self):
        for sport in m.HISTORY_DIR:
            with self.subTest(sport=sport):
                args=self.case(sport);r=m.decide(**args);self.assertIs(r['eligible'],True);self.assertEqual(r['ski_ref'],self.sha);self.assertEqual(r['logical_date'],'2026-12-06');self.assertEqual(r['unresolved_count'],1)
    def test_http_scrape_failure_and_nonidentity_failure_block(self):
        args=self.case('alpine');r=args['results_root'];(r/'acquisition/report.json').unlink()
        with self.assertRaises((ValueError,FileNotFoundError)):m.decide(**args)
        self.save(r/'acquisition/report.json',{'as_of':'2026-12-05','status':'HTTP_503'})
        with self.assertRaises(ValueError):m.decide(**args)
        args=self.case('nordic-combined');args['failed_stage']='http_or_replay_failure'
        with self.assertRaises(ValueError):m.decide(**args)
    def test_bad_unaccepted_or_target_history_blocks_snapshot(self):
        path=self.ski/'elo/python/alpine/polars/excel365/men_chrono.csv';path.write_text('Date,ID\n2026-12-06,1\n')
        with self.assertRaises(ValueError):m.snapshot(sport='alpine',ski_root=self.ski,ski_commit=self.sha,logical_date=DAY,as_of=date(2026,12,5))
        self.commit()
        with self.assertRaises(ValueError):m.snapshot(sport='alpine',ski_root=self.ski,ski_commit=self.sha,logical_date=DAY,as_of=date(2026,12,5))
        path.write_text('Date,ID\nmalformed,1\n');self.commit()
        with self.assertRaises(ValueError):m.snapshot(sport='alpine',ski_root=self.ski,ski_commit=self.sha,logical_date=DAY,as_of=date(2026,12,5))
    def test_changed_evidence_origin_and_conflict_are_not_eligible(self):
        args=self.case('alpine');r=args['results_root'];p=r/'identity/report.json';v=json.loads(p.read_text());v['review_required'][0]['reason']='conflicting identity rows';self.save(p,v)
        with self.assertRaises(ValueError):m.decide(**args)
        v['review_required'][0]['reason']="fixture.csv:2: missing identity for M/99 'Fictional Athlete'; candidates=[]";v['input_sha256']='0'*64;self.save(p,v)
        with self.assertRaises(ValueError):m.decide(**args)
        with patch.dict(os.environ,{'GITHUB_RUN_ATTEMPT':'2'}):
            with self.assertRaises(ValueError):m.decide(**args)
    def test_readonly_dispatch_gate_blocks_unknown_and_published_scope(self):
        missing=subprocess.CompletedProcess([],1,'','gh: Not Found (HTTP 404)')
        with patch.object(m, '_api_json', return_value={'workflow_runs':[], 'total_count':0}),patch.object(m.subprocess,'run',return_value=missing):
            self.assertTrue(m.dispatch_readiness('fixture/repo','alpine','2026-12-06')[0])
        with patch.object(m, '_api_json', return_value={'workflow_runs':[{'id':123}], 'total_count':1}):
            self.assertFalse(m.dispatch_readiness('fixture/repo','alpine','2026-12-06')[0])
        with patch.object(m, '_api_json', return_value={'workflow_runs':[], 'total_count':0}),patch.object(m.subprocess,'run',return_value=subprocess.CompletedProcess([],0,'{}','')):
            self.assertFalse(m.dispatch_readiness('fixture/repo','alpine','2026-12-06')[0])
        with patch.object(m, '_api_json', return_value={'workflow_runs':[], 'total_count':0}),patch.object(m.subprocess,'run',return_value=subprocess.CompletedProcess([],1,'','gh: Forbidden (HTTP 403)')):
            with self.assertRaises(ValueError):m.dispatch_readiness('fixture/repo','alpine','2026-12-06')
    def test_warning_annotation_rejects_unverified_run_before_writing(self):
        f=self.root/'fragment.md';f.write_text('## Alpine\n\nfixture\n');original=f.read_bytes()
        with patch.object(m, '_api_json', side_effect=ValueError('unknown upstream')):
            with self.assertRaises(ValueError):m.annotate(f,'alpine','99999999999999999999',self.sha,attempt='1',logical_date=str(DAY),repository='fixture/repo')
        self.assertEqual(original,f.read_bytes())
    def test_actual_workflow_failclosed_continuation_and_warning_wiring(self):
        for sport,up,pred,stage in [('alpine','alpine-site-data-update.yml','alpine-production-shadow.yml','results_candidate'),('nordic-combined','nordic-combined-results-update.yml','nordic-combined-prediction-shadow.yml','results_batch')]:
            w=(ROOT/'.github/workflows'/up).read_text();self.assertLess(w.index('Snapshot pristine accepted'),w.index('id: '+stage));self.assertIn("steps."+stage+".outcome == 'failure'",w);self.assertIn("steps.accepted_forecast.outcome == 'success'",w);self.assertIn('--check-dispatch',w);self.assertIn('ski_ref="$SKI_SHA"',w);self.assertIn('upstream_identity_warning_run_id="$GITHUB_RUN_ID"',w);self.assertIn("steps.continuation_proof.outcome == 'success'",w);self.assertLess(w.index('Retain source-bound identity continuation proof'),w.index('Continue forecast only from verified accepted identity-quarantine source'));self.assertIn('logical_date="${{ steps.identity_continuation.outputs.logical_date }}"',w)
            p=(ROOT/'.github/workflows'/pred).read_text();self.assertIn('upstream_identity_warning_run_id:',p);self.assertIn('results_identity_continuation annotate',p);self.assertIn('needs.shadow.outputs.ski_sha',p);self.assertIn('--attempt "$UPSTREAM_IDENTITY_WARNING_ATTEMPT"',p);self.assertIn('forecast-scope-${{ github.run_id }}-${{ github.run_attempt }}',p)

if __name__=='__main__':unittest.main()
