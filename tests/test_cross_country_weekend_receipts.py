"""Actual normal validator/finalizer receipt shapes, supplied bytes only."""
import copy
import json
import tempfile
import unittest
from pathlib import Path
from pipelines import cross_country_weekend_receipts as receipts

DAY='2031-01-04'
class NormalReceiptTests(unittest.TestCase):
    def setUp(self):
        t=tempfile.TemporaryDirectory();self.addCleanup(t.cleanup);self.root=Path(t.name)
        self.meta={'logical_date':DAY,'n_simulations':1000,'random_seed':17}
        self.write('run_metadata.json',self.meta)
        self.pred=self.root/'predictions/20310104';self.pred.mkdir(parents=True)
        for name in ['shadow_manifest.json','weekend_top_30_predicted_points.xlsx']:(self.pred/name).write_bytes(b'supplied validated bytes')
        self.report={'logical_date':DAY,'run_metadata_sha256':receipts.digest(self.root/'run_metadata.json'),
            'model':{'state':'completed','completed_at':DAY+'T05:00:00Z'},'validation_completed_at':DAY+'T05:01:00Z'}
        self.validation={**self.meta,'schema_version':'nordicnumbers.cross-country-weekend-validation/v1',
            'status':'passed','validation_scope':'weekly_points_only',
            'outputs':{n:{'sha256':receipts.digest(p)} for p in self.pred.iterdir() for n in [p.name]}}
        self.write('delivery/weekly-validation.json',self.validation)
        self.events=[];self.outputs=[]
        for sex,native,final in [('M','901','903'),('L','902','904')]:
            event={'sex':sex,'race_date':DAY,'source_race_id':native,'final_native_id':final}
            name=final+'.json';self.write('delivery/export/publication/'+name,{'rows':[['supplied',final]]})
            self.events.append(event);self.outputs.append({'event':event,'json_file':name,'json_sha256':receipts.digest(self.root/'delivery/export/publication'/name)})
        self.write('delivery/export/plan.csv',{'supplied':'phase plan'})
        self.completion={**self.meta,'schema_version':'nordicnumbers.weekly-existing-race-export/v1',
            'status':'validated_publication_candidate','inputs':{str(self.root/'run_metadata.json'):self.report['run_metadata_sha256']},
            'plan_sha256':receipts.digest(self.root/'delivery/export/plan.csv'),'completed_at':DAY+'T05:02:00Z',
            'events':self.events,'outputs':self.outputs}
        self.write('delivery/export/preparation.json',{**self.completion,'status':'prepared'})
        self.write('delivery/export/completion.json',self.completion)
    def write(self,name,body):
        p=self.root/name;p.parent.mkdir(parents=True,exist_ok=True);p.write_text(json.dumps(body))
    def snapshot(self):return receipts.snapshot(self.root,self.report)
    def model(self,result,sex='M'):
        e=next(e for e in self.events if e['sex']==sex)
        facts={**e,'source_native_id':e['source_race_id']}
        return receipts.model_receipt(result,event_key=f'cross-country:{sex}:{DAY}:{e["final_native_id"]}',source_sha256='b'*64,event=facts,race_picks=True)
    def test_genuine_receipts_project_generated_not_published_or_live(self):
        r=self.snapshot();self.assertEqual(self.model(r)['state'],'ready')
        self.assertEqual(r['delivery'],{'generated':True,'published':False,'live_verified':False})
        self.assertEqual(self.model(r)['generated_at'],DAY+'T05:02:00+00:00')
    def test_job_green_or_model_completed_alone_never_output_ready(self):
        (self.root/'delivery/weekly-validation.json').unlink()
        self.assertEqual(self.snapshot()['weekly']['state'],'failed')
    def test_metadata_seed_date_and_primary_artifact_tamper_rejected(self):
        for change in [{'random_seed':18},{'logical_date':'2031-01-05'},{'status':'failed'}]:
            with self.subTest(change=change):
                self.write('delivery/weekly-validation.json',{**self.validation,**change})
                self.assertEqual(self.snapshot()['weekly']['state'],'failed')
        self.write('delivery/weekly-validation.json',self.validation)
        (self.pred/'weekend_top_30_predicted_points.xlsx').write_bytes(b'changed')
        self.assertEqual(self.snapshot()['weekly']['state'],'failed')
    def test_one_bad_daily_artifact_does_not_erase_other_sex_or_weekly(self):
        (self.root/'delivery/export/publication/903.json').write_text('changed')
        r=self.snapshot();self.assertEqual(r['weekly']['state'],'ready')
        self.assertEqual(self.model(r)['race_picks_state'],'failed')
        self.assertEqual(self.model(r,'L')['race_picks_state'],'ready')
    def test_prepared_input_phase_and_event_plan_tamper_rejected(self):
        for change in [{'plan_sha256':'0'*64},{'logical_date':'2031-01-05'},
                       {'outputs':list(reversed(self.outputs))}]:
            with self.subTest(change=change):
                self.write('delivery/export/completion.json',{**self.completion,**change})
                r=self.snapshot();self.assertTrue(r['daily_error']);self.assertEqual(r['daily'],{})
                self.assertEqual(r['weekly']['state'],'ready')
    def test_coherently_changed_completion_cannot_replace_prepared_native_event(self):
        changed=copy.deepcopy(self.completion)
        changed['events'][0]['final_native_id']='999'
        # JSON copy preserves output/event reference contents separately.
        changed['outputs'][0]['event']['final_native_id']='999'
        self.write('delivery/export/completion.json',changed)
        result=self.snapshot()
        self.assertIn('preparation',result['daily_error'])
        self.assertEqual(result['daily'],{})

    def test_wrong_native_phase_cannot_bind_receipt_to_same_date(self):
        r=self.snapshot();e={**self.events[0],'source_native_id':'999'}
        with self.assertRaisesRegex(ValueError,'native phase'):
            receipts.model_receipt(r,event_key='x',source_sha256='b'*64,event=e,race_picks=True)
    def test_no_daily_receipt_is_pending_transport_not_empty_weekly(self):
        (self.root/'delivery/export/completion.json').unlink();r=self.snapshot()
        self.assertEqual(r['daily'],{});self.assertEqual(r['weekly']['state'],'ready')
    def test_invalid_or_missing_completion_clock_fails_primary(self):
        for time in [None,'2031-01-04T04:00:00Z','2031-01-04T05:00:00']:
            with self.subTest(time=time):
                report=copy.deepcopy(self.report);report['validation_completed_at']=time
                self.assertEqual(receipts.snapshot(self.root,report)['weekly']['state'],'failed')
