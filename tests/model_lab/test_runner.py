"""Small generated fixtures, actual production R declarations and two tiny fits."""
import copy
import json
import subprocess
import tempfile
import unittest
from pathlib import Path
from pipelines import model_lab as lab

class ModelLabTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp=tempfile.TemporaryDirectory(prefix='internal-model-lab-')
        cls.root=Path(cls.temp.name)
        cls.m=json.loads(lab.MANIFEST.read_text())
        cls.data=lab.synthetic_fixture()
        cls.out=cls.root/'actual-production-fixture'
        cls.report=lab.run_fixture(cls.m,cls.out)
        if cls.report['status']!='fixture_completed':raise AssertionError(cls.report)
    @classmethod
    def tearDownClass(cls):cls.temp.cleanup()
    def mcopy(self):return copy.deepcopy(self.m)
    def dcopy(self):return copy.deepcopy(self.data)
    def rehash(self,data):
        data['input_receipt']={k+'_sha256':lab.digest(data[k]) for k in ('history','events','outcomes')}
        return data
    def blocked(self,label,m=None,data=None,adapter=None):
        report=lab.run_fixture(m or self.m,self.root/label,data=data,adapter=adapter)
        self.assertEqual(report['status'],'blocked');self.assertIsNone(report['metrics'])
        self.assertEqual(len(report['terminal_event_arm_cells']),6)
        self.assertTrue(all(r['status']=='blocked' for r in report['terminal_event_arm_cells']))
        records=[json.loads(x) for x in (self.root/label/'attempts.jsonl').read_text().splitlines()]
        active=set()
        for r in records:
            key=(r['stage'],r['variant_id'],r['event_id'])
            if r['status']=='started':active.add(key)
            if r['status'] in ('completed','failed','blocked'):active.discard(key)
        self.assertFalse(active,'every started attempt must terminate')
        return report
    def test_actual_two_fit_end_to_end(self):
        self.assertEqual(self.report['coverage']['completed_event_arm_cells'],6)
        self.assertEqual(len(self.report['metrics']),3)
        self.assertFalse(self.report['automatic_adoption']);self.assertIsNone(self.report['public_summary'])
        self.assertTrue(self.report['learned_features'])
        for arm in lab.ARMS:
            receipt=json.loads((self.out/f'{arm}-fit-receipt.json').read_text())
            self.assertEqual(receipt['training_rows'],96)
            self.assertLess(receipt['fit_elapsed_ms'],5000) # tiny fit, not production runtime proof
            self.assertEqual(receipt['split_receipt']['rowset_sha256'],lab.digest(self.data['history']))
            self.assertEqual(receipt['coefficients_sha256'],self.report['learned_coefficients_sha256'])
            lab.checked_model(receipt,self.m,self.data)
        fits=[json.loads((self.out/f'{arm}-fit-receipt.json').read_text()) for arm in lab.ARMS]
        self.assertEqual(fits[0]['selected_features'],fits[1]['selected_features'])
        self.assertEqual(fits[0]['coefficients'],fits[1]['coefficients'])
        self.assertNotIn('feature_columns',self.m)
        self.assertNotIn('weights',self.m)
    def test_only_condition_toggle_changes_distributions(self):
        self.assertEqual(json.loads((self.out/'legacy-settings.request.json').read_text())['operation'],'select')
        self.assertEqual(json.loads((self.out/'legacy-selection.request.json').read_text())['operation'],'forecast')
        baseline=json.loads((self.out/'legacy-settings.response.json').read_text())
        candidate=json.loads((self.out/'no_extra_adjustment-settings.response.json').read_text())
        self.assertEqual(baseline['recipe'],candidate['recipe'])
        # Settings and selection-event forecast transcripts are separate artifacts.
        b=json.loads((self.out/'legacy-calibration.response.json').read_text())
        c=json.loads((self.out/'no_extra_adjustment-calibration.response.json').read_text())
        self.assertEqual(b['base_distributions'],c['base_distributions']);self.assertEqual(b['rng_before'],c['rng_before'])
        self.assertTrue(any(abs(d['adjustment'])>0 for d in b['base_distributions']))
        self.assertTrue(any(x['mean']!=y['mean'] for x,y in zip(c['base_distributions'],c['applied_distributions'])))
        for original,changed in zip(c['base_distributions'],c['applied_distributions']):
            for key in set(original)-{'mean','adjustment','period_adj','altitude_adj'}:self.assertEqual(original[key],changed[key])
            self.assertEqual(changed['mean'],max(0,min(100,original['unadjusted_mean'])))
            self.assertEqual(changed['adjustment'],0)
    def test_complete_immutable_artifact_manifest(self):
        manifest=json.loads((self.out/'SHA256SUMS.json').read_text())
        for path,digest in manifest.items():self.assertEqual(lab.file_hash(self.out/path),digest)
        with self.assertRaises(lab.LabError):lab.run_fixture(self.m,self.out)
        records=[json.loads(x) for x in (self.out/'attempts.jsonl').read_text().splitlines()]
        self.assertEqual(len([r for r in records if r['stage']=='forecast' and r['status']=='completed']),6)
        self.assertTrue(all(r['manifest_sha256']==lab.digest(self.m) for r in records))
    def test_no_current_outcome_in_fit_or_forecast_requests(self):
        for path in self.out.glob('*.request.json'):
            request=json.loads(path.read_text())
            self.assertNotIn('outcomes',request)
            self.assertNotIn('Place',request.get('event',{}))
            if request['operation']=='fit':self.assertTrue(all(r['Date']<='2019-12-31' for r in request['history']))
    def test_negative_source_model_split_and_manual_knobs(self):
        m=self.mcopy();m['source_sha256']='0'*64;self.blocked('bad-source',m=m)
        m=self.mcopy();m['windows']['calibration']['start']='2020-01-01';self.blocked('overlap',m=m)
        m=self.mcopy();m['variants'][1]['weights']=[1];self.blocked('manual-weights',m=m)
        m=self.mcopy();m['fit_policy']['features']='handpicked';self.blocked('manual-features',m=m)
        m=self.mcopy();m['adapter']='research-optimizer';self.blocked('wrong-adapter',m=m)
        fit=json.loads((self.out/'legacy-fit-receipt.json').read_text())
        wrong=copy.deepcopy(fit);wrong['training_sha256']='0'*64
        with self.assertRaisesRegex(lab.LabError,'input/source/split'):lab.checked_model(wrong,self.m,self.data)
        wrong=copy.deepcopy(fit);wrong['coefficients'][0]+=1
        with self.assertRaisesRegex(lab.LabError,'weight receipt'):lab.checked_model(wrong,self.m,self.data)
        wrong=copy.deepcopy(fit);model=self.root/'tampered.rds';model.write_bytes(Path(fit['model_path']).read_bytes()+b'bad');wrong['model_path']=str(model)
        with self.assertRaisesRegex(lab.LabError,'artifact hash'):lab.checked_model(wrong,self.m,self.data)
    def test_negative_input_availability_cohort_status_retention(self):
        data=self.dcopy();data['history'][0]['available_at']='2020-02-01T00:00:00Z';self.blocked('late-label',data=self.rehash(data))
        data=self.dcopy();data['events'][0]['feature_receipt']['available_at']='2020-02-01T00:00:00Z';self.blocked('late-feature',data=self.rehash(data))
        data=self.dcopy();data['events'][0]['athlete_ids'].pop();self.blocked('cohort',data=self.rehash(data))
        data=self.dcopy();data['outcomes']['synthetic:final'][-1]['Status']='UNKNOWN';self.blocked('unknown',data=self.rehash(data))
        data=self.dcopy();data['events'][0]['retention_receipt']=None;self.blocked('no-retention',data=self.rehash(data))
        data=self.dcopy();data['history'][0]['Place']=8;self.blocked('hash-mismatch',data=data)
        self.blocked('no-adapter')
        m=self.mcopy();m['simulation']['n']=float('nan');self.blocked('nonfinite-manifest',m=m)
    def test_dropped_forecast_cohort_detected(self):
        result=json.loads((self.out/'legacy-final.response.json').read_text());result['predictions'].pop()
        with self.assertRaisesRegex(lab.LabError,'cohort'):lab.validate_forecast(result,self.data['events'][-1],64)
        result=json.loads((self.out/'legacy-final.response.json').read_text());result['n_simulations']=65
        with self.assertRaisesRegex(lab.LabError,'N changed'):lab.validate_forecast(result,self.data['events'][-1],64)
        result=json.loads((self.out/'legacy-final.response.json').read_text());result['counts'][0]['top_1']+=1
        with self.assertRaises(lab.LabError):lab.validate_forecast(result,self.data['events'][-1],64)
    def test_partial_adapter_failure_no_success_subset(self):
        class Broken:
            def select(self,arm):raise lab.LabError('injected selection failure')
        report=self.blocked('adapter-failed',adapter=Broken())
        self.assertIn('injected',report['failure_reason'])
    def test_partial_forecast_failure_preserves_completed_and_blocked_cells(self):
        target=self.root/'partial-forecast-failure'
        class Partial(lab.ProductionAdapter):
            def forecast(self,arm,fit,data,event,index):
                if event['role']=='calibration':raise lab.LabError('injected forecast failure')
                return super().forecast(arm,fit,data,event,index)
        report=lab.run_fixture(self.m,target,data=self.data,adapter=Partial(self.m,target))
        self.assertEqual(report['status'],'blocked');self.assertIsNone(report['metrics'])
        cells={(r['variant_id'],r['event_id']):r['status'] for r in report['terminal_event_arm_cells']}
        self.assertEqual(len(cells),6)
        self.assertEqual(cells[('legacy','synthetic:selection')],'completed')
        self.assertEqual(cells[('legacy','synthetic:calibration')],'failed')
        self.assertEqual(sum(v=='blocked' for v in cells.values()),4)
        records=[json.loads(x) for x in (target/'attempts.jsonl').read_text().splitlines()]
        self.assertTrue(any(r['stage']=='forecast' and r['status']=='failed' for r in records))

    def test_manual_metrics_with_DNS_and_ties(self):
        event={'athlete_ids':['a','b','c','d']}
        outcomes=[{'athlete_id':a,'Place':i+1 if i<3 else None,'Status':'FINISHED' if i<3 else 'DNS'} for i,a in enumerate(event['athlete_ids'])]
        probabilities=[1,0,0,0];pred=[];counts=[]
        for i,a in enumerate(event['athlete_ids']):
            row={'athlete_id':a};count={'athlete_id':a}
            for k in (1,3,5,10,30):
                value=probabilities[i] if k==1 else (1 if k>=5 or i<3 else 0)
                row[f'prob_top_{k}']=value;count[f'top_{k}']=value*10
            pred.append(row);counts.append(count)
        score=lab.event_metrics({'predictions':pred,'counts':counts,'n_simulations':10},event,outcomes)
        self.assertEqual(score['brier_1'],0);self.assertEqual(score['brier_3'],0)
        self.assertEqual(score['n_known_nonfinish'],1);self.assertEqual(score['n_entries'],4)
        self.assertEqual(score['n_pairs'],3);self.assertEqual(score['ranking_pair_error'],.5)
    def test_top_level_poison_not_executed(self):
        poison=self.root/'production-with-poison.R';marker=self.root/'MUST-NOT-EXIST'
        poison.write_text(f"writeLines('bad', {json.dumps(str(marker))})\n"+(lab.ROOT/lab.SOURCE).read_text())
        request=self.root/'inspect.json';result=self.root/'inspect-response.json'
        lab.write(request,{'mode':'synthetic_fixture','operation':'inspect','production_source':str(poison),'parameter_source':str(lab.ROOT/lab.PARAMETERS)})
        run=subprocess.run(['Rscript','--vanilla',str(lab.ADAPTER),str(request),str(result)],capture_output=True,text=True,timeout=20)
        self.assertEqual(run.returncode,0,run.stderr);self.assertFalse(marker.exists())
        self.assertEqual(json.loads(result.read_text())['recipe']['functions'],json.loads((self.out/'legacy-fit.response.json').read_text())['recipe']['functions'])
    def test_real_boolean_and_unknown_registration_never_run(self):
        for document in ({'approved':True},{'experiment':'invented'}):
            path=self.root/'registration.json';lab.write(path,document)
            with self.assertRaises(lab.LabError):lab.real_registration_gate(path)
        # Even a hash in a stand-in trusted registry cannot enable the absent real backend.
        original=lab.ROOT
        fake=self.root/'stand-in-source';(fake/'internal/model_lab').mkdir(parents=True)
        document={'experiment':'registered-test'};path=self.root/'registered.json';lab.write(path,document)
        lab.write(fake/'internal/model_lab/approved_registrations.json',{'schema_version':'nordicnumbers.internal-model-lab/approval-registry-v1','approved':[lab.digest(document)]})
        try:
            lab.ROOT=fake
            with self.assertRaisesRegex(lab.RealExecutionDisabled,'not enabled'):lab.real_registration_gate(path)
        finally:lab.ROOT=original
        with self.assertRaises(lab.LabError):lab.output_directory(lab.ROOT/'content'/'internal-lab-must-not-exist')

if __name__=='__main__':unittest.main()
