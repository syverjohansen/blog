"""Synthetic batch scheduling/byte gates; real athlete data are never accessed."""
import copy
import csv
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from unittest.mock import patch

from pipelines import historical_xc_batch as b
from pipelines import historical_xc_benchmark as h
from pipelines import model_lab


class FakeDriver:
    """Explicit no-fit/no-draw test double, NOT actual execution evidence."""
    calls = []
    fail_call = None
    mutate_call = None
    def __init__(self, work, deadline):
        self.work = work
    def __call__(self, request, prefix):
        q = copy.deepcopy(request); self.calls.append(q)
        h.write(prefix.with_suffix('.request.json'),q)
        if self.fail_call == len(self.calls):
            raise RuntimeError('injected synthetic failure')
        if q['action'] == 'fit':
            Path(q['model_output']).write_bytes(b'SYNTHETIC TEST DOUBLE NO MODEL FIT '+q['event_date'].encode())
            out = {'action':'fit','fits':1,'binding':q['fit_binding'],'automatic_fit_policy':b.FIT_POLICY,'fit_nobs':96,'selected_feature_count':2,'latency_seconds':0}
        else:
            d = [{'athlete_id':id,'mean':80-i,'unadjusted_mean':78-i,'sd':5,'adjustment':2,'altitude_adj':0,'period_adj':2,'n_actual_races':8,'n_gam_fill':q['settings']['n_history_required']-8} for i,id in enumerate(q['athlete_ids'])]
            rows = [{'athlete_id':id,**{'top_'+str(k):1000 if i<k else 0 for k in [1,3,5,10,30]}} for i,id in enumerate(q['athlete_ids'])]
            probabilities=[{'athlete_id':x['athlete_id'],'mean_points':x['mean'],'sd_points':x['sd'],'simulation_sd':x['sd'],**{'prob_top_'+str(k):rows[i]['top_'+str(k)]/1000 for k in [1,3,5,10,30]}} for i,x in enumerate(d)]
            a = {'probabilities':probabilities,'counts':rows,'distributions':d,'rng_before':[q['simulation_seed'],1],'rng_after':[q['simulation_seed'],2],'latency_seconds':0}
            arms = {'current_extra_mean':a}
            if q['role']=='rolling_development':
                alt = copy.deepcopy(a)
                for x in alt['distributions']:
                    x.update(mean=x['unadjusted_mean'],adjustment=0,period_adj=0,altitude_adj=0)
                for x in alt['probabilities']:x['mean_points']-=2
                arms['no_extra_mean']=alt
            out = {'action':'forecast','fits':0,'fit_binding':q['fit_binding'],'settings':q['settings'],'n_simulations':1000,'arms':arms,'components':{x['athlete_id']:{'points':[x['unadjusted_mean']]*q['settings']['n_history_required'],'weights':[1]*q['settings']['n_history_required'],'fill_seed':q['fill_seeds'][i]} for i,x in enumerate(d)},'coverage':{'missing_any_prefix_history_ids':[],'median_fallback_ids':[]},'latency_seconds':0}
            if self.mutate_call == len(self.calls):
                out['arms']['current_extra_mean']['counts'].pop()
        h.write(prefix.with_suffix('.progress.json'),{'action':q['action'],'stages':{'fit':'completed'} if q['action']=='fit' else {a:'completed' for a in out['arms']}})
        h.write(prefix.with_suffix('.output.json'),out)
        return out


class BatchFixture(unittest.TestCase):
    def setUp(self):
        source=h.ROOT/'tests/fixtures/xc-historical-source-9cf562.R'
        self.assertEqual(h.digest(source),'9cf56275455dda9d411c03505e635de03de1493b8674aae4b0a8a82575582221')
        binding=patch.object(h,'SOURCE',source);binding.start();self.addCleanup(binding.stop)
        self.tmp=tempfile.TemporaryDirectory();self.root=Path(self.tmp.name)
        self.p=b.read(b.PROPOSAL)
        for e in self.p['events']:e['expected_observed_entries']=8
        history=[]
        for row in model_lab.synthetic_fixture()['history']:
            row={**self.p['events'][0]['event_key'],**row,'Date':row['Date'].replace('2019','2020'),'Season':2020,'Country':'Synthetic','Sex':'M','Event':'World Cup'}
            history.append({k:str(row[k]) for k in h.EVENT_KEYS+['ID','Place']+h.CHANNELS})
        for event in self.p['events']:
            for i,id in enumerate(model_lab.IDS):
                history.append({**event['event_key'],'ID':id,'Place':str(i+1),**{c:str(1400+30*i+math.sin(i)) for c in h.CHANNELS}})
                history.append({**history[-1],'Date':str(h.date.fromisoformat(event['event_key']['Date'])-__import__('datetime').timedelta(days=1)),'Race':'1'})
        history.append({**history[0],'Date':'2026-02-01','Season':'POISON','Place':'MUST_NOT_READ'})
        self.history=self.root/'history.csv'
        with self.history.open('w') as f:
            w=csv.DictWriter(f,fieldnames=history[0]);w.writeheader();w.writerows(history)
        self.p['history_sha256']=h.digest(self.history)
        self.proposal=self.root/'proposal.json';h.write(self.proposal,self.p)
        self.elev=self.root/'elevation.csv'
        with self.elev.open('w') as f:
            w=csv.DictWriter(f,fieldnames=['City','Country','Elevation']);w.writeheader()
            for city,country in sorted({(r['City'],r['Country']) for r in history}):w.writerow({'City':city,'Country':country,'Elevation':200})
        self.plan_dir=self.root/'frozen';self.plan=h.materialize_study_plan(self.p,self.history,self.plan_dir)
        self.patcher=patch.object(b,'PROPOSAL',self.proposal);self.patcher.start();self.addCleanup(self.patcher.stop)
        self.work=self.root/'work';b.plan_batch(self.plan_dir/'plan.json',self.history,self.elev,self.work,'synthetic-batch-test')
        binding=b.read(self.work/'inputs.json')
        self.release=self.root/'manual-release.json'
        self.manual={'schema_id':'nordicnumbers.manual-study-compute-release/v1','run_id':binding['run_id'],'inputs_file_sha256':h.digest(self.work/'inputs.json'),'plan_sha256':self.plan['plan_sha256'],'proposal_sha256':h.study_hash(self.p),'runtime_sha256':b.runtime(),'budget':b.LIMITS,'purpose':'one_conditional_field_development_pilot_no_adoption','retry_policy':'none'}
        h.write(self.release,self.manual);self.release_hash=h.digest(self.release)
        FakeDriver.calls=[];FakeDriver.fail_call=None;FakeDriver.mutate_call=None
    def tearDown(self):self.tmp.cleanup()
    def run_fake(self):return b.run_batch(self.work,self.release,self.release_hash,driver_factory=FakeDriver)
    def test_no_fit_default_binding_and_manual_gate(self):
        self.assertFalse(b.read(self.work/'inputs.json')['real_backend_enabled'])
        self.assertEqual(FakeDriver.calls,[])
        for sha in [None,'0'*64]:
            with self.assertRaises(ValueError):b.validate_release(self.work,self.release,sha)
        x=copy.deepcopy(self.manual);x['approved']=True;h.write(self.release,x)
        with self.assertRaises(ValueError):b.validate_release(self.work,self.release,h.digest(self.release))
        self.assertFalse((self.work/'execution-reserved').exists())
    def test_complete_schedule_cache_reuse_and_saved_recomputation(self):
        result=self.run_fake();ledger=b.read(self.work/'attempt-ledger.json')
        self.assertEqual(ledger['status'],'completed');self.assertEqual(len(ledger['cells']),50)
        self.assertEqual(sum(q['action']=='fit' for q in FakeDriver.calls),12)
        self.assertEqual(sum(q['action']=='forecast' for q in FakeDriver.calls),30) #24selection +6paired dispatches =36 actual sims
        self.assertEqual(sum(1 if q['role']=='settings_selection' else 2 for q in FakeDriver.calls if q['action']=='forecast'),36)
        self.assertEqual(result['event_count'],6);self.assertFalse(result['adoption_eligible'])
        self.assertEqual(b.verify_saved(self.work),result)
        self.assertTrue(b.read(self.work/'pilot-events.json')[-2]['already_seen'])
        forecasts=[q for q in FakeDriver.calls if q['action']=='forecast']
        self.assertEqual(len({q['fit_binding']['prepared_history_sha256'] for q in forecasts[:4]}),1)
        self.assertEqual(len({json.dumps(q['fill_seeds']) for q in forecasts[:4]}),1)
        self.assertEqual(len({q['simulation_seed'] for q in forecasts[:4]}),1)
        self.assertEqual({q['settings']['candidate_id'] for q in forecasts[:4]},{c['candidate_id'] for c in h.study_candidates(self.p)})
        self.assertTrue(all('labels' not in q and 'Place' not in q and 'parameter_source' not in q for q in FakeDriver.calls))
        with self.assertRaises(FileExistsError):self.run_fake()
    def test_partial_failure_and_postforecast_failure_leave_no_subset_aggregate(self):
        FakeDriver.fail_call=5
        with self.assertRaises(RuntimeError):self.run_fake()
        l=b.read(self.work/'attempt-ledger.json');self.assertEqual(l['status'],'failed');self.assertIsNone(l['metrics'])
        self.assertEqual(sum(c['status']=='failed' for c in l['cells']),1);self.assertTrue(any(c['status']=='completed' for c in l['cells']));self.assertTrue(any(c['status']=='pending' for c in l['cells']))
        self.assertFalse((self.work/'settings.json').exists())
    def test_corrupt_saved_forecast_detected_before_selection_lock(self):
        FakeDriver.mutate_call=4
        with self.assertRaisesRegex(ValueError,'field changed'):self.run_fake()
        self.assertIsNone(b.read(self.work/'attempt-ledger.json')['metrics']);self.assertFalse((self.work/'settings.json').exists())
    def test_cached_model_and_saved_output_bytes_are_verified(self):
        self.run_fake();path=self.work/self.p['events'][0]['event_key']['Date']/'fit.rds';path.chmod(0o600);path.write_bytes(path.read_bytes()+b'TAMPER')
        with self.assertRaisesRegex(ValueError,'byte hash'):b.verify_saved(self.work)
    def test_retagged_selection_winner_still_rejected(self):
        self.run_fake();path=self.work/'settings.json';r=b.read(path);r['selected_candidate_id']='H24_half730';r['settings']=h.study_candidates(self.p)[-1];r['receipt_id']='sha256:'+h.study_hash({k:v for k,v in r.items() if k!='receipt_id'});path.chmod(0o600);h.write(path,r)
        with self.assertRaises(ValueError):b.verify_saved(self.work)
    def test_source_input_plan_and_release_mismatches_reject_before_dispatch(self):
        for field in ['runtime_sha256','plan_sha256','inputs_file_sha256','budget','retry_policy']:
            r=copy.deepcopy(self.manual);r[field]='stale';h.write(self.release,r)
            with self.subTest(field=field),self.assertRaises(ValueError):b.run_batch(self.work,self.release,h.digest(self.release),driver_factory=FakeDriver)
        self.assertEqual(FakeDriver.calls,[])
        self.elev.write_text(self.elev.read_text()+'POISON,POISON,1\n')
        with self.assertRaisesRegex(ValueError,'bytes'):self.run_fake()
    def test_holdout_and_same_date_other_event_cannot_change_predictor_bytes(self):
        prep=h.learn_preparation_decay(b.point_rows(self.history,self.p['preparation_decay']['fit_before']),self.p,self.plan)
        e=self.plan['events'][0];a=self.root/'a';info=b.prepare_event(self.history,self.elev,self.p,e,prep,a)
        rows=list(csv.DictReader(self.history.read_text().splitlines()))
        for row in rows:
            if row['Date']>=e['event_key']['Date']:
                for c in h.CHANNELS:row[c]='-999999'
                row['Race']='9999' if row['Date']!=e['event_key']['Date'] else row['Race']
        # Same-date other event with absurd ratings/results: excluded before feature access.
        rows.append({**rows[0],'Date':e['event_key']['Date'],'Race':'888','Place':'POISON'})
        other=self.root/'perturbed.csv'
        with other.open('w') as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
        j=b.prepare_event(other,self.elev,self.p,e,prep,self.root/'b')
        self.assertEqual(info['prepared_history_sha256'],j['prepared_history_sha256'])
        self.assertEqual(info['period'],j['period'])
    def test_unknown_status_is_never_silently_dropped(self):
        rows=list(csv.DictReader(self.history.read_text().splitlines()));target=self.p['events'][0]['event_key']['Date']
        next(r for r in rows if r['Date']==target)['Place']='DNF'
        path=self.root/'unknown.csv'
        with path.open('w') as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
        with self.assertRaisesRegex(ValueError,'Unknown'):b.observed_field(path,self.p['events'][0]['event_key'])
    def test_metric_count_rng_and_component_counterexamples(self):
        self.run_fake();e=self.p['events'][-1];day=e['event_key']['Date'];selected=b.read(self.work/'settings.json')['selected_candidate_id'];o=b.read(self.work/day/(selected+'.output.json'));ids,labels,_=b.observed_field(self.history,e['event_key'])
        for kind in ['fractional','sum','nesting','rng','sd','mean','field','status']:
            x=copy.deepcopy(o);y=copy.deepcopy(labels)
            if kind=='fractional':x['arms']['current_extra_mean']['counts'][0]['top_1']=1000.0
            elif kind=='sum':x['arms']['current_extra_mean']['counts'][0]['top_1']=999
            elif kind=='nesting':x['arms']['current_extra_mean']['counts'][0]['top_3']=0
            elif kind=='rng':x['arms']['no_extra_mean']['rng_after'][0]+=1
            elif kind=='sd':x['arms']['no_extra_mean']['distributions'][0]['sd']+=1
            elif kind=='mean':x['arms']['no_extra_mean']['distributions'][0]['mean']+=1
            elif kind=='field':x['arms']['no_extra_mean']['counts'].pop()
            else:y[0]['status']='UNKNOWN'
            with self.subTest(kind=kind),self.assertRaises(ValueError):b.verify_output(x,y,ids,paired=True)
    def test_public_projection_is_closed_and_private_bytes_encrypted(self):
        from cryptography.hazmat.primitives import serialization
        from cryptography.hazmat.primitives.asymmetric import rsa
        key=rsa.generate_private_key(public_exponent=65537,key_size=3072);pub=self.root/'synthetic.pub';pub.write_bytes(key.public_key().public_bytes(serialization.Encoding.PEM,serialization.PublicFormat.SubjectPublicKeyInfo))
        self.run_fake();summary=b.seal_work(self.work,pub,self.root/'public')
        serialized=json.dumps(summary)
        for id in model_lab.IDS:self.assertNotIn(id,serialized)
        self.assertNotIn('private_predictions',serialized);self.assertIsNone(summary['independent_retention']);self.assertFalse(summary['real_backend_enabled'])
        self.assertNotIn('SYNTHETIC TEST DOUBLE', (self.root/'public/private-study.envelope.json').read_text())


    def test_real_worker_cannot_bypass_supervisor_via_public_API(self):
        with patch.dict(os.environ,{},clear=True):
            with self.assertRaisesRegex(ValueError,'supervisor'):b.run_batch(self.work,self.release,self.release_hash)
        ledger=b.read(self.work/'attempt-ledger.json');self.assertEqual(ledger['status'],'failed');self.assertIsNone(ledger['metrics']);self.assertEqual(FakeDriver.calls,[])
    def test_retagged_external_plan_contradiction_rejected_by_actual_metadata(self):
        plan=copy.deepcopy(self.plan);plan['events'][0]['prior_row_reference_sha256']='f'*64
        plan=h.bind_study_plan(plan,self.p,plan['preparation_evidence']);path=self.root/'retagged-plan.json';h.write(path,plan)
        with self.assertRaisesRegex(ValueError,'actual source/data bytes'):b.plan_batch(path,self.history,self.elev,self.root/'new','synthetic-other')
    def test_mutated_cache_during_forecast_is_rejected_without_subset_metrics(self):
        class Mutator(FakeDriver):
            def __call__(self,q,prefix):
                result=super().__call__(q,prefix)
                if q['action']=='forecast':
                    path=Path(q['model_output']);path.chmod(0o600);path.write_bytes(path.read_bytes()+b'bad')
                return result
        with self.assertRaisesRegex(ValueError,'byte hash'):b.run_batch(self.work,self.release,self.release_hash,driver_factory=Mutator)
        self.assertIsNone(b.read(self.work/'attempt-ledger.json')['metrics']);self.assertFalse((self.work/'settings.json').exists())
    def test_second_arm_failure_preserves_first_execution_and_closes_validation(self):
        class SecondArm(FakeDriver):
            def __call__(self,q,prefix):
                if q['action']=='forecast' and q['role']=='rolling_development':
                    h.write(prefix.with_suffix('.request.json'),q)
                    h.write(prefix.with_suffix('.progress.json'),{'action':'forecast','stages':{'current_extra_mean':'completed','no_extra_mean':'running'}})
                    raise RuntimeError('injected second arm failure after first completed')
                return super().__call__(q,prefix)
        with self.assertRaises(RuntimeError):b.run_batch(self.work,self.release,self.release_hash,driver_factory=SecondArm)
        ledger=b.read(self.work/'attempt-ledger.json');self.assertIsNone(ledger['metrics'])
        day=self.p['events'][6]['event_key']['Date'];rows={c['arm']:c for c in ledger['cells'] if c.get('event_date')==day and c['kind']=='simulation'}
        self.assertEqual(rows['current_extra_mean']['execution_state'],'completed');self.assertEqual(rows['no_extra_mean']['execution_state'],'running')
        self.assertTrue(all(c['status']=='failed' for c in rows.values())) #validation failed; no subset aggregate
        self.assertTrue((self.work/'settings.json').exists())
    def test_forged_losses_and_forecasts_still_rejected_after_retagged_index(self):
        self.run_fake();path=self.work/'settings.json';r=b.read(path);r['selected_candidate_id']='H24_half730';r['settings']=h.study_candidates(self.p)[-1];r['receipt_id']='sha256:'+h.study_hash({k:v for k,v in r.items() if k!='receipt_id'});path.chmod(0o600);h.write(path,r)
        index=b.read(self.work/'artifact-index.json');index['settings.json']=h.digest(path);b.atomic(self.work/'artifact-index.json',index)
        with self.assertRaisesRegex(ValueError,'winner'):b.verify_saved(self.work)
    def test_saved_request_changed_seed_detected_even_with_retagged_artifact_index(self):
        self.run_fake();day=self.p['events'][0]['event_key']['Date'];path=self.work/day/'H10_half180.request.json';q=b.read(path);q['simulation_seed']+=1;path.chmod(0o600);h.write(path,q)
        index=b.read(self.work/'artifact-index.json');index[str(path.relative_to(self.work))]=h.digest(path);b.atomic(self.work/'artifact-index.json',index)
        with self.assertRaisesRegex(ValueError,'seed changed'):b.verify_saved(self.work)
    def test_missing_artifact_index_entry_rejected_not_silently_recomputed(self):
        self.run_fake();index=b.read(self.work/'artifact-index.json');index.pop(self.p['events'][0]['event_key']['Date']+'/fit.rds');b.atomic(self.work/'artifact-index.json',index)
        with self.assertRaisesRegex(ValueError,'Complete retained'):b.verify_saved(self.work)
    def test_outputs_cannot_target_repository_or_reuse_existing_directory(self):
        with self.assertRaisesRegex(ValueError,'outside'):b.outside_repository(h.ROOT/'static/internal-pilot')
        with self.assertRaises(FileExistsError):b.plan_batch(self.plan_dir/'plan.json',self.history,self.elev,self.work,'synthetic-batch-test')


    def check_supervisor_failure(self,raise_error):
        from cryptography.hazmat.primitives import serialization
        from cryptography.hazmat.primitives.asymmetric import rsa
        key=rsa.generate_private_key(public_exponent=65537,key_size=3072);pub=self.root/'supervisor-synthetic.pub';pub.write_bytes(key.public_key().public_bytes(serialization.Encoding.PEM,serialization.PublicFormat.SubjectPublicKeyInfo))
        def fail(*args,**kwargs):
            if raise_error:
                exc=OSError('injected monitor failure');exc.guard_cleanup={'termination_confirmed':True};raise exc
            ledger={'status':'started','cells':b.schedule(self.p),'metrics':None,'retry_authorized':False};ledger['cells'][2]['status']='running';b.atomic(self.work/'attempt-ledger.json',ledger)
            return {'returncode':-9,'termination_reason':'parent_wall_timeout','cleanup':{'termination_confirmed':True}}
        argv=['batch','execute','--work',str(self.work),'--release',str(self.release),'--release-sha256',self.release_hash,'--recipient-public-key',str(pub),'--public-output',str(self.root/'supervisor-public')]
        with patch.object(b.sys,'argv',argv),patch.object(h,'run_guarded',side_effect=fail):
            with self.assertRaises(SystemExit) as caught:b.main()
        self.assertEqual(caught.exception.code,1);summary=b.read(self.root/'supervisor-public/summary.json');self.assertEqual(summary['status'],'failed');self.assertIsNone(summary['metrics'])
        self.assertFalse(any(c['status']=='running' for c in b.read(self.work/'attempt-ledger.json')['cells']))
    def test_supervisor_timeout_closes_ledger_and_seals_failure(self):self.check_supervisor_failure(False)
    def test_supervisor_exception_closes_ledger_and_seals_failure(self):self.check_supervisor_failure(True)
    def test_copied_work_cannot_reuse_single_manual_release(self):
        other=self.root/'copied-work';shutil.copytree(self.work,other)
        with self.assertRaisesRegex(ValueError,'copied-work retries'):b.run_batch(other,self.release,self.release_hash,driver_factory=FakeDriver)
        self.assertEqual(FakeDriver.calls,[])

    def test_unconfirmed_termination_withholds_terminal_failure_sealing(self):
        from cryptography.hazmat.primitives import serialization
        from cryptography.hazmat.primitives.asymmetric import rsa
        key=rsa.generate_private_key(public_exponent=65537,key_size=3072);pub=self.root/'unverified-synthetic.pub';pub.write_bytes(key.public_key().public_bytes(serialization.Encoding.PEM,serialization.PublicFormat.SubjectPublicKeyInfo))
        argv=['batch','execute','--work',str(self.work),'--release',str(self.release),'--release-sha256',self.release_hash,'--recipient-public-key',str(pub),'--public-output',str(self.root/'must-not-seal')]
        with patch.object(b.sys,'argv',argv),patch.object(h,'run_guarded',side_effect=h.GuardCleanupError({'termination_confirmed':False})),patch.object(b,'seal_work') as seal:
            with self.assertRaises(h.GuardCleanupError):b.main()
            seal.assert_not_called()
        self.assertFalse((self.root/'must-not-seal').exists());ledger=b.read(self.work/'attempt-ledger.json');self.assertEqual(ledger['status'],'termination_unverified');self.assertIsNone(ledger['metrics'])


class ActualRBatchFixture(unittest.TestCase):
    """ONE tiny generated104-row fit, cache reused for all four configs+paired arm.

    This does NOT run the twelve-origin study or fit actual athletes.
    """
    setUp = BatchFixture.setUp
    tearDown = BatchFixture.tearDown
    @unittest.skipUnless(shutil.which('Rscript'),'Rscript required for source integration')
    def test_actual_source_fit_cache_all_configs_pair_and_rng_reset(self):
        needed=subprocess.run(['Rscript','--vanilla','-e','quit(status=if(all(vapply(c("dplyr","mgcv","leaps","jsonlite"),requireNamespace,logical(1),quietly=TRUE)))0 else 1)'],capture_output=True,text=True)
        if needed.returncode:self.skipTest('R integration dependencies unavailable')
        prep=h.learn_preparation_decay(b.point_rows(self.history,self.p['preparation_decay']['fit_before']),self.p,self.plan)
        e=self.plan['events'][0];day=e['event_key']['Date'];folder=self.root/'R-tiny';info=b.prepare_event(self.history,self.elev,self.p,e,prep,folder)
        binding={'fixture_only':'synthetic104_not_real_study','prepared_history_sha256':info['prepared_history_sha256']}
        request={'schema_id':'nordicnumbers.study-R-request/v1','action':'fit','event_date':day,'role':'settings_selection','production_source':str(h.SOURCE),'history_csv':info['history_csv'],'model_output':str(folder/'fit.rds'),'athlete_ids':info['athlete_ids'],'fit_binding':binding,'fit_seed':e['fit_seed'],'n_simulations':1000}
        driver=b.RStageDriver(folder,__import__('time').monotonic()+30,require_supervisor=False)
        answer=driver(request,folder/'fit');self.assertEqual(answer['fits'],1);self.assertEqual(answer['fit_nobs'],104);self.assertGreater(answer['selected_feature_count'],0)
        sha=h.digest(folder/'fit.rds');results=[]
        for i,setting in enumerate(h.study_candidates(self.p)):
            q={**request,'action':'forecast','settings':setting,'simulation_seed':e['simulation_seed'],'fill_seeds':[h.study_seed(self.p,day,'fill',id) for id in info['athlete_ids']],'elevation':info['elevation'],'period':info['period'],'role':'rolling_development'}
            result=driver(q,folder/('config'+str(i)));b.verify_output(result,b.read(folder/'labels.json'),info['athlete_ids'],paired=True);results.append((q,result))
            self.assertEqual(h.digest(folder/'fit.rds'),sha);self.assertEqual(result['fits'],0)
        # A/B/A proves no settings or global RNG contamination between fresh stages.
        q,original=results[0];repeat=driver(q,folder/'repeat');
        for arm in ['current_extra_mean','no_extra_mean']:
            for field in ['distributions','counts','rng_before','rng_after']:self.assertEqual(repeat['arms'][arm][field],original['arms'][arm][field])
        for field in ['components','settings','fit_binding']:self.assertEqual(repeat[field],original[field])
        self.assertEqual(h.digest(folder/'fit.rds'),sha)
        bad={**q,'settings':{'n_history_required':10}}
        with self.assertRaises(RuntimeError):driver(bad,folder/'incomplete')
        with self.assertRaises(RuntimeError):driver(request,folder/'refit') #immutable cache rejects second fit
        # Actual declarations loaded despite a poisoned script top level.
        poison=folder/'poison.R';marker=folder/'MUST_NOT_EXIST';poison.write_text(f"stop('TOP LEVEL MUST NOT RUN')\n"+h.SOURCE.read_text())
        inspected=driver({**q,'production_source':str(poison)},folder/'poison');self.assertEqual(inspected['fits'],0);self.assertFalse(marker.exists())


if __name__=='__main__':unittest.main()
