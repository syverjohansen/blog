"""Fictional durable recovery/report controls; no workflow/model/provider calls."""
import importlib.util
import hashlib
import io
import zipfile
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from datetime import date

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location('recovery_policy_test',ROOT/'.github/scripts/recovery_policy.py')
m=importlib.util.module_from_spec(spec);spec.loader.exec_module(m)

class RecoveryPolicyTests(unittest.TestCase):
    policy={'max_recoveries':3}
    def state(self,day='2026-12-27'):
        return m.load_state(None,date.fromisoformat(day))
    def failure(self,category='runtime_defect'):
        return dict(status='failure',failure_class=category,evidence_authenticated=True,
                    failed_steps=['Run complete blog test suite'],run_url='https://example.invalid/run/1',head_sha='a'*40)
    def test_defect_is_persisted_across_restart_and_next_date(self):
        state=self.state();m.observe_failure(state,'nc.yml',self.failure())
        saved=m.store_state(state,date(2026,12,27));fresh=m.load_state(json.loads(json.dumps(saved)),date(2026,12,28))
        self.assertEqual(m.decision(fresh,'nc.yml','nc/site',{},self.policy),('blocked','runtime_defect'))
        self.assertEqual(fresh['attempts'],{})
        self.assertEqual(fresh['alert_digest'],'')  # New-day alert, unchanged defect/counters.
        self.assertEqual(m.decision(fresh,'other.yml','other/site',{},self.policy),('retry','missing'))
    def test_noop_or_unrelated_success_does_not_clear_defect(self):
        state=self.state();m.observe_failure(state,'nc.yml',self.failure())
        for successful in ([],['Different step']):
            m.observe_failure(state,'nc.yml',dict(status='success',successful_steps=successful,evidence_authenticated=True))
            self.assertIn('nc.yml',state['holds'])
        m.observe_failure(state,'nc.yml',dict(status='success',successful_steps=['Run complete blog test suite']))
        self.assertIn('nc.yml',state['holds'])
        m.observe_failure(state,'nc.yml',dict(status='success',successful_steps=['Run complete blog test suite'],evidence_authenticated=True))
        self.assertNotIn('nc.yml',state['holds'])
    def test_transient_budget_survives_restart_and_cannot_decrease(self):
        state=self.state();state['attempts']['al/results']={'count':3}
        reloaded=m.load_state(m.store_state(state,date(2026,12,27)),date(2026,12,27))
        self.assertEqual(m.decision(reloaded,'al.yml','al/results',self.failure('transient_transport'),self.policy),('blocked','automatic_recovery_exhausted'))
        reloaded['attempts']['al/results']['count']=0
        with self.assertRaises(ValueError):m.store_state(reloaded,date(2026,12,27))
    def test_legacy_exhaustion_migrates_by_maximum(self):
        state=self.state();state['attempts']['al/results']={'count':1}
        saved=m.store_state(state,date(2026,12,27))
        state=m.load_state(saved,date(2026,12,27),{'date':'2026-12-27','attempts':{'al/results':{'count':3}}})
        self.assertEqual(state['attempts']['al/results']['count'],3)
        for value in (-1,True,'3'):
            with self.assertRaises(ValueError):m.load_state(None,date(2026,12,27),{'date':'2026-12-27','attempts':{'al/results':{'count':value}}})
    def test_unknown_or_unauthenticated_failure_never_retries(self):
        for fact in ({'status':'failure'},dict(self.failure('transient_transport'),evidence_authenticated=False)):
            self.assertEqual(m.decision(self.state(),'al.yml','al/results',fact,self.policy),('blocked','unknown_failure'))
        state=self.state();state['attempts']['al/results']={'count':1}
        self.assertEqual(m.decision(state,'al.yml','al/results',{},self.policy),('blocked','automatic_recovery_exhausted'))
    def test_provider_pending_waits_without_spending_budget(self):
        state=self.state()
        for category in ('not_final',):
            fact=dict(status=category,evidence_authenticated=True,context_matched=True)
            self.assertEqual(m.decision(state,'al.yml','al/results',fact,self.policy),('waiting_for_results',category))
        self.assertEqual(state['attempts'],{})
        self.assertEqual(m.failure_class({'status':'not_final'}),'unknown_failure')
        self.assertEqual(m.failure_class({'status':'not_final','evidence_authenticated':True,'context_matched':False}),'unknown_failure')
        self.assertEqual(m.decision(state,'al.yml','al/results',{'status':'unavailable','evidence_authenticated':True,'context_matched':False},self.policy),('blocked','source_unavailable'))
    def test_products_do_not_infer_model_or_live_match_from_green(self):
        base=dict(required=True,committed=False,public=False)
        for flags,expected in (({'pending':True},'waiting_for_results'),({'blocked':True},'blocked'),({'failed':True},'failed')):
            value=m.product_outcome(**base,**flags);self.assertEqual(value['outcome'],expected)
            self.assertIsNone(value['stages']['generated']);self.assertIsNone(value['stages']['live_verified'])
        self.assertEqual(m.product_outcome(required=False,committed=False,public=False)['outcome'],'no_event')
        value=m.product_outcome(required=True,committed=True,public=True,already_published=True)
        self.assertEqual(value['outcome'],'already_published');self.assertTrue(value['stages']['deployed']);self.assertIsNone(value['stages']['live_verified'])
    def test_state_capacity_fails_without_eviction_or_budget_reset(self):
        state=self.state();state['ledger']={str(i):{'count':3} for i in range(513)}
        with self.assertRaises(ValueError):m.store_state(state,date(2026,12,27))
        self.assertEqual(len(state['ledger']),513)
    def test_actual_neutral_cwd_script_requires_fixed_sibling_not_ambient_module(self):
        with tempfile.TemporaryDirectory() as name:
            root=Path(name);source=ROOT/'.github/scripts/release_supervisor.py'
            (root/source.name).write_bytes(source.read_bytes())
            (root/'recovery_policy.py').write_bytes((ROOT/'.github/scripts/recovery_policy.py').read_bytes())
            env=dict(os.environ);env.pop('PYTHONPATH',None)
            result=subprocess.run([sys.executable,'-B',str(root/source.name),'--help'],cwd='/',env=env,capture_output=True,text=True,timeout=10)
            self.assertEqual(result.returncode,0,result.stderr)
            (root/'recovery_policy.py').unlink()
            result=subprocess.run([sys.executable,'-B',str(root/source.name),'--help'],cwd='/',env=env,capture_output=True,text=True,timeout=10)
            self.assertNotEqual(result.returncode,0)


    def test_actual_planner_blocks_defect_but_publishes_independent_saved_fragments(self):
        from test_release_supervisor import ReleaseSupervisorTests as Fixture
        f=Fixture();f.setUp()
        f.snapshot['post']=f.snapshot['public']=False
        f.snapshot['results']['alpine']=self.failure()
        result=f.evaluate()
        self.assertEqual([a['key'] for a in result['actions']],['combined/publication'])
        self.assertEqual(result['sports']['alpine'],'blocked')
        self.assertEqual(result['problems'][0]['reason'],'runtime_defect')
        self.assertEqual(result['product_outcomes']['race_picks']['outcome'],'pending')
        f.snapshot['results']['alpine']={'status':'not_final','evidence_authenticated':True,'context_matched':True}
        result=f.evaluate();self.assertEqual(result['sports']['alpine'],'waiting_for_results')
        self.assertNotIn('alpine/results',[a['key'] for a in result['actions']])
    def test_actual_collector_authenticates_scope_and_classifies_failed_runtime(self):
        from unittest.mock import patch
        from test_release_supervisor import m as supervisor
        with tempfile.TemporaryDirectory() as name:
            root=Path(name);ski=root/'ski';blog=root/'blog';blog.mkdir()
            for _,(_,_,_,folder,_) in supervisor.SPECS.items():
                p=ski/f'elo/python/{folder}/polars/excel365/races.csv'
                p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,Distance\n12/28/2026,Sprint\n')
            repo='fixture/repo'
            stream=io.BytesIO()
            with zipfile.ZipFile(stream,'w') as archive:
                archive.writestr('alpine-results-update/report.json',json.dumps(dict(status='no_changes',provider_rating_pending=True,source_pending_race_count=0)))
            archive_raw=stream.getvalue()
            def run(workflow):
                return dict(id=sum(map(ord,workflow)),path='.github/workflows/'+workflow,
                    repository={'full_name':repo},head_repository={'full_name':repo},
                    head_branch='main',event='workflow_dispatch',head_sha='a'*40,
                    status='completed',conclusion='failure' if workflow in {'nordic-combined-site-data-update.yml','alpine-production-shadow.yml'} else 'success',
                    html_url='https://example.invalid/'+workflow,created_at='2026-12-27T03:00:00Z',updated_at='2026-12-27T04:00:00Z')
            def api(repository,endpoint,**kwargs):
                self.assertEqual(repository,repo)
                if endpoint.startswith('actions/workflows/'):
                    workflow=endpoint.split('/')[2];value=run(workflow)
                    # An untrusted newer fork never becomes a recovery target.
                    return {'workflow_runs':[dict(value,id=999,head_branch='feature'),value]}
                if '/artifacts?' in endpoint:
                    rid=int(endpoint.split('/')[2]);workflow=next(w for _,w,_,_,_ in supervisor.SPECS.values() if run(w)['id']==rid)
                    prefix=next(prefix for _,w,_,_,prefix in supervisor.SPECS.values() if w==workflow)
                    return {'artifacts':[dict(id=rid,name=f'{prefix}-2026-12-26-{rid}',expired=False,size_in_bytes=len(archive_raw),digest='sha256:'+hashlib.sha256(archive_raw).hexdigest(),workflow_run={'id':rid,'head_sha':'a'*40})]}
                if '/jobs?' in endpoint:
                    rid=int(endpoint.split('/')[2]);bad=rid==run('nordic-combined-site-data-update.yml')['id']
                    return {'total_count':1,'jobs':[{'name':'publish','steps':[dict(name='Check required runtime preflight',conclusion='failure' if bad else 'success')]}]}
                self.fail(endpoint)
            from datetime import datetime,timezone
            with patch.object(supervisor,'api',side_effect=api), patch.object(supervisor.subprocess,'check_output',return_value=archive_raw):
                snapshot=supervisor.collect(repo,ski,blog,date(2026,12,27),datetime(2026,12,27,5,tzinfo=timezone.utc))
            self.assertEqual(snapshot['required'],{})
            self.assertEqual(snapshot['results']['alpine']['status'],'unavailable')
            self.assertEqual(snapshot['results']['alpine']['job_status'],'success')
            self.assertTrue(snapshot['results']['alpine']['provider_pending_hint']['pending'])
            self.assertEqual(snapshot['site']['nordic-combined']['failure_class'],'runtime_defect')
            self.assertTrue(snapshot['site']['nordic-combined']['evidence_authenticated'])
            self.assertEqual(snapshot['forecasts']['alpine']['scope'],'workflow_failure_only')
            self.assertTrue(all(not rows for rows in snapshot['active'].values()))
            state={'holds':{'alpine-site-data-update.yml':dict(failed_steps=['Check required runtime preflight'],failure_class='runtime_defect')},'attempts':{}}
            supervisor.observe_recovery(snapshot,state)
            self.assertNotIn('alpine-site-data-update.yml',state['holds'])
            self.assertEqual(snapshot['results']['alpine']['status'],'unavailable')  # Data hold survives code-step qualification.
    def test_observer_sparse_closure_contains_policy_and_cli_remains_fixed(self):
        text=(ROOT/'.github/workflows/daily-release-supervisor.yml').read_text()
        self.assertIn('/.github/scripts/recovery_policy.py',text)


    def test_uncertain_or_accepted_post_never_repeats_without_later_run_receipt(self):
        state=self.state();fact=self.failure('transient_transport')
        fact.update(run_id='1',created_at='2026-12-27T01:00:00Z')
        for phase in ('pending','accepted'):
            state['attempts']['al/results']=dict(count=1,at='2026-12-27T02:00:00+00:00',
                dispatch_state=phase,preceding_run_id='1')
            self.assertEqual(m.decision(state,'al.yml','al/results',fact,self.policy),
                             ('blocked','awaiting_new_run_receipt'))
            newer=dict(fact,run_id='2',created_at='2026-12-27T02:01:00Z')
            self.assertEqual(m.decision(state,'al.yml','al/results',newer,self.policy),
                             ('retry','transient_transport'))


    def test_safe_maintenance_dispatch_inputs_are_declared_in_actual_workflows(self):
        import yaml
        from test_release_supervisor import ReleaseSupervisorTests as Fixture
        fixture=Fixture();fixture.setUp()
        for sport in ('alpine','biathlon'):
            fixture.snapshot['results'][sport]=self.failure('transient_transport')
        for sport in ('skijump','nordic-combined'):
            fixture.snapshot['site'][sport]=self.failure('transient_transport')
        actions=fixture.evaluate()['actions']
        self.assertEqual(len(actions),4)
        for action in actions:
            document=yaml.safe_load((ROOT/'.github/workflows'/action['workflow']).read_text())
            trigger=document.get('on',document.get(True));declared=trigger['workflow_dispatch']['inputs']
            self.assertLessEqual(set(action['inputs']),set(declared))
            self.assertEqual(action['inputs']['run_predictions'],'false')
            for name,value in action['inputs'].items():
                if declared[name]['type']=='boolean':self.assertIn(value,('true','false',True,False))
            if action['key'].endswith('/results'):
                self.assertEqual(action['inputs']['run_season_close'],'false')


    def test_missing_deleted_or_already_migrated_state_never_bootstraps_zero(self):
        from unittest.mock import patch
        from test_release_supervisor import m as supervisor
        for rows in ([],[dict(number=8,body='<!-- daily-release-state:2026-12-27 -->\n```json\n'+json.dumps(dict(date='2026-12-27',attempts={}))+'\n```\n<!-- daily-release-migrated:9 -->')]):
            with patch.object(supervisor,'api',return_value=rows):
                with self.assertRaises(ValueError):supervisor.remote_state('fixture/repo',date(2026,12,27))


    def test_duplicate_durable_records_on_different_pages_are_rejected(self):
        from unittest.mock import patch
        from test_release_supervisor import m as supervisor
        body=m.MARKER+'\n```json\n'+json.dumps(dict(schema_id=m.SCHEMA,ledger={},holds={}))+'\n```'
        pages=[[dict(number=1,body=body)]+[dict(body='other') for _ in range(99)],
               [dict(number=2,body=body)]]
        with patch.object(supervisor,'api',side_effect=pages):
            with self.assertRaises(ValueError):supervisor.remote_state('fixture/repo',date(2026,12,27))


    def test_green_noop_does_not_hide_unqualified_persisted_defect(self):
        from test_release_supervisor import ReleaseSupervisorTests as Fixture
        fixture=Fixture();fixture.setUp()
        fixture.snapshot.update(required={},fragments=[],post=False,public=False)
        fixture.state['holds']={'nc.yml':self.failure()}
        result=fixture.evaluate()
        self.assertEqual(result['publication']['status'],'no_work')
        self.assertEqual(result['product_outcomes']['race_picks']['outcome'],'no_event')
        self.assertEqual(result['status'],'needs_attention')
        self.assertIn('persisted_defect_unqualified',[p['reason'] for p in result['problems']])


    def test_known_forecast_workflow_failure_is_not_retried_as_missing_fragment(self):
        from test_release_supervisor import ReleaseSupervisorTests as Fixture
        fixture=Fixture();fixture.setUp()
        fixture.snapshot['fragments'].remove('alpine')
        fixture.snapshot['forecasts']={'alpine':dict(self.failure(),scope='workflow_failure_only')}
        result=fixture.evaluate()
        self.assertEqual(result['actions'],[])
        self.assertEqual(result['sports']['alpine'],'blocked')
        self.assertEqual(result['problems'][0]['reason'],'runtime_defect')
        self.assertEqual(result['sports']['biathlon'],'ready')


    def test_alpine_positive_pending_hints_only_block_never_certify_finality(self):
        for report in (dict(status='updated',provider_rating_pending=True,source_pending_race_count=0),
                       dict(status='updated',calendar_promotion_ready=False),
                       dict(status='waiting_for_results')):
            stream=io.BytesIO()
            with zipfile.ZipFile(stream,'w') as archive:archive.writestr('alpine-results-update/report.json',json.dumps(report))
            raw=stream.getvalue();artifact=dict(size_in_bytes=len(raw),digest='sha256:'+hashlib.sha256(raw).hexdigest())
            hint=m.alpine_pending_hint(raw,artifact)
            self.assertTrue(hint['pending']);self.assertNotIn('context_matched',hint)
        legacy=dict(status='no_changes')
        stream=io.BytesIO()
        with zipfile.ZipFile(stream,'w') as archive:archive.writestr('alpine-results-update/report.json',json.dumps(legacy))
        raw=stream.getvalue();artifact=dict(size_in_bytes=len(raw),digest='sha256:'+hashlib.sha256(raw).hexdigest())
        self.assertFalse(m.alpine_pending_hint(raw,artifact)['pending'])
        with self.assertRaises(ValueError):m.alpine_pending_hint(raw,dict(artifact,digest='sha256:'+'0'*64))
    def test_alpine_hint_schema_duplicate_and_oversize_controls(self):
        from unittest.mock import patch
        for body in ('{broken',json.dumps(dict(provider_rating_pending='false'))):
            stream=io.BytesIO()
            with zipfile.ZipFile(stream,'w') as archive:archive.writestr('alpine-results-update/report.json',body)
            raw=stream.getvalue();artifact=dict(size_in_bytes=len(raw),digest='sha256:'+hashlib.sha256(raw).hexdigest())
            with self.assertRaises(ValueError):m.alpine_pending_hint(raw,artifact)
        import warnings
        for names in (('alpine-results-update/report.json','alpine-results-update/report.json'),('../bad','alpine-results-update/report.json')):
            stream=io.BytesIO()
            with warnings.catch_warnings():
                warnings.simplefilter('ignore',UserWarning)
                with zipfile.ZipFile(stream,'w') as archive:
                    for name in names:archive.writestr(name,'{}')
            raw=stream.getvalue();artifact=dict(size_in_bytes=len(raw),digest='sha256:'+hashlib.sha256(raw).hexdigest())
            with self.assertRaises(ValueError):m.alpine_pending_hint(raw,artifact)
        stream=io.BytesIO()
        with zipfile.ZipFile(stream,'w',compression=zipfile.ZIP_DEFLATED) as archive:
            archive.writestr('alpine-results-update/report.json','x'*(512*1024+1))
        raw=stream.getvalue();artifact=dict(size_in_bytes=len(raw),digest='sha256:'+hashlib.sha256(raw).hexdigest())
        with patch.object(zipfile.ZipFile,'read',side_effect=AssertionError('oversize must not decompress')):
            self.assertTrue(m.alpine_pending_hint(raw,artifact)['pending'])


    def test_newer_runtime_failure_does_not_disappear_behind_old_usable_result(self):
        from test_release_supervisor import ReleaseSupervisorTests as Fixture, m as supervisor
        fixture=Fixture();fixture.setUp()
        fixture.snapshot['workflow_failures']={'alpine-site-data-update.yml':dict(self.failure(),scope='workflow_failure_only')}
        supervisor.observe_recovery(fixture.snapshot,fixture.state)
        self.assertIn('alpine-site-data-update.yml',fixture.state['holds'])
        result=fixture.evaluate()
        self.assertEqual(result['publication']['status'],'published')
        self.assertEqual(result['product_outcomes']['race_picks']['outcome'],'already_published')
        self.assertEqual(result['status'],'needs_attention')
        self.assertEqual(result['actions'],[])

if __name__=='__main__':unittest.main()
