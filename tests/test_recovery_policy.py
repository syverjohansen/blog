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
                    failed_steps=['Run complete blog test suite'],run_url='https://example.invalid/run/1',head_sha='a'*40,
                    terminal=True,run_id='100',run_attempt=1,
                    created_at='2026-12-27T01:00:00Z',completed_at='2026-12-27T01:10:00Z')
    def success(self,**changes):
        value=dict(self.failure(),status='success',failed_steps=[],
                    successful_steps=['Run complete blog test suite'],run_id='200',
                    created_at='2026-12-27T02:00:00Z',completed_at='2026-12-27T02:10:00Z')
        value.update(changes);return value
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
        m.observe_failure(state,'nc.yml',self.success())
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
                    status='completed',run_attempt=1,conclusion='failure' if workflow in {'nordic-combined-site-data-update.yml','alpine-production-shadow.yml'} else 'success',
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
            state=self.state()
            old=dict(self.failure(),failed_steps=['Check required runtime preflight'],run_id='1')
            supervisor.recovery_policy.observe_failure(state,'alpine-site-data-update.yml',old)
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

    def test_ordered_success_only_and_old_failure_cannot_resurrect_hold(self):
        state=self.state();failure=self.failure();m.observe_failure(state,'nc.yml',failure)
        for changes in ({'run_id':'99'}, {'run_attempt':None}, {'terminal':False},
                        {'created_at':'2026-12-27T01:05:00Z'}, {'workflow':'other.yml'},
                        {'successful_steps':[]}):
            m.observe_failure(state,'nc.yml',self.success(**changes))
            self.assertIn('nc.yml',state['holds'])
        # A later attempt of the same immutable run has the same creation time.
        success=self.success(run_id='100',run_attempt=2,created_at=failure['created_at'])
        m.observe_failure(state,'nc.yml',success);self.assertNotIn('nc.yml',state['holds'])
        fresh=m.load_state(m.store_state(state,date(2026,12,27)),date(2026,12,28))
        m.observe_failure(fresh,'nc.yml',failure);self.assertNotIn('nc.yml',fresh['holds'])
        # Missing historical ordering is conservative, never reconstructed.
        fresh['holds']['legacy.yml']={'failed_steps':failure['failed_steps'],'failure_class':'runtime_defect'}
        m.observe_failure(fresh,'legacy.yml',self.success());self.assertIn('legacy.yml',fresh['holds'])

    def _caller_lifecycle(self,workflow,*,rollover_artifact=False,rerun=False):
        """Actual CLI caller/collector plus serialized durable state, fake GH only."""
        from contextlib import redirect_stdout
        from unittest.mock import patch
        from datetime import datetime,timezone
        from test_release_supervisor import m as supervisor
        repo='fixture/repo';step='Check required runtime preflight';phase=[0];queries=[]
        def run(rid,created,updated,conclusion,attempt=1,wf=workflow):
            return dict(id=rid,run_attempt=attempt,path='.github/workflows/'+wf,
                repository={'full_name':repo},head_repository={'full_name':repo},
                head_branch='main',event='workflow_dispatch',head_sha='a'*40,
                status='completed',conclusion=conclusion,html_url=f'https://example.invalid/{rid}',
                created_at=created,updated_at=updated)
        old=run(100,'2026-12-27T22:00:00Z','2026-12-27T22:10:00Z','success')
        failed=run(200,'2026-12-27T23:50:00Z','2026-12-27T23:55:00Z','failure')
        later=run(200 if rerun else 300,failed['created_at'] if rerun else '2026-12-28T00:10:00Z',
                  '2026-12-28T00:20:00Z','success',2 if rerun else 1)
        def api(repository,endpoint,**kwargs):
            self.assertEqual(repository,repo);self.assertEqual(kwargs.get('method','GET'),'GET');queries.append(endpoint)
            if endpoint.startswith('actions/workflows/'):
                wf=endpoint.split('/')[2]
                rows=([failed,old] if rollover_artifact or phase[0]==0 else [later,old]) if wf==workflow else []
                if rows and phase[0]==2 and not rollover_artifact and not rerun:
                    rows=[run(400,'2026-12-28T00:30:00Z','2026-12-28T00:35:00Z','success')]+rows
                # A newer fork is never a valid qualification receipt.
                if rows:rows=[dict(rows[0],id=999,head_branch='feature')]+rows
                return {'workflow_runs':rows}
            if endpoint=='actions/runs/200':return later if rerun and phase[0] else failed
            if '/artifacts?' in endpoint:
                rid=int(endpoint.split('/')[2])
                rows=[dict(id=10,name='alpine-daily-pipeline-2026-12-27-100',expired=False,
                           size_in_bytes=len(archive_raw),digest='sha256:'+hashlib.sha256(archive_raw).hexdigest(),
                           workflow_run={'id':100,'head_sha':'a'*40})] if rollover_artifact and rid==100 else []
                return {'artifacts':rows}
            if '/jobs?' in endpoint:
                rid=int(endpoint.split('/')[2])
                attempt=int(endpoint.split('/')[4]) if '/attempts/' in endpoint else 1
                conclusion=('skipped' if rid==400 else 'failure' if rid==200 and attempt==1 else
                            'skipped' if phase[0]==1 and not rollover_artifact and not rerun else 'success')
                return {'total_count':1,'jobs':[{'steps':[{'name':step,'conclusion':conclusion}]}]}
            self.fail(endpoint)
        stream=io.BytesIO()
        with zipfile.ZipFile(stream,'w') as z:z.writestr('alpine-results-update/report.json','{"status":"no_changes"}')
        archive_raw=stream.getvalue();saved=[None]
        with tempfile.TemporaryDirectory() as name:
            root=Path(name);ski=root/'ski';blog=root/'blog';blog.mkdir()
            for _,(_,_,_,folder,_) in supervisor.SPECS.items():
                path=ski/f'elo/python/{folder}/polars/excel365/races.csv';path.parent.mkdir(parents=True,exist_ok=True)
                path.write_text('Date,Distance\n01/01/2027,Sprint\n')
            for index in range(2 if rollover_artifact or rerun else 3):
                phase[0]=index;day=date(2026,12,27) if index==0 else date(2026,12,28)
                class Clock(datetime):
                    @classmethod
                    def now(cls,tz=None):return cls(day.year,day.month,day.day,23 if index==0 else 1,tzinfo=timezone.utc)
                args=['release_supervisor.py','--date',str(day),'--ski-root',str(ski),'--blog-root',str(blog),
                      '--state',str(root/'state.json'),'--report',str(root/'report.json')]
                with patch.object(supervisor,'api',side_effect=api),patch.object(supervisor,'datetime',Clock), \
                     patch.object(supervisor,'remote_state',side_effect=lambda repo,day:(supervisor.recovery_policy.load_state(saved[0],day),1)), \
                     patch.object(supervisor.subprocess,'check_output',return_value=archive_raw), \
                     patch.dict(os.environ,{'GITHUB_REPOSITORY':repo}),patch.object(sys,'argv',args),redirect_stdout(io.StringIO()):
                    supervisor.main()
                state=json.loads((root/'state.json').read_text());report=json.loads((root/'report.json').read_text())
                self.assertNotEqual(report['status'],'supervisor_failed')
                saved[0]=json.loads(json.dumps(supervisor.recovery_policy.store_state(state,day)))
                if index==0 or rollover_artifact or (index==1 and not rerun):
                    self.assertIn(workflow,state['holds'])
                    if rollover_artifact and index:self.assertEqual(state['holds'][workflow]['run_id'],'200')
                else:self.assertNotIn(workflow,state['holds'])
                if rollover_artifact and index:
                    self.assertEqual(report['snapshot']['results']['alpine']['run_id'],'100')
                    self.assertIn('actions/workflows/'+workflow+'/runs?per_page=10',queries)
            self.assertIn('actions/runs/200',queries)
            if rerun:self.assertIn('actions/runs/200/attempts/2/jobs?per_page=100',queries)

    def test_actual_caller_rollover_retains_newer_no_artifact_failure(self):
        self._caller_lifecycle('alpine-site-data-update.yml',rollover_artifact=True)

    def test_actual_caller_repaired_forecast_and_secondary_success_clear_but_noop_does_not(self):
        for workflow in ('alpine-production-shadow.yml','cross-country-individual-predictions.yml'):
            with self.subTest(workflow=workflow):self._caller_lifecycle(workflow)

    def test_actual_caller_same_run_later_attempt_uses_attempt_scoped_jobs(self):
        self._caller_lifecycle('alpine-production-shadow.yml',rerun=True)

if __name__=='__main__':unittest.main()
