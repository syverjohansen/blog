"""Explicit normal artifact transport; fictional local ZIP/Git/JSON only."""
import copy
import importlib
import importlib.util
import io
import json
import os
import subprocess
import textwrap
from types import ModuleType
from pathlib import Path
import sys
import unittest
from unittest.mock import patch
import zipfile

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location('observation_fixture_base',ROOT/'tests/test_result_intake_observation.py')
base=importlib.util.module_from_spec(spec);spec.loader.exec_module(base)
# Scoped normal package import; no ambient pipeline modules remain installed.
saved={k:v for k,v in sys.modules.items() if k=='pipelines' or k.startswith('pipelines.')}
old_path=list(sys.path)
try:
    for key in saved:sys.modules.pop(key)
    package=ModuleType('pipelines');package.__path__=[str(ROOT/'pipelines')]
    sys.modules['pipelines']=package
    sys.path.insert(0,str(ROOT))
    transport=importlib.import_module('pipelines.result_intake_transport')
finally:
    sys.path[:]=old_path
    for key in list(sys.modules):
        if key=='pipelines' or key.startswith('pipelines.'):sys.modules.pop(key)
    sys.modules.update(saved)

class TransportTests(unittest.TestCase):
    git=base.Observations.git

    def setUp(self):
        base.Observations.setUp(self)
        self.root=self.repo/'normal-runtime';self.root.mkdir()
        self.meta=dict(schema_version='nordicnumbers.cross-country-weekend-run/v1',
            ski_commit=self.commit,logical_date='2031-01-05',as_of_date='2031-01-05',
            n_simulations=1000,random_seed=123,publication={'status':'disabled'})
        self.metadata=self.root/'run_metadata.json';self.metadata.write_bytes(base.encoded(self.meta))
        self.original=self.metadata.read_bytes()
        self.selection=dict(schema_version=transport.SCHEMA,repository='fixture/blog',run_id='123',
            head_sha='b'*40,workflow_path=transport.WORKFLOW,cutoff='2031-01-04',artifact_id='456',
            artifact_name='ski-jumping-results-2031-01-04-123',archive_sha256='a'*64,
            publication_sha256=base.seal(self.final)[1],producer_contract_sha256=transport.CONTRACT)
        self.run=dict(id=123,repository={'full_name':'fixture/blog','id':12},
            head_repository={'full_name':'fixture/blog'},path=transport.WORKFLOW,head_sha='b'*40,
            event='workflow_dispatch',status='completed',conclusion='success')
        self.artifact=dict(id=456,name=self.selection['artifact_name'],expired=False,size_in_bytes=100,
            workflow_run=dict(id=123,head_sha='b'*40,repository_id=12,head_repository_id=12))
        self.archive=self.repo/'download.zip'
        self.pack()

    def pack(self, members=None):
        if members is None:
            members={transport.MEMBERS['report']:base.seal(self.report)[0],
                     transport.MEMBERS['publication']:base.seal(self.final)[0],
                     'ski-jumping-results-update/candidate/ladies_chrono.csv':b'UNREAD opaque non-input\n'}
        with zipfile.ZipFile(self.archive,'w') as archive:
            for name,raw in members.items():archive.writestr(name,raw)
        self.selection['archive_sha256']=transport.digest(self.archive.read_bytes())

    def bind(self):
        return transport.bind(root=self.root,selection_raw=json.dumps(self.selection),repository='fixture/blog',
            run_raw=base.encoded(self.run),artifact_raw=base.encoded(self.artifact),
            archive_path=self.archive,ski_repository=self.repo)

    def test_normal_artifact_populates_exact_metadata_and_observes_all_rows(self):
        result=self.bind()
        self.assertEqual(result['state'],'bound')
        after=json.loads(self.metadata.read_bytes())
        self.assertEqual({k:v for k,v in after.items() if k!='result_intakes'},self.meta)
        observation=transport.observe_result_intake
        # Use the actual observer attached to the helper import closure.
        reader=observation.__globals__['runtime_observations']
        observed,paths=reader(self.root,after,self.repo)
        self.assertEqual(len(observed),1)
        self.assertEqual(observed[0]['appearance_count'],3)
        self.assertEqual(observed[0]['rated_accepted_rows'],0)
        self.assertFalse(observed[0]['forecast_roster_admission'])
        self.assertEqual(observed[0]['reported_artifact_transport']['selection']['run_id'],'123')
        self.assertEqual(len(paths),8)
        self.assertEqual([e['entrants'][0] for e in observed[0]['events']],self.report['entrants'])

    def test_unaffected_products_and_model_parameters_are_unchanged(self):
        before=copy.deepcopy(self.meta)
        self.bind();after=json.loads(self.metadata.read_bytes())
        self.assertEqual({k:v for k,v in after.items() if k!='result_intakes'},before)
        self.assertEqual(after['result_intakes'][0]['cutoff'],'2031-01-04')
        for forbidden in ['roster','participation','model_admission','event_modes']:
            self.assertNotIn(forbidden,after)

    def test_no_gap_success_is_unavailable_without_metadata_promotion(self):
        self.pack({'ski-jumping-results-update/gap-report.json':b'{}'})
        self.selection['publication_sha256']=None
        result=self.bind()
        self.assertEqual(result['state'],'unavailable')
        self.assertEqual(self.metadata.read_bytes(),self.original)
        self.assertFalse((self.root/'result-intakes').exists())

    def test_expected_publication_cannot_be_missing_or_self_admitted(self):
        self.selection['publication_sha256']=None
        with self.assertRaisesRegex(ValueError,'external publication digest required'):self.bind()
        self.selection['publication_sha256']='e'*64
        self.pack({'ski-jumping-results-update/gap-report.json':b'{}'})
        with self.assertRaisesRegex(ValueError,'expected publication missing'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_partial_pair_is_corruption_not_a_no_gap_update(self):
        self.pack({transport.MEMBERS['report']:base.seal(self.report)[0]})
        with self.assertRaisesRegex(ValueError,'incomplete'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_source_and_external_final_digests_are_required(self):
        for key in ['archive_sha256','publication_sha256']:
            with self.subTest(key=key):
                original=self.selection[key];self.selection[key]='e'*64
                with self.assertRaisesRegex(ValueError,'digest differs'):self.bind()
                self.selection[key]=original
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_repacked_source_substitution_rejects_under_final_source_digest(self):
        self.report['entrants'][0]['source_label']='Changed source'
        self.pack()
        with self.assertRaisesRegex(ValueError,'report digest differs'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_run_and_artifact_provenance_negatives(self):
        original_run=copy.deepcopy(self.run);original_artifact=copy.deepcopy(self.artifact)
        changes=[lambda:self.run.update(head_sha='e'*40),
                 lambda:self.run.update(path='.github/workflows/unrelated.yml'),
                 lambda:self.run['head_repository'].update(full_name='fork/blog'),
                 lambda:self.run.update(conclusion='failure'),
                 lambda:self.artifact.update(expired=True),
                 lambda:self.artifact.update(name='latest'),
                 lambda:self.artifact['workflow_run'].update(id=124),
                 lambda:self.artifact.update(size_in_bytes=transport.MAX_ARCHIVE+1)]
        for change in changes:
            self.run=copy.deepcopy(original_run);self.artifact=copy.deepcopy(original_artifact);change()
            with self.subTest(change=change),self.assertRaises(ValueError):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_later_update_and_different_pinned_ski_reject(self):
        self.meta['as_of_date']='2031-01-03';self.metadata.write_bytes(base.encoded(self.meta))
        with self.assertRaisesRegex(ValueError,'future'):self.bind()
        self.meta['as_of_date']='2031-01-05';self.meta['ski_commit']='e'*40
        self.metadata.write_bytes(base.encoded(self.meta))
        with self.assertRaisesRegex(ValueError,'pinned normal Ski'):self.bind()

    def test_repeat_never_overwrites_completed_binding(self):
        self.bind();first=self.metadata.read_bytes()
        with self.assertRaisesRegex(ValueError,'already bound'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),first)

    def test_retained_producer_provenance_is_pinned_before_observation(self):
        self.bind()
        metadata=json.loads(self.metadata.read_bytes())
        path=self.root/'result-intakes/sj-123/run-provenance.json'
        path.write_bytes(path.read_bytes()+b' ')
        reader=transport.observe_result_intake.__globals__['runtime_observations']
        with self.assertRaisesRegex(ValueError,'digest differs'):
            reader(self.root,metadata,self.repo)

    def test_only_selected_json_is_decompressed(self):
        opened=[];original=zipfile.ZipFile.open
        def record(archive,name,*args,**kwargs):
            opened.append(name.filename if isinstance(name,zipfile.ZipInfo) else name)
            return original(archive,name,*args,**kwargs)
        with patch.object(zipfile.ZipFile,'open',record):self.bind()
        self.assertEqual(set(opened),set(transport.MEMBERS.values()))

    def test_unsafe_archive_and_bounded_members_reject_before_metadata(self):
        self.pack({'../escape':b'x'})
        with self.assertRaisesRegex(ValueError,'unsafe'):self.bind()
        self.pack()
        with patch.object(transport,'MAX_MEMBER',1):
            with self.assertRaisesRegex(ValueError,'bounded'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_download_receiver_bounds_actual_bytes_and_never_clobbers(self):
        path=self.repo/'receive.zip'
        with patch.object(transport,'MAX_ARCHIVE',3):
            with self.assertRaisesRegex(ValueError,'actual archive'):
                transport.receive_archive(io.BytesIO(b'1234'),path)
        with self.assertRaises(FileExistsError):transport.receive_archive(io.BytesIO(b'ok'),path)

    def test_selection_is_all_explicit_not_latest_or_unreviewed_contract(self):
        self.assertIsNone(transport.selection('','fixture/blog'))
        for key in ['archive_sha256','head_sha','producer_contract_sha256','artifact_id']:
            value=copy.deepcopy(self.selection);value.pop(key)
            with self.subTest(key=key),self.assertRaises(ValueError):
                transport.selection(json.dumps(value),'fixture/blog')
        self.selection['producer_contract_sha256']='e'*64
        with self.assertRaisesRegex(ValueError,'workflow/contract'):
            transport.selection(json.dumps(self.selection),'fixture/blog')

    def test_transport_reaches_unchanged_normal_phase_gate_without_model(self):
        self.bind()
        before=self.metadata.read_bytes()
        result=base.Observations.caller(self,self.root,[],initialize=False)
        self.assertEqual(self.metadata.read_bytes(),before)
        self.assertEqual(result['reason'],'missing independently verified phase/deadline plan')
        self.assertEqual(result['model'],{'state':'not_started','calls':0})
        self.assertEqual(result['source_updates'][0]['appearance_count'],3)

    def test_pending_other_sport_does_not_change_normal_xc_event_readiness(self):
        import ast
        import hashlib
        from datetime import datetime,timezone
        from types import SimpleNamespace
        def dependency(name):
            path=ROOT/'pipelines'/name
            if not path.is_file():path=ROOT.parent/'source/pipelines'/name
            spec=importlib.util.spec_from_file_location('supplied_'+name[:-3],path)
            module=importlib.util.module_from_spec(spec);spec.loader.exec_module(module)
            return module
        planner=dependency('forecast_event_readiness.py')
        coverage=dependency('forecast_coverage.py')
        path=ROOT/'pipelines/cross_country_weekend_delivery.py'
        function=next(n for n in ast.parse(path.read_text()).body
                      if isinstance(n,ast.FunctionDef) and n.name=='event_readiness')
        namespace=dict(json=json,hashlib=hashlib,plan_event=planner.plan_event,
            consumed_roster=coverage.consumed_roster,
            now=lambda:datetime(2031,1,4,8,tzinfo=timezone.utc),
            export=SimpleNamespace(require=base.observer.require,
                digest=lambda p:transport.digest(Path(p).read_bytes())))
        exec(compile(ast.Module(body=[function],type_ignores=[]),str(path),'exec'),namespace)
        schedule=self.repo/'schedule.csv';schedule.write_text('fictional exact schedule')
        args=SimpleNamespace(root=self.root,source_schedule=schedule,
            phase_authority_sha256='f'*64,logical_date='2031-01-04')
        authority=dict(forecast_deadline_utc='2031-01-04T09:00:00Z',
            families=[dict(sex='L',race_date='2031-01-04',qualification_roster_native_id='901',
                final_native_id='903',model_compatible=True)],
            modeled_events=[dict(sex='L',race_date='2031-01-04',source_race_id='901',
                distance='Sprint',technique='F',ms='0',earliest_phase_utc='2031-01-04T09:00:00Z')])
        gate=dict(status='participation_dependency_validated',public_fantasy_blocked=False)
        masks=dict(athletes=[dict(sex='L',canonical_athlete_id='42',events=[dict(
            race_id='901',probability=1,official=True,announced=False)])])
        baseline=namespace['event_readiness'](args,authority,gate,masks,dict(products={}))
        self.bind()
        metadata=json.loads(self.metadata.read_bytes())
        reader=transport.observe_result_intake.__globals__['runtime_observations']
        pending,_=reader(self.root,metadata,self.repo)
        updated=namespace['event_readiness'](args,authority,gate,masks,
            dict(products={},source_updates=pending))
        self.assertEqual(updated,baseline)
        self.assertEqual(updated[0]['generation']['state'],'ready')
        self.assertFalse(updated[0]['delivery']['generated'])

    def workflow_script(self,name):
        workflow=ROOT/'.github/workflows/cross-country-weekend-shadow.yml'
        section=workflow.read_text().split('      - name: '+name+'\n',1)[1].split('\n      - name:',1)[0]
        return textwrap.dedent(section.split('        run: |\n',1)[1])

    def test_actual_workflow_shell_downloads_only_exact_endpoints_and_binds(self):
        temp=self.repo/'runner-temp';temp.mkdir()
        binpath=self.repo/'bin';binpath.mkdir()
        (binpath/'python3').symlink_to(sys.executable)
        stub=binpath/'gh'
        stub.write_text('#!'+sys.executable+'\n'+textwrap.dedent(r"""
            import os,sys,json
            from pathlib import Path
            root=Path(os.environ['FIXTURE_API'])
            with (root/'calls.jsonl').open('a') as out:out.write(json.dumps(sys.argv[1:])+'\n')
            routes={'repos/fixture/blog/actions/runs/123':'run.json',
                    'repos/fixture/blog/actions/artifacts/456':'artifact.json',
                    'repos/fixture/blog/actions/artifacts/456/zip':'archive.zip'}
            if len(sys.argv)!=3 or sys.argv[1]!='api' or sys.argv[2] not in routes:raise SystemExit(9)
            sys.stdout.buffer.write((root/routes[sys.argv[2]]).read_bytes())
        """))
        stub.chmod(0o700)
        api=self.repo/'api';api.mkdir()
        (api/'run.json').write_bytes(base.encoded(self.run))
        (api/'artifact.json').write_bytes(base.encoded(self.artifact))
        (api/'archive.zip').write_bytes(self.archive.read_bytes())
        output=self.repo/'github-output'
        env={**os.environ,'PATH':str(binpath)+os.pathsep+os.environ.get('PATH',''),
             'PYTHONPATH':str(ROOT),'PYTHONDONTWRITEBYTECODE':'1','RUNNER_TEMP':str(temp),'SHADOW_ROOT':str(self.root),
             'GITHUB_REPOSITORY':'fixture/blog','GITHUB_OUTPUT':str(output),
             'RESULT_INTAKE_SELECTION':json.dumps(self.selection),'FIXTURE_API':str(api)}
        first=self.workflow_script('Validate explicit result-intake artifact selection')
        subprocess.run(['bash','-e','-o','pipefail','-c',first],env=env,cwd=ROOT,check=True,capture_output=True)
        values=dict(line.split('=',1) for line in output.read_text().splitlines())
        self.assertEqual(values,dict(selected='true',run_id='123',artifact_id='456'))
        env.update(RESULT_RUN_ID=values['run_id'],RESULT_ARTIFACT_ID=values['artifact_id'])
        # The normal relative checkout path is supplied by a local fixture only.
        # No source checkout is mutated: execute the exact step in a fresh working
        # directory with the normal relative Ski path pointing at fixture Git.
        work=self.repo/'work';(work/'external').mkdir(parents=True)
        (work/'external/ski').symlink_to(self.repo,target_is_directory=True)
        second=self.workflow_script('Bind selected normal result artifact to run metadata')
        completed=subprocess.run(['bash','-e','-o','pipefail','-c',second],env=env,cwd=work,capture_output=True)
        self.assertEqual(completed.returncode,0,completed.stderr.decode())
        calls=[json.loads(line) for line in (api/'calls.jsonl').read_text().splitlines()]
        self.assertEqual(calls,[['api','repos/fixture/blog/actions/runs/123'],
            ['api','repos/fixture/blog/actions/artifacts/456'],
            ['api','repos/fixture/blog/actions/artifacts/456/zip']])
        self.assertEqual(json.loads((self.root/'result-intake-transport-status.json').read_bytes())['state'],'bound')
        self.assertEqual(len(json.loads(self.metadata.read_bytes())['result_intakes']),1)

    def test_actual_selection_step_default_is_noop(self):
        temp=self.repo/'runner-temp';temp.mkdir()
        output=self.repo/'github-output'
        env={**os.environ,'PYTHONPATH':str(ROOT),'PYTHONDONTWRITEBYTECODE':'1','RUNNER_TEMP':str(temp),
            'GITHUB_REPOSITORY':'fixture/blog','GITHUB_OUTPUT':str(output),'RESULT_INTAKE_SELECTION':''}
        subprocess.run(['bash','-e','-o','pipefail','-c',self.workflow_script(
            'Validate explicit result-intake artifact selection')],env=env,cwd=ROOT,check=True,capture_output=True)
        self.assertEqual(output.read_text(),'selected=false\n')
        self.assertEqual(self.metadata.read_bytes(),self.original)
        self.assertEqual(list(temp.iterdir()),[])

    def test_actual_ski_sparse_layout_materializes_both_producer_products(self):
        paths={'queue':'elo/python/ski/polars/identity_review_queue.json',
               'raw_ledger':'elo/python/skijump/polars/excel365/raw_result_contexts.json'}
        for role,relative in paths.items():
            target=self.repo/relative;target.parent.mkdir(parents=True,exist_ok=True)
            self.git('mv',role+'.json',relative)
            self.final['accepted_intake_products'][role]['path']=relative
        source=self.repo/'elo/python/ski/polars/schedule_contract.py'
        source.write_text('# fictional normal runtime source\n')
        self.git('add',str(source));self.git('commit','-qm','fictional actual intake product layout')
        commit=self.git('rev-parse','HEAD')
        self.final.update(published_ski_commit=commit,observed_remote_commit=commit)
        self.meta['ski_commit']=commit;self.metadata.write_bytes(base.encoded(self.meta))
        self.selection['publication_sha256']=base.seal(self.final)[1];self.pack()
        before=self.metadata.read_bytes()
        workflow=(ROOT/'.github/workflows/cross-country-weekend-shadow.yml').read_text()
        step=workflow.split('      - name: Check out bounded ski runtime\n',1)[1].split('\n      - name:',1)[0]
        rules=textwrap.dedent(step.split('          sparse-checkout: |\n',1)[1])
        for path in paths.values():self.assertIn('/'+path+'\n',rules)
        env={**os.environ,'GIT_NO_LAZY_FETCH':'1','GIT_ALLOW_PROTOCOL':'',
             'GIT_NO_REPLACE_OBJECTS':'1','GIT_TERMINAL_PROMPT':'0'}
        def sparse(patterns):
            subprocess.run(['git','-C',str(self.repo),'sparse-checkout','set','--no-cone','--stdin'],
                input=patterns.encode(),env=env,check=True,capture_output=True)
        # Reproduce F1 with exactly the old omission, same commit/reports/ZIP.
        missing=rules
        for path in paths.values():missing=missing.replace('/'+path+'\n','')
        sparse(missing)
        self.assertTrue(source.is_file())
        self.assertTrue(all(not (self.repo/p).exists() for p in paths.values()))
        with self.assertRaises(FileNotFoundError):self.bind()
        self.assertEqual(self.metadata.read_bytes(),before)
        self.assertFalse((self.root/'result-intakes').exists())
        # Corrected actual checkout rules, not sparse disable/full materialization.
        sparse(rules)
        self.assertTrue(all((self.repo/p).is_file() for p in paths.values()))
        self.test_actual_workflow_shell_downloads_only_exact_endpoints_and_binds()

class AlpineTransportTests(unittest.TestCase):
    git = base.Observations.git
    bind = TransportTests.bind
    workflow_script = TransportTests.workflow_script

    def setUp(self):
        base.alpine_fixture(self)
        self.root=self.repo/'normal-runtime';self.root.mkdir()
        self.meta=dict(schema_version='nordicnumbers.cross-country-weekend-run/v1',
            ski_commit=self.commit,logical_date='2031-01-05',as_of_date='2031-01-05',
            n_simulations=1000,random_seed=123,publication={'status':'disabled'})
        self.metadata=self.root/'run_metadata.json';self.metadata.write_bytes(base.encoded(self.meta))
        self.original=self.metadata.read_bytes()
        self.selection=dict(schema_version=transport.SCHEMA,repository='fixture/blog',run_id='123',
            head_sha='b'*40,workflow_path=transport.AL_WORKFLOW,cutoff='2031-01-04',artifact_id='456',
            artifact_name='alpine-daily-pipeline-2031-01-04-123',archive_sha256='a'*64,
            publication_sha256=base.seal(self.final)[1],producer_contract_sha256=transport.AL_CONTRACT)
        self.run=dict(id=123,repository={'full_name':'fixture/blog','id':12},
            head_repository={'full_name':'fixture/blog'},path=transport.AL_WORKFLOW,head_sha='b'*40,
            event='workflow_dispatch',status='completed',conclusion='success')
        self.artifact=dict(id=456,name=self.selection['artifact_name'],expired=False,size_in_bytes=100,
            workflow_run=dict(id=123,head_sha='b'*40,repository_id=12,head_repository_id=12))
        self.archive=self.repo/'download.zip'
        self.pack()

    def pack(self, members=None):
        if members is None:
            members={transport.AL_MEMBERS['report']:base.seal(self.report)[0],
                     transport.AL_MEMBERS['publication']:base.seal(self.final)[0],
                     'alpine-results-update/report.json':b'{"legacy_report_untouched":true}',
                     'alpine-results-update/candidate/men_chrono.csv':b'UNREAD opaque history\n'}
        with zipfile.ZipFile(self.archive,'w') as archive:
            for name,raw in members.items():archive.writestr(name,raw)
        self.selection['archive_sha256']=transport.digest(self.archive.read_bytes())

    def test_allowlisted_profile_is_explicit_and_sj_default_is_unchanged(self):
        sj=transport.producer_profile()
        self.assertEqual(sj['workflow_path'],transport.WORKFLOW)
        self.assertEqual(sj['members'],transport.MEMBERS)
        self.assertEqual(sj['sector'],'JP')
        al=transport.producer_profile(transport.AL_WORKFLOW)
        self.assertEqual(al['members'],transport.AL_MEMBERS)
        self.assertEqual(al['sector'],'AL')
        al['members']['report']='changed'
        self.assertNotEqual(transport.producer_profile(transport.AL_WORKFLOW)['members']['report'],'changed')
        with self.assertRaises(ValueError):transport.producer_profile('unreviewed.yml')

    def test_bound_alpine_runtime_retains_all_raw_and_rated_subset_without_admission(self):
        self.assertEqual(self.bind()['state'],'bound')
        after=json.loads(self.metadata.read_bytes())
        self.assertEqual({k:v for k,v in after.items() if k!='result_intakes'},self.meta)
        self.assertEqual(after['result_intakes'][0]['sector'],'AL')
        reader=transport.observe_result_intake.__globals__['runtime_observations']
        values,paths=reader(self.root,after,self.repo)
        self.assertEqual(values[0]['appearance_count'],4)
        self.assertEqual(values[0]['rated_accepted_rows'],1)
        self.assertEqual(len(values[0]['events']),2)
        self.assertFalse(values[0]['forecast_roster_admission'])
        self.assertEqual(len(paths),8)
        self.assertTrue(all(e['raw_state']=='accepted' and e['complete_context'] is None
                            for e in values[0]['events']))
        for key in ['roster','participation','event_modes','model_admission']:
            self.assertNotIn(key,after)

    def test_wrong_workflow_contract_artifact_and_event_are_not_no_gap(self):
        original=copy.deepcopy(self.selection)
        for key,value in [('workflow_path',transport.WORKFLOW),
                          ('producer_contract_sha256',transport.CONTRACT),
                          ('artifact_name','ski-jumping-results-2031-01-04-123')]:
            self.selection=copy.deepcopy(original);self.selection[key]=value
            with self.subTest(key=key),self.assertRaises(ValueError):self.bind()
        self.selection=original
        self.report['events'][0]['source_native_event_id']='9999'
        self.final['source_report_sha256']=base.seal(self.report)[1]
        self.selection['publication_sha256']=base.seal(self.final)[1];self.pack()
        with self.assertRaisesRegex(ValueError,'actor differs|context conflict'):self.bind()
        self.assertEqual(self.metadata.read_bytes(),self.original)

    def test_run_and_artifact_provenance_rejects_wrong_sport_and_relation(self):
        TransportTests.test_run_and_artifact_provenance_negatives(self)

    def test_future_cutoff_and_wrong_published_ski_reject(self):
        TransportTests.test_later_update_and_different_pinned_ski_reject(self)

    def test_repacked_source_and_external_digest_substitution_reject(self):
        TransportTests.test_source_and_external_final_digests_are_required(self)
        TransportTests.test_repacked_source_substitution_rejects_under_final_source_digest(self)

    def test_wrong_members_partial_pair_and_legacy_absence_are_distinct(self):
        self.pack({transport.MEMBERS['report']:b'{}',transport.MEMBERS['publication']:b'{}'})
        with self.assertRaisesRegex(ValueError,'different producer'):self.bind()
        self.pack({transport.AL_MEMBERS['report']:base.seal(self.report)[0]})
        with self.assertRaisesRegex(ValueError,'incomplete'):self.bind()
        self.pack({'alpine-results-update/report.json':b'{"status":"no_changes"}'})
        with self.assertRaisesRegex(ValueError,'expected publication missing'):self.bind()
        self.selection['publication_sha256']=None
        self.assertEqual(self.bind()['state'],'unavailable')
        self.assertEqual(self.metadata.read_bytes(),self.original)
        self.assertFalse((self.root/'result-intakes').exists())

    def test_only_alpine_pair_is_read_legacy_and_history_are_opaque(self):
        opened=[];original=zipfile.ZipFile.open
        def record(archive,name,*args,**kwargs):
            opened.append(name.filename if isinstance(name,zipfile.ZipInfo) else name)
            return original(archive,name,*args,**kwargs)
        with patch.object(zipfile.ZipFile,'open',record):self.bind()
        self.assertEqual(set(opened),set(transport.AL_MEMBERS.values()))

    def test_runtime_rejects_wrong_explicit_handoff_sector_and_provenance(self):
        self.bind();after=json.loads(self.metadata.read_bytes())
        reader=transport.observe_result_intake.__globals__['runtime_observations']
        wrong=copy.deepcopy(after);wrong['result_intakes'][0]['sector']='JP'
        with self.assertRaisesRegex(ValueError,'sector'):reader(self.root,wrong,self.repo)
        path=self.root/'result-intakes/al-123/run-provenance.json'
        path.write_bytes(path.read_bytes()+b' ')
        with self.assertRaisesRegex(ValueError,'digest differs'):reader(self.root,after,self.repo)

    def test_real_normal_caller_retains_phase_gate_and_no_model_calls(self):
        self.bind()
        result=base.Observations.caller(self,self.root,[],initialize=False)
        self.assertEqual(result['reason'],'missing independently verified phase/deadline plan')
        self.assertEqual(result['model'],{'state':'not_started','calls':0})
        self.assertEqual(result['source_updates'][0]['appearance_count'],4)

    def test_pending_alpine_does_not_change_independent_xc_readiness(self):
        TransportTests.test_pending_other_sport_does_not_change_normal_xc_event_readiness(self)

    def test_actual_sparse_workflow_shell_uses_alpine_roles_and_exact_endpoints(self):
        # Products use their actual accepted AL paths; no alternative root files.
        source=self.repo/'elo/python/ski/polars/schedule_contract.py'
        source.write_text('# fictional normal runtime source\n')
        self.git('add',str(source));self.git('commit','-qm','fictional normal source')
        self.commit=self.git('rev-parse','HEAD')
        self.final.update(published_ski_commit=self.commit,observed_remote_commit=self.commit)
        self.meta['ski_commit']=self.commit;self.metadata.write_bytes(base.encoded(self.meta))
        self.selection['publication_sha256']=base.seal(self.final)[1];self.pack()
        workflow=(ROOT/'.github/workflows/cross-country-weekend-shadow.yml').read_text()
        step=workflow.split('      - name: Check out bounded ski runtime\n',1)[1].split('\n      - name:',1)[0]
        rules=textwrap.dedent(step.split('          sparse-checkout: |\n',1)[1])
        raw_role=base.observer.AL_INTAKE_ROLES['raw_ledger']
        self.assertIn('/'+raw_role+'\n',rules)
        env={**os.environ,'GIT_NO_LAZY_FETCH':'1','GIT_ALLOW_PROTOCOL':'',
             'GIT_NO_REPLACE_OBJECTS':'1','GIT_TERMINAL_PROMPT':'0'}
        def sparse(patterns):
            subprocess.run(['git','-C',str(self.repo),'sparse-checkout','set','--no-cone','--stdin'],
                input=patterns.encode(),env=env,check=True,capture_output=True)
        sparse(rules.replace('/'+raw_role+'\n',''))
        with self.assertRaises(FileNotFoundError):self.bind()
        self.assertEqual(json.loads(self.metadata.read_bytes()),self.meta)
        self.assertFalse((self.root/'result-intakes').exists())
        sparse(rules)
        self.assertTrue((self.repo/raw_role).is_file())
        self.assertTrue(all(not (self.repo/p).exists() for p in base.observer.AL_HISTORY_ROLES))
        TransportTests.test_actual_workflow_shell_downloads_only_exact_endpoints_and_binds(self)


if __name__=='__main__':unittest.main()
