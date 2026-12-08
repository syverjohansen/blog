"""Tiny synthetic integration controls; real reference read is opt-in and never activates."""
import copy,json,os,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from contextlib import ExitStack
from pipelines import alpine_legacy_snapshot as m
from pipelines import alpine_qualified_display as d
from pipelines import alpine_qualified_selection as selection
from pipelines.alpine_site_data import write_site_data,SiteDataError
from tests.test_alpine_qualified_display import Fixture
from tests.test_alpine_site_data import row,write_history

class SnapshotTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
        f=Fixture(self.root/'bundle');p=f.load();p.update(cohort_season=2027,cohort_authority_sha256=None,activation_receipt_sha256=None,source_bundle_schema=m.nine.LEGACY_SCHEMA,original_input_plan_sha256=m.BINDINGS['original_plan_sha256'],scope='exact_nine_through_2026-11-29_conditional',causal_prefix_certified=False,historical_parent_corrected=False)
        p['events'][0]['event'].update(season=2027,date=m.AS_OF)
        self.p=p;scope=[{**p['events'][0]['event'],'source_sha256':'1'*64,'parser_sha256':'2'*64}]
        self.bindings={**m.BINDINGS,'bundle_manifest_sha256':p['bundle_manifest_sha256']}
        self.r={**self.bindings,'schema_version':m.SCHEMA,'phase':'dated_qualified_projection','projection_sha256':d.digest(d.canonical(p)),'event_scope':scope,'as_of':m.AS_OF,'projection_components':list(selection.COMPONENTS),**{f:False for f in ('data_install_authorized','publication_authorized','model_execution_authorized','rating_replay_authorized')}}
        self.stack=ExitStack();self.addCleanup(self.stack.close)
        # This class exercises synthetic unselected/source-only fixtures; actual
        # issued admission is checked without mocks in the separate admission test.
        self.stack.enter_context(patch.object(m,'ACTIVE_SELECTION_SHA256',None))
        self.stack.enter_context(patch.object(m,'COUNTS',(1,5,2,5)));self.stack.enter_context(patch.object(m,'BINDINGS',self.bindings))

    def authority(self,r=None):
        raw=d.canonical(self.r if r is None else r);pin=d.digest(raw);stack=ExitStack()
        stack.enter_context(patch.object(m,'ACTIVE_SELECTION_SHA256',pin));stack.enter_context(patch.object(selection,'APPROVED_SELECTION_SHA256',frozenset({pin})))
        return stack,raw,pin

    def test_default_closed_and_no_registry_side_effect(self):
        with self.assertRaises(ValueError):m.receipt(d.canonical(self.r),d.digest(d.canonical(self.r)))
        with self.assertRaises(ValueError):m.compose(None,{})
        self.assertEqual(d.REGISTERED_ENGINES,{})
        self.assertIsNone(m.ACTIVE_SELECTION_SHA256)

    def test_legacy_receipt_and_derived_complete_four_component_projection(self):
        auth,raw,pin=self.authority()
        with auth:
            self.assertEqual(m.receipt(raw,pin),self.r)
            self.assertIs(m.inspect_projection(self.p,self.r),self.p)
        files=m.snapshot_files(self.p);self.assertEqual(len(files),6)
        one=files['qualified/'+m.AS_OF+'/L/3.json']
        self.assertEqual(one['rating_history'][0]['result_status'],'DNS2')
        self.assertEqual(one['official_results'],[]);self.assertFalse(one['latest_global_state'])
        self.assertEqual(one['current_ratings']['Elo'],1301)

    def test_rehashed_receipt_proof_scope_and_operation_mutations_reject(self):
        for field in self.bindings:
            r=copy.deepcopy(self.r);r[field]='f'*64
            auth,raw,pin=self.authority(r)
            with self.subTest(field=field),auth,self.assertRaises(ValueError):m.receipt(raw,pin)
        for field in ('data_install_authorized','publication_authorized','model_execution_authorized','rating_replay_authorized'):
            r=copy.deepcopy(self.r);r[field]=True;auth,raw,pin=self.authority(r)
            with self.subTest(field=field),auth,self.assertRaises(ValueError):m.receipt(raw,pin)
        r=copy.deepcopy(self.r);r['raw_history']={};auth,raw,pin=self.authority(r)
        with auth,self.assertRaises(ValueError):m.receipt(raw,pin)

    def test_actual_workflow_passes_only_git_bound_qualified_source(self):
        import os,re,textwrap
        workflow=(Path(__file__).resolve().parents[1]/'.github/workflows/alpine-site-data-update.yml').read_text()
        block=workflow.split('      - name: Generate all Alpine site artifacts',1)[1].split('      - name:',1)[0]
        code=textwrap.dedent(block.split('        run: |\n',1)[1]);code=re.sub(r'\$\{\{[^}]+\}\}','2027',code)
        for mode in ('absent','tracked','untracked'):
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as directory:
                root=Path(directory);ski=root/'external/ski';ski.mkdir(parents=True)
                def git(*args):return subprocess.check_output(['git','-C',str(ski),*args],stderr=subprocess.DEVNULL).decode().strip()
                git('init','-q');git('config','user.name','Fixture');git('config','user.email','fixture@example.invalid');(ski/'sentinel').write_text('keep')
                folder=ski/m.ROOT
                if mode=='tracked':folder.mkdir(parents=True);(folder/'manifest.json').write_text('{}')
                git('add','.');git('commit','-qm','fictional accepted source');sha=git('rev-parse','HEAD')
                if mode=='untracked':folder.mkdir(parents=True);(folder/'manifest.json').write_text('{}')
                bin=root/'bin';bin.mkdir();capture=root/'args.json';uv=bin/'uv'
                uv.write_text('#!/usr/bin/env python3\nimport os,sys,json\nopen(os.environ["CAPTURE"],"w").write(json.dumps(sys.argv[1:]))\n');uv.chmod(0o755)
                run=subprocess.run(['bash','-e','-c',code],cwd=root,env={**os.environ,'PATH':str(bin)+os.pathsep+os.environ['PATH'],'CAPTURE':str(capture),'SKI_SHA':sha},capture_output=True,text=True)
                if mode=='untracked':self.assertNotEqual(run.returncode,0);self.assertFalse(capture.exists())
                else:
                    self.assertEqual(run.returncode,0,run.stderr);args=json.loads(capture.read_text())
                    self.assertEqual('--qualified-ski-root' in args,mode=='tracked')
                    if mode=='tracked':self.assertEqual(args[args.index('--accepted-ski-sha')+1],sha)

    def test_fixed_source_composition_uses_existing_registry_only(self):
        from types import SimpleNamespace
        file=self.root/'fictional-engine';file.write_bytes(b'FICTIONAL ENGINE ONLY')
        engine=SimpleNamespace(__file__=str(file),source_code_sha256=lambda:m.nine.ENGINE_RUNTIME)
        ref={'path':str(self.root/'original'),'sha256':m.BINDINGS['original_plan_sha256']}
        auth,_,_=self.authority()
        with auth,patch.dict(d.REGISTERED_ENGINES,{},clear=True),patch.object(m.nine,'ENGINE_FILE',d.digest(file.read_bytes())):
            m.compose(engine,ref)
            self.assertEqual(set(d.REGISTERED_ENGINES),{m.ENGINE_ID})
            self.assertIs(d.REGISTERED_ENGINES[m.ENGINE_ID].validate_activation,m.validate_selection)
            with self.assertRaises(ValueError):m.compose(engine,ref)
        self.assertEqual(d.REGISTERED_ENGINES,{})

    def test_projection_rehashed_semantic_and_private_field_mutations(self):
        mutations=[lambda p:p['events'][0]['rows'].pop(),lambda p:p['athletes'].pop(),lambda p:p['events'][0]['rows'][0].update(place=999),lambda p:p['events'][0]['rows'][0].update(change=float('inf')),lambda p:p['events'][0]['rows'][0].update(fis_code='FOREIGN'),lambda p:p['events'][0]['rows'][0].update(source_sha256='f'*64),lambda p:p['events'][0]['rows'][0].update(Birthday='PRIVATE'),lambda p:p['athletes'][0]['official_results'][0].update(official_place=3),lambda p:p['athletes'][0].update(current_ratings={s:9 for s in d.STREAMS}),lambda p:p['events'][0]['rows'][2].update(result_status='DNS1'),lambda p:p.update(cohort_season=2028)]
        for i,mutate in enumerate(mutations):
            p=copy.deepcopy(self.p);mutate(p)
            with self.subTest(i=i),self.assertRaises((ValueError,KeyError)):m.inspect_projection(p,self.r)

    def test_exact_git_transport_all_members_and_unadmitted_reject(self):
        repo=self.root/'ski';folder=repo/m.ROOT;folder.mkdir(parents=True)
        projection=d.canonical(self.p);r={**self.r,'projection_sha256':d.digest(projection)};auth,raw,pin=self.authority(r)
        (folder/'projection.json').write_bytes(projection);(folder/'selection.json').write_bytes(raw)
        (folder/'manifest.json').write_bytes(d.canonical({'schema_version':m.TRANSPORT,'projection_sha256':d.digest(projection),'selection_sha256':pin}))
        def git(*args):return subprocess.check_output(['git','-C',str(repo),*args],stderr=subprocess.DEVNULL).decode().strip()
        git('init','-q');git('config','user.email','fixture@example.invalid');git('config','user.name','Fixture');git('add','.');git('commit','-qm','fictional derived snapshot');commit=git('rev-parse','HEAD')
        with patch.object(m,'ACTIVE_SELECTION_SHA256',None),self.assertRaises(ValueError):m.load_tracked(repo,commit)
        with auth:
            self.assertEqual(m.load_tracked(repo,commit),self.p)
            for name in ('projection.json','selection.json','manifest.json'):
                path=folder/name;old=path.read_bytes();path.write_bytes(old+b' ')
                with self.subTest(name=name),self.assertRaises(ValueError):m.load_tracked(repo,commit)
                path.write_bytes(old)

    def test_normal_exporter_preserves_latest_race0_points_and_unrelated_but_adds_all_components(self):
        men=self.root/'men.csv';ladies=self.root/'ladies.csv'
        for path,sex in ((men,'M'),(ladies,'L')):
            rows=[row(sex=sex,athlete_id=1,skier='Existing label',season=2026,race=0,event='Offseason',place=1,pelo=1400,elo=1400,date='2026-05-01'),row(sex=sex,athlete_id=1,skier='Existing label',season=2027,race=1,event='World Cup',place=1,pelo=1400,elo=1450,date=m.AS_OF),row(sex=sex,athlete_id=1,skier='Existing label',season=2027,race=2,event='World Cup',place=1,pelo=1450,elo=1500,date='2026-12-06')]
            if sex=='L':rows.insert(2,row(sex='L',athlete_id=2,skier='Second finisher',season=2027,race=1,event='World Cup',place=1,pelo=1300,elo=1301,date=m.AS_OF))
            write_history(path,rows)
        args=dict(men_history=men,ladies_history=ladies,season=2027)
        baseline=self.root/'baseline';candidate=self.root/'candidate';write_site_data(**args,output_root=baseline)
        with patch.object(m,'load_tracked',return_value=self.p):write_site_data(**args,output_root=candidate,qualified_ski_root=self.root,accepted_ski_sha='a'*40)
        for relative in ['L_chrono_current.json','M_chrono_current.json','L/2027/race_0.json','L/2027/race_2.json','M/2027/race_1.json','L_athlete_history_updates.json','L/skiers_0.json']:
            # Group naming is source-defined; use all existing group files below.
            if (baseline/relative).exists():self.assertEqual((baseline/relative).read_bytes(),(candidate/relative).read_bytes(),relative)
        new=json.loads((candidate/'L/2027/race_1.json').read_text());self.assertEqual(len(new),5);self.assertIn('DNS2',[r['result_status'] for r in new]);self.assertFalse(any(r['result_status']=='DNS1' for r in new))
        self.assertEqual(json.loads((candidate/'L_chrono_current.json').read_text())[0]['Pelo'],1500)
        summary=json.loads((candidate/'L/2027/summary.json').read_text());self.assertEqual(summary[1]['city'],'Levi');self.assertEqual(summary[1]['podium'],json.loads((baseline/'L/2027/summary.json').read_text())[1]['podium']);self.assertEqual(summary[1]['qualified_snapshot_as_of'],m.AS_OF)
        for rel in m.snapshot_files(self.p):self.assertTrue((candidate/rel).is_file(),rel)
        index=json.loads((candidate/'L_all_ids.json').read_text());self.assertEqual(index['1'],'Existing label');self.assertIn('5',index)
        self.assertNotIn('Points',json.dumps(m.snapshot_files(self.p)))

    def test_legacy_callback_after_original_proof_and_exact_scope(self):
        original=self.root/'original-plan';original.write_bytes(b'FICTIONAL ORIGINAL PLAN')
        ref={'path':str(original),'sha256':d.digest(original.read_bytes())}
        bindings={**self.bindings,'original_plan_sha256':ref['sha256']}
        eventraw=b''.join(d.canonical(e)+b'\n' for e in self.r['event_scope']);(self.root/'registry.jsonl').write_bytes(eventraw)
        manifest={'schema_version':m.nine.LEGACY_SCHEMA,'plan_sha256':ref['sha256'],'source_code_sha256':bindings['engine_runtime_sha256'],'identity_map_sha256':bindings['identity_map_sha256'],'event_registry_sha256':bindings['event_registry_sha256'],'checkpoint_sha256':bindings['checkpoint_sha256'],'K_receipt_sha256':bindings['K_receipt_sha256'],'files':{'event_registry':{'path':'registry.jsonl','sha256':d.digest(eventraw),'rows':1}}}
        raw=d.canonical(manifest);(self.root/'manifest.json').write_bytes(raw);bindings['bundle_manifest_sha256']=d.digest(raw)
        r={**self.r,**bindings};auth,raw,pin=self.authority(r)
        with auth,patch.object(m,'BINDINGS',bindings):
            self.assertTrue(m.validate_selection(self.root,manifest,ref,raw,pin))
            altered=copy.deepcopy(manifest);altered['schema_version']=d.BUNDLE_SCHEMA
            with self.assertRaises(ValueError):m.validate_selection(self.root,altered,ref,raw,pin)
            original.write_bytes(b'CHANGED ORIGINAL')
            with self.assertRaises(ValueError):m.validate_selection(self.root,manifest,ref,raw,pin)

    def test_actual_javascript_renderer_and_chronology(self):
        subprocess.run(['node',str(Path(__file__).with_name('alpine-qualified-snapshot.node.cjs'))],check=True,capture_output=True,text=True)

    def test_load_failure_leaves_output_untouched_and_no_null_source_overlay(self):
        target=self.root/'output'
        with self.assertRaises(SiteDataError):write_site_data(men_history=Path('/not-read'),ladies_history=Path('/not-read'),season=2027,output_root=target,qualified_ski_root=self.root,accepted_ski_sha=None)
        self.assertFalse(target.exists())
        with patch.object(m,'ACTIVE_SELECTION_SHA256','a'*64),self.assertRaises(SiteDataError):
            write_site_data(men_history=Path('/not-read'),ladies_history=Path('/not-read'),season=2027,output_root=target)
        self.assertFalse(target.exists())
        with self.assertRaises(SiteDataError):write_site_data(men_history=Path('/not-read'),ladies_history=Path('/not-read'),season=2027,output_root=target,qualified_ski_root=self.root,accepted_ski_sha='a'*40,race_observations_manifest=Path('/source-only'),race_observations_sha256='b'*64)
        self.assertFalse(target.exists())

if __name__=='__main__':unittest.main()
