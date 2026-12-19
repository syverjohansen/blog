"""Fictional late workflow; actual ordinary validators, no model/provider calls."""
import copy
from datetime import date
import hashlib
import importlib.util
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch
from pipelines import alpine_late_reconstruction as late
from pipelines import alpine_publication_candidate as normal
from pipelines.test_pipeline import PREDICTION_HEADERS
try:
    from .alpine_identity_fixture import write_fixture
except ImportError:
    from alpine_identity_fixture import write_fixture

EVENT={'sex':'L','native_id':'131604','race_date':'2026-12-18','discipline':'Super G','earliest_phase_utc':'2026-12-18T09:30:00Z'}
CLOCK='2026-12-18T22:01:00Z'

def document():
    rows=['AUDI FIS SKI WORLD CUP','St. Moritz (SUI)',"Women's START LIST SUPER-G",'FRI 18 DEC 2026','Number of Competitors: 62, Number of NSAs: 1']
    for i in range(1,63):rows += [f'{i} {1000+i} 1990 NOR',f'Athlete {i} Head']
    rows += ['Generation date : THU 17 DEC 2026','Time : 17:23 Document C51A']
    return {'creation_utc':'2026-12-17T17:23:00Z','pages':['\n'.join(rows)]}

def feature_fixture(workspace,prep,manifest,source_pins):
    """Fictional normal snapshot transport; no model or numeric computation."""
    workspace.mkdir(parents=True,exist_ok=True);(workspace/'input').mkdir(exist_ok=True)
    datasets=[];outputs=[];consumed={}
    names={'races.csv':'race_schedule','men_chrono.csv':'men_rating_history','ladies_chrono.csv':'ladies_rating_history','startlist_races_ladies.csv':'ladies_startlist'}
    for name,dataset_id in names.items():
        digest=prep['acquisition_files']['acquisition/'+name]
        target=workspace/'input'/name;target.write_text('Supplied materialized '+name+'\n')
        datasets.append({'dataset_id':dataset_id,'source_file':name,'source_sha256':digest,'rows':1})
        outputs.append({'dataset_id':dataset_id,'file':name,'rows':1,'sha256':late.sha(target)})
        if name in {'men_chrono.csv','ladies_chrono.csv'}:consumed[name.removesuffix('_chrono.csv')]=late.sha(target)
    snapshot={'schema_version':'nordicnumbers.alpine-input-snapshot/v1','snapshot_id':'fictional-content-bound','logical_date':late.DAY,'datasets':datasets}
    (workspace/'snapshot-create.json').write_text(json.dumps({'status':'passed','snapshot':snapshot}))
    (workspace/'snapshot-materialize.json').write_text(json.dumps({'status':'passed','snapshot':{'schema_version':snapshot['schema_version'],'snapshot_id':snapshot['snapshot_id'],'outputs':outputs}}))
    manifest['input_snapshot']=snapshot
    manifest['parameters'].update(alpine_feature_mode='legacy-classified',alpine_bundle_sha256=None)
    adapter=next(x for x in source_pins if x['path'].endswith('/content/post/shared/alpine_feature_state.R'))
    manifest['feature_state_receipt']={'mode':'legacy-classified','cutoff_exclusive':late.DAY,'terminal_state_coverage':False,'fields':[],'adapter_R_sha256':adapter['sha256'],'input_history_sha256':consumed}

class IntakeTests(unittest.TestCase):
    def test_full_published_pdf_order_wins_over_classified_result_order(self):
        field=late.pdf_field(document(),EVENT)
        participants=[dict(ID=str(100+i),FISCompetitorID=str(100+i),FisCode=str(1000+i),Name=f'Athlete {i}',Nation='NOR',Year='1990',Bib=str(i)) for i in range(1,63)]
        bound=late.bind_native_field(field,list(reversed(participants)))
        self.assertEqual([p['FisCode'] for p in bound],[str(1000+i) for i in range(1,63)])
    def test_native_code_name_nation_year_bib_and_full_set_are_conjunctive(self):
        field=late.pdf_field(document(),EVENT)
        good=[dict(ID=str(100+i),FISCompetitorID=str(100+i),FisCode=str(1000+i),Name=f'Athlete {i}',Nation='NOR',Year='1990',Bib=str(i)) for i in range(1,63)]
        for key,value in [('Nation','SWE'),('Year','1991'),('Bib','99'),('Name','Another person'),('FisCode','7777'),('FISCompetitorID','102')]:
            bad=copy.deepcopy(good);bad[0][key]=value
            with self.subTest(key=key),self.assertRaises(ValueError):late.bind_native_field(field,bad)
        with self.assertRaisesRegex(ValueError,'shrink'):late.bind_native_field(field,good[:-1])
    def test_postdeadline_document_missing_published_rows_and_men_scope_reject(self):
        for bad in [{**document(),'creation_utc':'2026-12-18T10:00:00Z'},
                    {**document(),'pages':[document()['pages'][0].replace('62 1062 1990 NOR\nAthlete 62 Head','')]}]:
            with self.assertRaises(ValueError):late.pdf_field(bad,EVENT)
        with self.assertRaisesRegex(ValueError,'finite women'):late.pdf_field(document(),{**EVENT,'sex':'M','native_id':'131711'})
    def test_real_git_pre_event_blob_authority_not_arbitrary_json_sha(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);subprocess.run(['git','init','-q',str(root)],check=True)
            data=root/'features.csv';data.write_text('ID,Date\n1,2026-12-17\n')
            subprocess.run(['git','-C',str(root),'add','features.csv'],check=True)
            import os
            env={**os.environ,'GIT_AUTHOR_DATE':'2026-12-17T12:00:00Z','GIT_COMMITTER_DATE':'2026-12-17T12:00:00Z'}
            subprocess.run(['git','-C',str(root),'-c','user.name=Fictional fixture','-c','user.email=fixture@example.invalid','commit','-qm','fictional input'],env=env,check=True)
            revision=subprocess.check_output(['git','-C',str(root),'rev-parse','HEAD'],text=True).strip()
            authority={**late.pin(data),'repository':str(root),'revision':revision,'repository_path':'features.csv'}
            self.assertEqual(late.verify_git_file(authority,EVENT['earliest_phase_utc']),data.resolve())
            data.write_text('ID,Date\n1,2026-12-18\n');forged={**authority,**late.pin(data)}
            with self.assertRaisesRegex(ValueError,'Git blob'):late.verify_git_file(forged,EVENT['earliest_phase_utc'])
    def test_module_loader_restores_import_state_and_rejects_ambient_dependency(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);dep=root/'late_fixture_dep.py';dep.write_text('VALUE=42\n')
            module=root/'replay.py';module.write_text('import late_fixture_dep\nVALUE=late_fixture_dep.VALUE\n')
            original=SimpleNamespace(__file__='/wrong/late_fixture_dep.py',VALUE=900)
            before_path=list(sys.path);before=sys.modules.get('late_fixture_dep');sys.modules['late_fixture_dep']=original
            try:
                with late.normal_module([late.pin(module),late.pin(dep)],module) as loaded:self.assertEqual(loaded.VALUE,42)
                self.assertIs(sys.modules['late_fixture_dep'],original);self.assertEqual(sys.path,before_path)
                with self.assertRaisesRegex(ValueError,'unpinned'):
                    with late.normal_module([late.pin(module)],module):pass
            finally:
                if before is None:sys.modules.pop('late_fixture_dep',None)
                else:sys.modules['late_fixture_dep']=before

class CandidateTests(unittest.TestCase):
    def setUp(self):
        t=tempfile.TemporaryDirectory();self.addCleanup(t.cleanup);self.root=Path(t.name)
        acquisition=self.root/'acquisition';identity=write_fixture(acquisition,logical_date=late.DAY,known_count=62,official_count=62,policy='omit-unresolved-v2')
        old=acquisition/'reports/sources/L-999.html';new=old.with_name('L-131604.html')
        new.write_text(old.read_text().replace('999','131604').replace('Slalom','Super G'));old.unlink()
        for path in [acquisition/'races.csv',acquisition/'startlist_races_ladies.csv']:
            path.write_text(path.read_text().replace('999','131604').replace('Slalom','Super G'))
        raw=json.loads(identity.read_text());raw['status']='passed';event=raw['events'][0]
        event['race_id']='131604';event['schedule_context']['Startlist']=event['schedule_context']['Startlist'].replace('999','131604');event['schedule_context']['Distance']='Super G'
        event.update(source_url=event['schedule_context']['Startlist'],source_file='reports/sources/L-131604.html',source_sha256=late.sha(new),source_bytes=new.stat().st_size)
        for i,actor in enumerate(event['source_participants'],1):actor.update(Year='1990',Bib=str(i))
        identity.write_text(json.dumps(raw));replay=json.loads((acquisition/'reports/replay.json').read_text())
        replay['races']=[{**copy.deepcopy(event),'source':'historical_result_proxy','result_fields_in_prediction_input':False}]
        replay['prediction_identity_report_sha256']=late.sha(identity);(acquisition/'reports/replay.json').write_text(json.dumps(replay))
        for name in ['men_chrono.csv','ladies_chrono.csv']:
            (acquisition/name).write_text('ID,Date\n1,2026-12-17\n')
        self.identity=identity;self.pdf=self.root/'published.pdf';self.pdf.write_bytes(b'%PDF supplied prior-startlist authority')
        field=late.pdf_field(document(),EVENT)
        source_rows=event['source_participants']
        prep={'schema_version':late.SCHEMA,'mode':late.MODE,'state':'INPUTS_PREPARED_NO_MODEL','feature_contract':copy.deepcopy(late.FEATURE_CONTRACT),'event':EVENT,'source_count':62,'modeled_count':62,
            'as_issued':False,'excluded_from_prematch_evaluation':True,'accepted_data_revision':'b'*40,'prepared_at':'2026-12-18T21:58:00Z','normal_identity_receipt':late.pin(identity),
            'published_field':late.pin(self.pdf),'native_identity_source':late.pin(new),'ordered_pdf_rows':field,'ordered_native_identity_rows':late.bind_native_field(field,source_rows),
            'acquisition_files':{str(p.relative_to(self.root)):late.sha(p) for p in acquisition.rglob('*') if p.is_file()}}
        self.prep=self.root/'PREPARED.json';self.prep.write_text(json.dumps(prep))
        self.source=self.root/'ladies_position_probabilities.json';self.source.write_text(json.dumps({'sheet_name':'Ladies Race 1','headers':list(PREDICTION_HEADERS),'rows':[[f'Athlete {i}',str(i),'NOR','L',100,*[100 if i<=n else 0 for n in [1,3,5,10,30]]] for i in range(1,63)]}))
        self.manifest=self.root/'normal-manifest.json'
        m={'schema_version':'nordicnumbers.pipeline-run/v1','pipeline_id':'alpine_current_season_smoke','run_id':'fictional-late-normal','logical_date':late.DAY,'status':'passed',
           'code':{'blog':{'commit_sha':'a'*40,'working_tree_dirty':False},'ski':{'commit_sha':'b'*40,'working_tree_dirty':False}},'task_outcomes':[{'task_id':'original-model-stub','status':'passed'}],
           'outputs':[{'file':self.source.name,'rows':62,'sha256':late.sha(self.source),'semantic_contract':'passed'}],
           'quality_results':{'schema':'passed','probability_bounds':'passed','probability_monotonicity':'passed','hugo_render':{'status':'passed'},'current_input_readiness':{'status':'passed','genders':['ladies']}},
           'parameters':{'n_simulations':10000,'random_seed':'20261218'},'completed_at':'2026-12-18T22:00:00Z','publication':{'status':'disabled'}}
        adapter=self.root/'content/post/shared/alpine_feature_state.R';adapter.parent.mkdir(parents=True);adapter.write_text('# supplied source-bound feature adapter\n')
        pins=[late.pin(Path(normal.__file__)),late.pin(adapter)]
        feature_fixture(self.root/'normal-workspace',prep,m,pins)
        binding=late.validate_feature_binding(prep,m,self.root/'normal-workspace',pins)
        self.manifest.write_text(json.dumps(m));self.execution=self.root/'EXECUTION.json'
        self.execution.write_text(json.dumps({'schema_version':late.SCHEMA,'mode':late.MODE,'state':'ORIGINAL_NORMAL_COMMAND_COMPLETED','normal_model_commands':1,'model_blog_revision':'a'*40,
            'preparation':late.pin(self.prep),'normal_manifest':late.pin(self.manifest),'normal_source_pins':pins,'feature_binding':binding,'controlled_environment':{'NORDIC_ALPINE_FEATURE_MODE':'legacy-classified'}}))
        self.execution_sha256=late.sha(self.execution)
    def build(self,output=None,**changes):
        args=dict(execution_path=self.execution,execution_sha256=self.execution_sha256,normal_manifest_path=self.manifest,identity_path=self.identity,preparation_path=self.prep,source_json=self.source,normal_checks=normal,output=output or self.root/'candidate',clock=CLOCK)
        args.update(changes);return late.build_candidate(**args)
    def test_actual_normal_quality_to_distinct_late_namespace_no_backdate_or_data_change(self):
        r=self.build();self.assertFalse(r['as_issued']);self.assertTrue(r['excluded_from_prematch_evaluation'])
        self.assertEqual(r['generated_at'],'2026-12-18T22:00:00+00:00');self.assertEqual(len(r['allowed_paths']),3)
        out=self.root/'candidate';dest=out/('data/'+late.NAMESPACE+'/'+self.source.name)
        self.assertEqual(self.source.read_bytes(),dest.read_bytes())
        fragment=(out/'race-picks/fragments/20261218/alpine.md').read_text()
        self.assertIn('not issued before the race',fragment);self.assertIn('131711 remains pending',fragment)
        meta=json.loads((out/('data/'+late.NAMESPACE+'/reconstruction.json')).read_text());self.assertNotIn('/private',json.dumps(meta))
        with self.assertRaisesRegex(ValueError,'never replace'):self.build()
    def test_model_manifest_timestamp_seed_scope_or_output_tamper_blocked(self):
        original=self.manifest.read_text();execution=self.execution.read_text()
        for key,value in [('completed_at','2026-12-18T09:00:00Z'),('logical_date','2026-12-17'),('status','failed')]:
            m=json.loads(original);m[key]=value;self.manifest.write_text(json.dumps(m));e=json.loads(execution);e['normal_manifest']=late.pin(self.manifest);self.execution.write_text(json.dumps(e))
            with self.subTest(key=key),self.assertRaises(Exception):self.build(output=self.root/key)
        self.manifest.write_text(original);self.execution.write_text(execution)
        self.source.write_text(self.source.read_text().replace('Athlete 1','Another label'))
        with self.assertRaises(ValueError):self.build()
    def test_stage_exact_allowlist_cas_idempotence_and_sibling_preservation(self):
        r=self.build();repo=self.root/'repo';repo.mkdir();subprocess.run(['git','init','-q',str(repo)],check=True)
        for rel in ['race-picks/fragments/20261218/ski-jumping.md','race-picks/fragments/20261218/nordic-combined.md','content/post/race-picks/20261218.md']:
            p=repo/rel;p.parent.mkdir(parents=True,exist_ok=True);p.write_text('existing source bytes\n')
        subprocess.run(['git','-C',str(repo),'add','.'],check=True);subprocess.run(['git','-C',str(repo),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','existing siblings'],check=True)
        head=subprocess.check_output(['git','-C',str(repo),'rev-parse','HEAD'],text=True).strip()
        before={str(p.relative_to(repo)):p.read_bytes() for p in repo.rglob('*.md')}
        with self.assertRaisesRegex(ValueError,'base changed'):late.stage(self.root/'candidate',repo,expected_head='0'*40)
        paths=late.stage(self.root/'candidate',repo,expected_head=head);self.assertEqual(paths,late.stage(self.root/'candidate',repo,expected_head=head))
        self.assertFalse((repo/'data/alpine/drafts/race-picks/20261218').exists())
        from pipelines.race_picks_aggregation import _predicted_winners, _validate_references
        normal_path=repo/'data/nordic-combined/drafts/race-picks/20261218/existing.json';normal_path.parent.mkdir(parents=True)
        normal_path.write_text(json.dumps({'headers':['Skier','Nation','Win'],'rows':[['Existing prematch winner','NOR',75]]}))
        existing='## Nordic combined\n\n{{< nordic-combined/datatable "nordic-combined/drafts/race-picks/20261218/existing" >}}\n'
        late_fragment=(repo/'race-picks/fragments/20261218/alpine.md').read_text()
        self.assertEqual(_predicted_winners(repo,existing),_predicted_winners(repo,existing+'\n'+late_fragment))
        self.assertEqual(len(_validate_references(repo,existing+'\n'+late_fragment)),2)
        for rel,body in before.items():self.assertEqual((repo/rel).read_bytes(),body)
        (repo/paths[0]).write_text('changed')
        with self.assertRaisesRegex(ValueError,'overwrite'):late.stage(self.root/'candidate',repo,expected_head=head)
    def test_existing_normal_publisher_completed_result_guard_unchanged(self):
        with self.assertRaisesRegex(Exception,'completed results'):
            normal.require_safe_actual_results([{'Time':'1:23','sex':'L','race_id':'131604'}],[{'source':'historical_result_proxy','sex':'L','race_id':'131604'}])

class FeatureBindingTests(unittest.TestCase):
    setUp = CandidateTests.setUp
    build = CandidateTests.build

    def test_feature_mode_bundle_cutoff_coverage_and_input_mutations_reject(self):
        original=self.manifest.read_text();execution=self.execution.read_text()
        changes=[('parameters','alpine_feature_mode','state-v1'),('parameters','alpine_bundle_sha256','f'*64),
                 ('feature_state_receipt','mode','state-v1'),('feature_state_receipt','cutoff_exclusive','2026-12-19'),
                 ('feature_state_receipt','terminal_state_coverage',True),('feature_state_receipt','fields',[{'state_date':'2026-12-18'}]),
                 ('feature_state_receipt','adapter_R_sha256','f'*64),('feature_state_receipt','input_history_sha256',{'men':'f'*64,'ladies':'e'*64})]
        for section,key,value in changes:
            m=json.loads(original);m[section][key]=value;self.manifest.write_text(json.dumps(m))
            e=json.loads(execution);e['normal_manifest']=late.pin(self.manifest);self.execution.write_text(json.dumps(e))
            with self.subTest(section=section,key=key),self.assertRaises(ValueError):self.build()
            self.assertFalse((self.root/'candidate').exists())
        self.manifest.write_text(original);self.execution.write_text(execution)

    def test_fully_rehashed_consumed_history_cannot_replace_closed_execution(self):
        # Model a producer boundary which already closed the actual execution
        # digest. Rehash every downstream assertion while leaving preparation
        # and original snapshot source hashes unchanged, as in E's probe.
        consumed=self.root/'normal-workspace/input/ladies_chrono.csv'
        consumed.write_text('ID,Date,Pelo\n1,2026-12-17,99999\n')
        report=self.root/'normal-workspace/snapshot-materialize.json';r=late.read(report)
        for row in r['snapshot']['outputs']:
            if row['file']=='ladies_chrono.csv':row['sha256']=late.sha(consumed)
        report.write_text(json.dumps(r))
        manifest=late.read(self.manifest);manifest['feature_state_receipt']['input_history_sha256']['ladies']=late.sha(consumed)
        self.manifest.write_text(json.dumps(manifest));execution=late.read(self.execution)
        execution['normal_manifest']=late.pin(self.manifest)
        execution['feature_binding']=late.validate_feature_binding(late.read(self.prep),manifest,self.root/'normal-workspace',execution['normal_source_pins'])
        self.execution.write_text(json.dumps(execution))
        self.assertNotEqual(late.sha(self.execution),self.execution_sha256)
        with self.assertRaisesRegex(ValueError,'externally admitted execution digest'):self.build()
        self.assertFalse((self.root/'candidate').exists())

    def test_snapshot_source_or_materialized_consumption_cannot_be_rebound(self):
        path=self.root/'normal-workspace/snapshot-create.json';original=path.read_text()
        created=json.loads(original);created['snapshot']['datasets'][1]['source_sha256']='f'*64
        path.write_text(json.dumps(created))
        with self.assertRaisesRegex(ValueError,'snapshot/source|substituted'):self.build()
        path.write_text(original)
        consumed=self.root/'normal-workspace/input/ladies_chrono.csv';consumed.write_text('future substituted states\n')
        with self.assertRaisesRegex(ValueError,'materialized'):self.build()
        self.assertFalse((self.root/'candidate').exists())

class NormalPreparationBoundaryTests(unittest.TestCase):
    def test_supplied_normal_boundary_keeps_pdf_order_results_separate_and_no_model(self):
        import contextlib, csv, os
        import pandas as pd
        from bs4 import BeautifulSoup
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);repo=root/'source-repo';repo.mkdir();out=root/'late-input'
            subprocess.run(['git','init','-q',str(repo)],check=True)
            history=pd.DataFrame([{'ID':i,'Date':'2026-12-17','Pelo':1300+i} for i in range(1,63)]+[{'ID':1,'Date':'2026-12-18','Pelo':99999}])
            for name in ['men.csv','ladies.csv']:history.to_csv(repo/name,index=False)
            row={'Date':'12/18/2026','Startlist':'https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=131604','Sex':'L','City':'St. Moritz','Country':'Switzerland','Distance':'Super G','Period':'2','Championship':'0','Race':'9'}
            pd.DataFrame([row]).to_csv(repo/'races.csv',index=False);(repo/'aliases.csv').write_text('fixture aliases\n')
            subprocess.run(['git','-C',str(repo),'add','.'],check=True)
            env={**os.environ,'GIT_AUTHOR_DATE':'2026-12-17T12:00:00Z','GIT_COMMITTER_DATE':'2026-12-17T12:00:00Z'}
            subprocess.run(['git','-C',str(repo),'-c','user.name=Fictional fixture','-c','user.email=fixture@example.invalid','commit','-qm','pre-event fixture'],env=env,check=True)
            revision=subprocess.check_output(['git','-C',str(repo),'rev-parse','HEAD'],text=True).strip()
            def authority(name):return {**late.pin(repo/name),'repository':str(repo),'revision':revision,'repository_path':name}
            pdf=root/'source.pdf';pdf.write_bytes(b'%PDF supplied backend boundary')
            url='https://assets.fis-ski.com/DB/v2/download/competition-attachment/abc-123.pdf'
            html=root/'source.html';html.write_text(f'<div data-ga-download="Start List" data-link="{url}"></div><div class="event-header__schedule"><span data-iso-date="2026-12-18T10:30:00+01:00"></span></div>')
            helper=root/'extract.swift';helper.write_text('// supplied extractor boundary')
            participants=[dict(ID=str(100+i),FISCompetitorID=str(100+i),FisCode=str(1000+i),Name=f'Athlete {i}',Nation='NOR',Year='1990',Bib=str(i)) for i in range(1,63)]
            calls=[]
            def filter_history(frame,day):
                calls.append('filter');return frame.loc[pd.to_datetime(frame.Date)<pd.Timestamp(day)].copy()
            def resolve(actors,prior,sex,aliases,omit_unresolved):
                calls.append('resolve');self.assertEqual([p['Bib'] for p in actors],[str(i) for i in range(1,63)])
                self.assertTrue((pd.to_datetime(prior.Date)<pd.Timestamp(late.DAY)).all())
                return [{**p,'ID':str(i)} for i,p in enumerate(actors,1)],dict(athletes=62,modeled_athletes=62,omitted_athletes=0)
            def build(race,actors,prior,probability_column,source):
                calls.append('build');self.assertEqual(probability_column,'Race1_Prob')
                return pd.DataFrame([{'Skier':p['Name'],'ID':p['ID'],'FISCompetitorID':p['FISCompetitorID'],'FisCode':p['FisCode'],'Nation':p['Nation'],'Race1_Prob':1} for p in actors])
            def identity_writer(output,day,events,status):
                late.write(output/'reports/prediction-identity-report.json',{'events':events,'status':status})
            api=SimpleNamespace(pd=pd,BeautifulSoup=BeautifulSoup,RACES_COLUMNS=tuple(row),
                parse_archived_results=lambda raw:(list(reversed(participants)),[{'Time':'1:12','Run1':'raw result retained'}]),
                validate_prediction_source=lambda *a:calls.append('source'),filter_history_before=filter_history,
                load_identity_aliases=lambda p:{},resolve_participant_identities=resolve,build_startlist=build,
                atomic_csv=lambda frame,p:frame.to_csv(p,index=False),write_prediction_identity_report=identity_writer)
            request={'schema_version':late.SCHEMA,'mode':late.MODE,'feature_contract':copy.deepcopy(late.FEATURE_CONTRACT),'event':EVENT,'as_issued':False,'excluded_from_prematch_evaluation':True,
                'published_startlist':{**late.pin(pdf),'url':url},'native_identity_html':late.pin(html),'pdf_extractor':late.pin(helper),
                'pre_race_schedule':authority('races.csv'),'men_history':authority('men.csv'),'ladies_history':authority('ladies.csv'),
                'identity_aliases':authority('aliases.csv'),'normal_source_files':[],'normal_replay_source':'supplied-api'}
            req=root/'request.json';req.write_text(json.dumps(request))
            with patch.object(late,'extract_pdf',return_value=document()),patch.object(late,'normal_module',return_value=contextlib.nullcontext(api)):
                receipt=late.prepare(req,late.sha(req),out)
            self.assertEqual(calls,['source','filter','filter','resolve','build']);self.assertEqual(receipt['normal_model_calls'],0)
            self.assertEqual(pd.read_csv(out/'acquisition/startlist_races_ladies.csv').FisCode.tolist(),[1000+i for i in range(1,63)])
            self.assertEqual((out/'acquisition/reports/sources/L-131604.html').read_bytes(),html.read_bytes())
            self.assertEqual(late.read(out/'acquisition/reports/actual-results.json')[0]['Time'],'1:12')
            self.assertNotIn('Time',pd.read_csv(out/'acquisition/startlist_races_ladies.csv').columns)
            positive=late.read(out.with_name(out.name+'-identity-resolution')/'resolution.json')
            self.assertEqual(positive['resolved_count'],62);self.assertEqual(positive['fits'],0)
            def resolve_missing(*args,**kwargs):
                actors,stats=resolve(*args,**kwargs);last=actors.pop()
                stats.update(modeled_athletes=61,omitted_athletes=1,omitted_identities=[{'sex':'L','fis_competitor_id':last['FISCompetitorID'],'fis_code':last['FisCode'],'fis_name':last['Name'],'fis_nation':last['Nation'],'reason':'missing','candidate_identities':[]}])
                return actors,stats
            api.resolve_participant_identities=resolve_missing
            held=root/'late-input-held'
            with patch.object(late,'extract_pdf',return_value=document()),patch.object(late,'normal_module',return_value=contextlib.nullcontext(api)):
                with self.assertRaisesRegex(ValueError,'full62 cannot be resolved'):late.prepare(req,late.sha(req),held)
            diagnostic=late.read(root/'late-input-held-identity-resolution/resolution.json')
            self.assertEqual(diagnostic['source_count'],62);self.assertEqual(diagnostic['resolved_count'],61)
            self.assertEqual(diagnostic['normal_resolution']['omitted_identities'][0]['fis_name'],'Athlete 62')
            self.assertEqual(diagnostic['normal_resolution']['omitted_identities'][0]['reason'],'missing')
            self.assertFalse(diagnostic['model_inputs_written']);self.assertEqual(diagnostic['R_invocations'],0)
            self.assertFalse(held.exists());self.assertFalse((held/'acquisition').exists())
            self.assertLess((root/'late-input-held-identity-resolution/resolution.json').stat().st_size,131072)

            self.assertEqual(receipt['modeled_count'],62)
            with self.assertRaisesRegex(ValueError,'already exists'):
                late.prepare(req,late.sha(req),out)

class IdentityReceiptWriteTests(unittest.TestCase):
    def setUp(self):
        t=tempfile.TemporaryDirectory();self.addCleanup(t.cleanup);self.root=Path(t.name)
        ref={'path':'private-input.csv','bytes':1,'sha256':'a'*64,'revision':'b'*40,'repository_path':'history.csv'}
        self.request={'event':EVENT,'men_history':ref,'ladies_history':ref}
    def emit(self,name='attempt',identity=None):
        return late.persist_identity_resolution(self.root/name,self.request,'f'*64,[],[],identity or {})
    def test_private_permissions_from_creation_under_permissive_umask(self):
        import os,stat
        previous=os.umask(0)
        try:path=self.emit()
        finally:os.umask(previous)
        self.assertEqual(stat.S_IMODE(path.parent.stat().st_mode),0o700)
        self.assertEqual(stat.S_IMODE(path.stat().st_mode),0o600)
    def test_partial_write_failure_leaves_no_partial_final_or_temporary(self):
        import os
        original=os.fdopen
        class BrokenWriter:
            def __init__(self,fd,mode):self.file=original(fd,mode)
            def __enter__(self):return self
            def __exit__(self,*args):self.file.close()
            def write(self,data):self.file.write(data[:17]);self.file.flush();raise OSError('supplied partial write failure')
        sibling=self.root/'unrelated';sibling.write_bytes(b'unchanged sibling')
        with patch.object(late.os,'fdopen',side_effect=BrokenWriter),self.assertRaisesRegex(OSError,'partial write'):
            self.emit()
        private=self.root/'attempt-identity-resolution'
        self.assertTrue(private.is_dir());self.assertEqual(list(private.iterdir()),[])
        self.assertEqual(sibling.read_bytes(),b'unchanged sibling')
    def test_exact_pretty_utf8_bound_and_near_boundary(self):
        base=self.emit('base',{'note':''});base_size=base.stat().st_size
        # Two-byte characters prove the cap is bytes, not Python character count.
        remaining=131072-base_size;note='é'*(remaining//2)+'x'*(remaining%2)
        boundary=self.emit('boundary',{'note':note});self.assertEqual(boundary.stat().st_size,131072)
        with self.assertRaisesRegex(ValueError,'exceeds private bound'):self.emit('too-large',{'note':note+'x'})
        self.assertFalse((self.root/'too-large-identity-resolution').exists())
        compact={'rows':[{'x':'y'} for _ in range(6000)]}
        self.assertLess(len(json.dumps(compact,separators=(',',':')).encode()),131072)
        with self.assertRaisesRegex(ValueError,'exceeds private bound'):self.emit('pretty-large',compact)
        self.assertFalse((self.root/'pretty-large-identity-resolution').exists())
    def test_existing_evidence_directory_and_symlink_are_never_replaced(self):
        existing=self.emit();before=existing.read_bytes()
        with self.assertRaises(FileExistsError):self.emit()
        self.assertEqual(existing.read_bytes(),before)
        link=self.root/'linked-identity-resolution';link.symlink_to(existing.parent,target_is_directory=True)
        with self.assertRaises(FileExistsError):self.emit('linked')
        self.assertEqual(existing.read_bytes(),before)
        original=late.os.link
        def occupied(source,target,**kwargs):
            Path(target).write_bytes(b'preexisting complete evidence')
            return original(source,target,**kwargs)
        with patch.object(late.os,'link',side_effect=occupied),self.assertRaises(FileExistsError):self.emit('raced')
        raced=self.root/'raced-identity-resolution'
        self.assertEqual((raced/'resolution.json').read_bytes(),b'preexisting complete evidence')
        self.assertEqual([x.name for x in raced.iterdir()],['resolution.json'])
    def test_mutable_parent_rejected_before_directory_swap_after_open_hook(self):
        import os
        self.root.chmod(0o777);opened=[];original=os.open
        attacker=self.root/'attacker';attacker.mkdir();(attacker/'resolution.json').write_bytes(b'substituted0644')
        def swap_after_open(path,*args,**kwargs):
            opened.append(str(path));fd=original(path,*args,**kwargs)
            private=self.root/'attempt-identity-resolution'
            if Path(path)==private:
                private.rename(self.root/'renamed-original');private.symlink_to(attacker,target_is_directory=True)
            return fd
        try:
            with patch.object(late.os,'open',side_effect=swap_after_open),self.assertRaisesRegex(ValueError,'current-owner0700'):
                self.emit()
            self.assertEqual(opened,[]);self.assertFalse((self.root/'attempt-identity-resolution').exists())
            self.assertEqual((attacker/'resolution.json').read_bytes(),b'substituted0644')
        finally:self.root.chmod(0o700)
    def test_mutable_ancestry_and_public_parent_are_not_implicitly_trusted(self):
        shared=self.root/'shared';shared.mkdir(mode=0o700);inside=shared/'owned';inside.mkdir(mode=0o700);shared.chmod(0o777)
        with self.assertRaisesRegex(ValueError,'mutable diagnostic ancestry'):
            late.persist_identity_resolution(inside/'attempt',self.request,'f'*64,[],[],{})
        self.assertEqual(list(inside.iterdir()),[]);shared.chmod(0o700)
        self.root.chmod(0o755)
        try:
            with self.assertRaisesRegex(ValueError,'current-owner0700'):self.emit()
        finally:self.root.chmod(0o700)
    def test_shared_completion_writer_rejects_changed_parent_permissions(self):
        path=self.emit();before=path.read_bytes();self.root.chmod(0o777)
        try:
            with self.assertRaisesRegex(ValueError,'current-owner0700'):
                late._publish_private_bytes(path.parent,'completion.json',b'{}\n')
            self.assertFalse((path.parent/'completion.json').exists());self.assertEqual(path.read_bytes(),before)
        finally:self.root.chmod(0o700)
    def test_complete_file_fsync_then_noclobber_link_and_directory_fsync(self):
        import os,stat
        events=[];original_link=os.link;original_sync=os.fsync
        def sync(fd):
            events.append('directory-sync' if stat.S_ISDIR(os.fstat(fd).st_mode) else 'file-sync')
            return original_sync(fd)
        def link(source,target,**kwargs):
            self.assertFalse(Path(target).exists())
            self.assertEqual(json.loads(Path(source).read_text())['R_invocations'],0)
            events.append('atomic-link');return original_link(source,target,**kwargs)
        with patch.object(late.os,'fsync',side_effect=sync),patch.object(late.os,'link',side_effect=link):path=self.emit()
        self.assertEqual(events,['file-sync','atomic-link','directory-sync','directory-sync'])
        self.assertEqual([x.name for x in path.parent.iterdir()],['resolution.json'])

class ModelCommandTests(unittest.TestCase):
    def test_exact_existing_normal_command_once_and_failed_attempt_not_retried(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);blog=root/'blog';blog.mkdir();ski=root/'ski';ski.mkdir()
            required=['pipelines/test_pipeline.py','pipelines/alpine_snapshot.py','pipelines/alpine_feature_state.py','pipelines/alpine_publication_candidate.py','pipelines/alpine_prediction_quality.py','pipelines/config/alpine-daily-inputs.json','content/post/alpine/drafts/race-picks-simulation.R','content/post/shared/sport_params.R','content/post/shared/alpine_feature_state.R','content/post/shared/logging-utils.R','static/python/excel_to_hugo_multiple_sheets.py']
            pins=[]
            for rel in required:
                f=blog/rel;f.parent.mkdir(parents=True,exist_ok=True);f.write_text('supplied model-command source boundary\n');pins.append(late.pin(f))
            subprocess.run(['git','init','-q',str(blog)],check=True);subprocess.run(['git','-C',str(blog),'add','.'],check=True)
            subprocess.run(['git','-C',str(blog),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','supplied command boundary'],check=True)
            (root/'acquisition').mkdir()
            for name in ['races.csv','men_chrono.csv','ladies_chrono.csv','startlist_races_ladies.csv']:(root/'acquisition'/name).write_text('supplied normal inputs\n')
            prep={'schema_version':late.SCHEMA,'mode':late.MODE,'feature_contract':copy.deepcopy(late.FEATURE_CONTRACT),'accepted_data_revision':'b'*40,'acquisition_files':{str(p.relative_to(root)):late.sha(p) for p in (root/'acquisition').iterdir()}}
            path=root/'PREPARED.json';path.write_text(json.dumps(prep));calls=[]
            def runner(command,**kwargs):
                calls.append(command);self.assertEqual(command[3],'alpine-current-smoke')
                self.assertIn('--n-simulations',command);self.assertEqual(command[command.index('--n-simulations')+1],'10000')
                self.assertNotIn('--random-seed',command);self.assertNotIn('--allow-network',command)
                Path(command[command.index('--report')+1]).write_text('{"status":"passed"}')
                self.assertEqual(kwargs['env']['NORDIC_ALPINE_FEATURE_MODE'],'legacy-classified')
                self.assertNotIn('NORDIC_ALPINE_BUNDLE',kwargs['env']);self.assertNotIn('NORDIC_ALPINE_BUNDLE_SHA256',kwargs['env'])
                model={'parameters':{}}
                feature_fixture(Path(command[command.index('--workspace-root')+1]),prep,model,pins)
                Path(command[command.index('--manifest')+1]).write_text(json.dumps(model))
                return subprocess.CompletedProcess(command,0)
            import os
            for ambient in [{'NORDIC_ALPINE_FEATURE_MODE':'state-v1'},{'NORDIC_ALPINE_BUNDLE':'/unadmitted'},{'NORDIC_ALPINE_BUNDLE_SHA256':'f'*64}]:
                with patch.dict(os.environ,ambient),self.assertRaisesRegex(ValueError,'ambient'):
                    late.execute_once(path,blog_root=blog,ski_root=ski,source_pins=pins,output=root/'forbidden',command_runner=runner)
                self.assertFalse((root/'forbidden').exists());self.assertEqual(calls,[])
            with patch.object(late.shutil,'which',return_value=None):
                receipt=late.execute_once(path,blog_root=blog,ski_root=ski,source_pins=pins,output=root/'model',command_runner=runner)
                self.assertEqual(receipt['normal_model_commands'],1)
                with self.assertRaisesRegex(ValueError,'already exists'):
                    late.execute_once(path,blog_root=blog,ski_root=ski,source_pins=pins,output=root/'model',command_runner=runner)
                self.assertEqual(len(calls),1)
                def fail(command,**kwargs):calls.append(command);return subprocess.CompletedProcess(command,1)
                with self.assertRaisesRegex(ValueError,'normal model failed'):
                    late.execute_once(path,blog_root=blog,ski_root=ski,source_pins=pins,output=root/'failed-model',command_runner=fail)
                self.assertTrue((root/'failed-model/MODEL-ATTEMPT.json').exists())
                with self.assertRaisesRegex(ValueError,'already exists'):
                    late.execute_once(path,blog_root=blog,ski_root=ski,source_pins=pins,output=root/'failed-model',command_runner=fail)
                self.assertEqual(len(calls),2)

class CombinedPostTests(unittest.TestCase):
    setUp = CandidateTests.setUp
    build = CandidateTests.build
    # Reuse the actual normal quality fixture, without repeating inherited tests.
    def test_actual_combined_keeps_existing_frontmatter_winners_and_sport_payloads(self):
        from datetime import datetime, timezone
        from pipelines.race_picks_aggregation import build_combined_post, _predicted_winners
        repo=self.root/'publication';repo.mkdir();fragments=repo/'race-picks/fragments/20261218';fragments.mkdir(parents=True)
        source_files=[]
        for sport,fragment,label in [('nordic-combined','nordic-combined','NC existing'),('skijump','ski-jumping','SJ existing')]:
            rel=f'{sport}/drafts/race-picks/20261218/existing'
            data=repo/('data/'+rel+'.json');data.parent.mkdir(parents=True);data.write_text(json.dumps({'headers':['Skier','Nation','Win'],'rows':[[label,'NOR',75]]}))
            f=fragments/(fragment+'.md');f.write_text(f'---\ntitle: "Existing"\n---\n\n## {sport}\n\n{{{{< {sport}/datatable "{rel}" >}}}}\n')
            source_files.extend([data,f])
        before={str(p.relative_to(repo)):p.read_bytes() for p in source_files}
        build_combined_post(repo,date.fromisoformat(late.DAY),publication_time=datetime(2026,12,18,5,tzinfo=timezone.utc),expected_sports=['nordic-combined','skijump','alpine'])
        post=repo/'content/post/race-picks/20261218.md';front=post.read_text().split('---',2)[1]
        subprocess.run(['git','init','-q',str(repo)],check=True);subprocess.run(['git','-C',str(repo),'add','.'],check=True)
        subprocess.run(['git','-C',str(repo),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','genuine existing siblings fixture'],check=True)
        head=subprocess.check_output(['git','-C',str(repo),'rev-parse','HEAD'],text=True).strip()
        self.build();late.stage(self.root/'candidate',repo,expected_head=head)
        result=build_combined_post(repo,date.fromisoformat(late.DAY),publication_time=datetime(2026,12,18,22,2,tzinfo=timezone.utc),expected_sports=['nordic-combined','skijump','alpine'])
        body=post.read_text();self.assertEqual(body.split('---',2)[1],front)
        self.assertEqual(len(result['references']),3);self.assertIn('not issued before the race',body)
        self.assertEqual(len(_predicted_winners(repo,body)),2)
        for rel,data in before.items():self.assertEqual((repo/rel).read_bytes(),data)
        # Even an unrecognized table inside the reserved retrospective namespace
        # cannot be promoted to the ordinary winner preview.
        unknown='alpine/drafts/race-picks-retrospective/unknown-date/unknown-table'
        self.assertEqual(_predicted_winners(repo,body+'\n{{< alpine/datatable "'+unknown+'" >}}'),_predicted_winners(repo,body))


class ActualHugoTests(unittest.TestCase):
    setUp = CandidateTests.setUp
    build = CandidateTests.build

    @unittest.skipUnless(shutil.which('hugo'), 'Hugo is required for actual shortcode rendering')
    def test_retrospective_namespace_renders_original_alpine_table(self):
        from bs4 import BeautifulSoup
        self.build()
        site=self.root/'hugo-site';site.mkdir()
        (site/'hugo.toml').write_text('baseURL="https://fixture.invalid/"\n')
        layout=site/'layouts/_default/single.html';layout.parent.mkdir(parents=True)
        layout.write_text('{{ .Content }}')
        target=site/'layouts/shortcodes/alpine/datatable.html';target.parent.mkdir(parents=True)
        source=Path(__file__).resolve().parents[1]/'layouts/shortcodes/alpine/datatable.html'
        shutil.copyfile(source,target)
        shutil.copytree(self.root/'candidate/data',site/'data')
        post=site/'content/late.md';post.parent.mkdir();post.write_text(
            '---\ntitle: "Actual late table fixture"\n---\n\n{{< alpine/datatable "'+late.NAMESPACE+'/ladies_position_probabilities" >}}')
        subprocess.run(['hugo','--source',str(site),'--quiet'],check=True,capture_output=True)
        body=BeautifulSoup((site/'public/late/index.html').read_text(),'html.parser')
        rows=body.select('table tbody tr');self.assertEqual(len(rows),62)
        original=json.loads(self.source.read_text());headers=original['headers']
        visible=[i for i,h in enumerate(headers) if h.lower() not in {'id','sex'}]
        for actual,expected in zip(rows,original['rows']):
            cells=actual.select('td');self.assertEqual(len(cells),len(visible))
            self.assertEqual(cells[0].get_text(strip=True),str(expected[visible[0]]))
            for cell,index in zip(cells[1:],visible[1:]):
                value=expected[index]
                if isinstance(value,(int,float)):self.assertAlmostEqual(float(cell.get_text(strip=True)),value,places=2)
                else:self.assertEqual(cell.get_text(strip=True),str(value))
