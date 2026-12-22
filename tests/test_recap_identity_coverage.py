"""Fictional actual-schema intake -> normal recap caller, no scientific runs."""
import base64
from copy import deepcopy
from datetime import date
import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import zipfile

from pipelines import recap_identity_coverage as c
from pipelines import weekly_recap_publication as pub
from pipelines import weekly_recap_readiness as ready

ROOT = Path(__file__).resolve().parents[1]
WEEK = date(2026,12,21)
def encoded(x): return (json.dumps(x,sort_keys=True)+'\n').encode()
def sha(x): return hashlib.sha256(x).hexdigest()

class RecapIdentityTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup)
        self.root=Path(self.tmp.name);self.repo=self.root/'ski';self.repo.mkdir()
    def git(self,*args):
        return subprocess.check_output(['git','-C',str(self.repo),*args],stderr=subprocess.DEVNULL,text=True).strip()
    def fixture(self,name='zero-rated-pending'):
        fixture=json.loads((ROOT/'tests/fixtures/recap_identity_intake'/f'{name}.json').read_bytes())
        self.report=fixture['source'];self.final=fixture['publication']
        self.final['source_report_sha256']=sha(encoded(self.report))
        for name,raw in fixture['products'].items():
            if name == 'inputs/queue.json': name='elo/python/ski/polars/identity_review_queue.json'
            elif name == 'inputs/raw.json': name='elo/python/skijump/polars/excel365/raw_result_contexts.json'
            elif name.startswith('accepted/'):
                name='elo/python/skijump/polars/relay/excel365/'+Path(name).name
            p=self.repo/name;p.parent.mkdir(parents=True,exist_ok=True);p.write_bytes(base64.b64decode(raw))
        self.ski=self.repo/'elo/python'
        for sport in ['skijump','alpine']:
            for sex in ['men','ladies']:
                if sport=='alpine':
                    p=self.ski/sport/'polars/excel365'/f'{sex}_chrono.csv'
                    p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,ID\n2026-12-17,8\n')
            p=self.ski/sport/'polars/excel365/races.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,City\n12/20/2026,Fixture\n')
        self.git('init','-q');self.git('config','user.name','Fictional');self.git('config','user.email','fiction@example.invalid')
        self.git('add','.');self.git('commit','-qm','Fictional products only');self.revision=self.git('rev-parse','HEAD')
        self.final['published_ski_commit']=self.final['observed_remote_commit']=self.revision
        self.final['accepted_intake_products']['queue']['path']='elo/python/ski/polars/identity_review_queue.json'
        self.final['accepted_intake_products']['raw_ledger']['path']='elo/python/skijump/polars/excel365/raw_result_contexts.json'
        for product in self.final['canonical_rating']['accepted_history_products']:
            product['path']='elo/python/skijump/polars/relay/excel365/'+Path(product['path']).name
        self.run=dict(id=13,html_url='https://github.com/syverjohansen/blog/actions/runs/13',repository={'full_name':'syverjohansen/blog','id':1},
            head_repository={'full_name':'syverjohansen/blog'},head_branch='main',head_sha='b'*40,
            path='.github/workflows/ski-jumping-results-update.yml',event='workflow_dispatch',status='completed',conclusion='success')
    def archive(self,mutate=None):
        final=deepcopy(self.final)
        if mutate:mutate(final)
        data=io.BytesIO()
        with zipfile.ZipFile(data,'w') as z:
            z.writestr('ski-jumping-results-update/intake/report.json',encoded(self.report))
            z.writestr('ski-jumping-results-update/report.json',encoded(final))
        raw=data.getvalue();artifact=dict(id=23,name='ski-jumping-results-2026-12-20-13',expired=False,
            size_in_bytes=len(raw),digest='sha256:'+sha(raw),workflow_run=dict(id=13,head_sha='b'*40,repository_id=1,head_repository_id=1))
        return raw,artifact
    def observe(self,mutate=None):
        raw,a=self.archive(mutate)
        return c.normal_sj_coverage(raw=raw,run=self.run,artifact=a,week=WEEK,ski_repository=self.repo,ski_revision=self.revision)
    def prepare(self,value,sports=('alpine','skijump')):
        receipts={s:{'status':'success','run_url':'https://github.com/syverjohansen/blog/actions/runs/13'} for s in sports}
        receipts['skijump']['identity_coverage']=value
        coverage=dict(schema_id='nordicnumbers.weekly-recap-results/v1',logical_date=str(WEEK),cutoff='2026-12-20',receipts=receipts)
        report=self.root/'results.json';report.write_bytes(encoded(coverage));self.inputs=self.root/'input.json';self.prepared=self.root/'prepared'
        pub.prepare_recap_histories(self.ski,WEEK,sports,self.inputs,self.prepared,report)
        return json.loads(self.inputs.read_bytes()),coverage
    def test_real_schema_zero_rated_preserves_raw_and_unaffected_sport(self):
        self.fixture();value=self.observe();self.assertEqual(value['reported_global_rated_rows'],0)
        self.assertEqual(sum(e['raw_count'] for e in value['events']),2)
        self.assertFalse(value['phase_context_certified'])
        doc,coverage=self.prepare(value)
        self.assertEqual(doc['model_sports'],['alpine']);self.assertEqual(doc['weekly_coverage']['skijump']['status'],'unavailable')
        self.assertEqual(pub.model_sports(doc,('alpine','skijump')),('alpine',))
        self.assertTrue(ready.receipt_states(('skijump',),coverage)['skijump']['receipt_ready'])
    def test_partial_component_does_not_claim_event_rating_completeness(self):
        self.fixture('independent-product-partial');value=self.observe()
        self.assertEqual(value['reported_global_rated_rows'],1)
        self.assertTrue(any(e['withheld_reason']=='coupled_rating_season_pending' for e in value['events']))
        doc,_=self.prepare(value);self.assertIn('skijump',doc['model_sports'])
    def test_all_pending_prepared_returns_unavailable_without_attempt_or_model(self):
        self.fixture();doc,coverage=self.prepare(self.observe(),('skijump',))
        self.assertEqual(pub.model_sports(doc,('skijump',),allow_empty=True),())
        with self.assertRaises(pub.WeeklyRecapError):pub.model_sports(doc,('skijump',))
        path=self.root/'readiness.json';path.write_bytes(encoded({'snapshot_key':'a'*64}))
        argv=['test','prepared','--logical-date',str(WEEK),'--ski-revision',self.revision,'--blog-revision','b'*40,
            '--run-id','30','--prepared-root',str(self.prepared),'--input-report',str(self.inputs),
            '--results-report',str(self.root/'results.json'),'--report',str(path)]
        with patch('sys.argv',argv),patch.object(ready,'authenticate_receipts',return_value={}),patch.object(ready,'attempts',side_effect=AssertionError('must not attempt model recovery')),patch.object(ready,'published',side_effect=AssertionError('no fabricated publication')),patch.dict(os.environ,{},clear=True),patch('sys.stdout',new=io.StringIO()):
            self.assertEqual(ready.main(),0)
        decision=json.loads(path.read_bytes());self.assertEqual(decision['status'],'declared_unavailable_identity_pending')
        self.assertEqual(decision['action'],'stop');self.assertEqual(decision['lifecycle'],'not_generated')
    def test_rehashed_publication_tampering_still_fails(self):
        self.fixture()
        mutations=[lambda x:x.update(cutoff='2026-12-19'),lambda x:x.update(source_report_sha256='0'*64),
            lambda x:x.update(publication_state='candidate_not_published'),lambda x:x['events'][0].update(raw_count=1),
            lambda x:x.update(complete_context=True),lambda x:x['accepted_intake_products']['queue'].update(sha256='0'*64)]
        for mutation in mutations:
            with self.subTest(mutation=mutation):
                with self.assertRaises(ValueError):self.observe(mutation)
    def test_changed_accepted_history_cannot_be_hidden_by_pending(self):
        self.fixture();value=self.observe()
        p=self.ski/'skijump/polars/relay/excel365/men_chrono.csv';p.write_bytes(p.read_bytes()+b'2026-12-20,99,forged\n')
        with self.assertRaises(pub.WeeklyRecapError):self.prepare(value)
    def test_semantic_key_ignores_receipt_reissue_but_changes_for_resolution(self):
        self.fixture();doc,coverage=self.prepare(self.observe());key=ready.prepared_key(self.prepared,doc)
        value=coverage['receipts']['skijump']['identity_coverage'];value['publication_sha256']='f'*64
        self.assertEqual(ready.prepared_key(self.prepared,dict(doc,results_coverage=coverage)),key)
        value['events'][0]['withheld_reason']='canonical_metadata_pending'
        self.assertNotEqual(ready.prepared_key(self.prepared,dict(doc,results_coverage=coverage)),key)
    def test_no_gap_has_no_invented_context(self):
        self.fixture();data=io.BytesIO()
        with zipfile.ZipFile(data,'w') as z:z.writestr('ski-jumping-results-update/gap-report.json','{}')
        raw=data.getvalue();_,artifact=self.archive();artifact.update(size_in_bytes=len(raw),digest='sha256:'+sha(raw))
        self.assertIsNone(c.normal_sj_coverage(raw=raw,run=self.run,artifact=artifact,week=WEEK,ski_repository=self.repo,ski_revision=self.revision))
    def test_actual_normal_collector_and_receipt_selector_keep_pending(self):
        self.fixture();raw,artifact=self.archive()
        real_run=subprocess.run;real_output=subprocess.check_output
        def run(command,*args,**kwargs):
            if command[:2]==['gh','api']:
                endpoint=command[-1]
                value={'workflow_runs':[self.run]} if '/workflows/' in endpoint else {'artifacts':[artifact]}
                return subprocess.CompletedProcess(command,0,json.dumps(value),'')
            return real_run(command,*args,**kwargs)
        def output(command,*args,**kwargs):
            if command[:2]==['gh','api']:
                self.assertIn('/actions/artifacts/23/zip',command[-1]);return raw
            return real_output(command,*args,**kwargs)
        target=self.root/'selected-results.json'
        with patch('subprocess.run',side_effect=run),patch('subprocess.check_output',side_effect=output):
            pub.verify_results_receipts('syverjohansen/blog',WEEK,('skijump',),target,
                event_projector=ready.normal_event_projector(None,self.revision,WEEK,self.ski))
        receipt=json.loads(target.read_bytes())['receipts']['skijump']
        self.assertEqual(receipt['status'],'success')
        self.assertEqual(c.pending(receipt)['events'][0]['raw_count'],2)
        self.assertNotIn('event_projection',receipt)
    def test_render_partial_does_not_hide_pending_sport_or_invent_tables(self):
        from test_weekly_recap_publication import _write_artifacts
        self.fixture();doc,_=self.prepare(self.observe())
        data=self.root/'data';_write_artifacts(data,'alpine')
        text=pub.render_post(WEEK,('alpine','skijump'),data,self.root/'results.json',self.inputs)
        self.assertIn('Partial rating coverage',text)
        self.assertIn('2 source appearances',text)
        self.assertIn('identity review: 1 event contexts',text)
        self.assertIn('## Ski Jumping',text)
        self.assertIn('No Elo changes, standings or projections were calculated for this section',text)
        self.assertEqual(text.count('{{< alpine/datatable'),6)
        self.assertNotIn('{{< skijump/datatable',text)
        self.assertNotIn('Yannick',text)
    def test_non_main_and_corrupt_zip_remain_fatal(self):
        self.fixture();raw,a=self.archive();self.run['head_branch']='untrusted'
        with self.assertRaises(ValueError):c.normal_sj_coverage(raw=raw,run=self.run,artifact=a,week=WEEK,ski_repository=self.repo,ski_revision=self.revision)
        self.run['head_branch']='main'
        with self.assertRaises(ValueError):c.normal_sj_coverage(raw=raw+b'change',run=self.run,artifact=a,week=WEEK,ski_repository=self.repo,ski_revision=self.revision)
    def test_workflow_shared_source_and_product_sparse_closure(self):
        import yaml
        source=(ROOT/'.github/workflows/weekly-recap.yml').read_text();doc=yaml.safe_load(source)
        steps=doc['jobs']['dependency-readiness']['steps']
        runtime=next(s for s in steps if s.get('name')=='Check out accepted readiness source')['with']['sparse-checkout']
        for path in ['recap_identity_coverage.py','result_intake_observation.py','result_intake_transport.py']:
            self.assertIn('/pipelines/'+path,runtime)
        for job,stepname in [('dependency-readiness','Check out only required recap calendars'),('recap-and-publish','Check out bounded recap inputs')]:
            sparse=next(s for s in doc['jobs'][job]['steps'] if s.get('name')==stepname)['with']['sparse-checkout']
            self.assertIn('/elo/python/ski/polars/identity_review_queue.json',sparse)
            self.assertIn('/elo/python/skijump/polars/excel365/raw_result_contexts.json',sparse)
        verify=next(s for s in doc['jobs']['recap-and-publish']['steps'] if s.get('name')=='Verify completed results before recap calculation')['run']
        self.assertIn('--ski-root "$NORDIC_SKI_ROOT"',verify);self.assertIn('--ski-revision',verify)
    def test_actual_early_noncone_sparse_layout_consumes_only_named_products(self):
        import yaml
        self.fixture();raw,artifact=self.archive()
        document=yaml.safe_load((ROOT/'.github/workflows/weekly-recap.yml').read_text())
        checkout=next(s for s in document['jobs']['dependency-readiness']['steps'] if s.get('name')=='Check out only required recap calendars')
        target=self.root/'readiness-ski'
        subprocess.run(['git','clone','-q','--no-checkout',str(self.repo),str(target)],check=True,capture_output=True)
        subprocess.run(['git','-C',str(target),'sparse-checkout','init','--no-cone'],check=True,capture_output=True)
        subprocess.run(['git','-C',str(target),'sparse-checkout','set','--no-cone','--stdin'],input=checkout['with']['sparse-checkout'].encode(),check=True,capture_output=True)
        subprocess.run(['git','-C',str(target),'checkout','-q',self.revision],check=True,capture_output=True)
        self.assertFalse((target/'elo/python/skijump/polars/relay/excel365/men_chrono.csv').exists())
        result=c.normal_sj_coverage(raw=raw,run=self.run,artifact=artifact,week=WEEK,ski_repository=target,ski_revision=self.revision)
        self.assertEqual(result['reported_global_rated_rows'],0)
        self.assertEqual(result['events'][0]['raw_count'],2)
    def test_all_executed_new_helpers_are_source_sealed(self):
        from pipelines.weekly_recap_inputs import MODEL_FILES
        for name in ('recap_identity_coverage.py','result_intake_observation.py','result_intake_transport.py'):
            self.assertIn('pipelines/'+name,MODEL_FILES)

    def test_rating_product_path_and_git_blob_cannot_float(self):
        self.fixture();value=self.observe()
        for field,replacement in [('path','wrong/men_chrono.csv'),('git_blob','0'*40)]:
            with self.subTest(field=field):
                mutated=deepcopy(value)
                product=next(v for v in mutated['accepted_history_products'] if v['path'].endswith('/men_chrono.csv'))
                product[field]=replacement
                with self.assertRaises(pub.WeeklyRecapError):self.prepare(mutated)

    def test_one_empty_gender_never_models_the_pending_sport(self):
        self.fixture('independent-product-partial')
        path=self.ski/'skijump/polars/relay/excel365/men_chrono.csv'
        header=path.read_bytes().splitlines(keepends=True)[0]
        path.write_bytes(header)
        # Fictional accepted product only, no rating calculation or row synthesis.
        self.git('add','.');self.git('commit','-qm','Fictional header-only required history')
        self.revision=self.git('rev-parse','HEAD')
        self.final['published_ski_commit']=self.final['observed_remote_commit']=self.revision
        product=next(v for v in self.final['canonical_rating']['accepted_history_products'] if v['path'].endswith('/men_chrono.csv'))
        product.update(bytes=len(header),sha256=sha(header),git_blob=self.git('hash-object',str(path)),total_rows=0)
        doc,coverage=self.prepare(self.observe())
        week=doc['weekly_coverage']['skijump']
        self.assertEqual(week['accepted_rows'],1)  # Keep the usable ladies row.
        self.assertEqual(week['missing_required_gender_histories'],['men'])
        self.assertEqual(week['reason'],'identity_pending_required_gender_history_unavailable')
        self.assertEqual(doc['model_sports'],['alpine'])
        self.assertEqual(pub.model_sports(doc,('alpine','skijump')),('alpine',))
        forged=deepcopy(doc);forged['weekly_coverage']['skijump']['status']='available'
        forged['model_sports']=['alpine','skijump']
        with self.assertRaises(pub.WeeklyRecapError):pub.model_sports(forged,('alpine','skijump'))
        from test_weekly_recap_publication import _write_artifacts
        data=self.root/'partial-data';_write_artifacts(data,'alpine')
        text=pub.render_post(WEEK,('alpine','skijump'),data,self.root/'results.json',self.inputs)
        self.assertEqual(text.count('{{< alpine/datatable'),6)
        self.assertNotIn('{{< skijump/datatable',text)
        self.assertIn('1 accepted rated week rows remain retained',text)
        self.assertIn('required accepted history (men)',text)
