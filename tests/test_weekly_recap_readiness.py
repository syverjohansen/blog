import base64
from copy import deepcopy
from contextlib import redirect_stdout
import io
from datetime import datetime, timezone, timedelta
import hashlib
import json
from pathlib import Path
import sys
import tempfile
import zipfile
import unittest
from unittest.mock import patch, Mock

from pipelines import weekly_recap_readiness as r

ROOT=Path(__file__).resolve().parents[1]

class FakeAPI:
    def __init__(self):self.post=None;self.outputs={};self.calls=[];self.blob='a'*40
    def get(self,endpoint):
        identity=int(endpoint.rsplit('/',1)[1]);sport={0:'alpine',1:'biathlon',2:'cross-country',3:'skijump'}[identity%10]
        return {'id':identity,'name':next(name for name,path in r.UPSTREAM.items() if path==r.RESULTS_RECEIPTS[sport][0]),'run_attempt':1,'head_sha':'b'*40,'repository':{'full_name':r.REPO},'head_repository':{'full_name':r.REPO},'head_branch':'main','path':'.github/workflows/'+r.RESULTS_RECEIPTS[sport][0],'status':'completed','conclusion':'failure' if sport=='alpine' else 'success'}
    def content(self,repo,path,revision,metadata=False,optional=False):
        self.calls.append((repo,path,revision))
        if metadata:return {'blob':self.blob,'bytes':12}
        if path.endswith('.md'):return self.post
        return self.outputs[path]

class ReadinessTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
        self.api=FakeAPI();self.week=r.logical_week(datetime.now(timezone.utc));self.day=self.week.isoformat();self.coverage={'logical_date':self.day,'receipts':{s:{'status':'success','run_url':f'https://github.com/{r.REPO}/actions/runs/{10+n}'} for n,s in enumerate(sorted(r.SUPPORTED_SPORTS))}}
        self.coverage['receipts']['alpine']={'status':'partial','partial_reason':'migration_deferred','run_url':f'https://github.com/{r.REPO}/actions/runs/10','accepted_histories':{'men':{'sha256':'a'*64},'ladies':{'sha256':'b'*64}}}
        self.prepared=self.root/'prepared';self.report=self.root/'readiness.json';self.input=self.root/'input-report.json';self.results=self.root/'results.json'
        self.intended=sorted(r.SUPPORTED_SPORTS);self.modeled=['biathlon','cross-country','skijump'];self.ledger=[];self.calculations=0
        self.event=self.root/'event.json';self.event.write_text('{}')
        for s in self.intended:
            for name in ('races.csv','men_chrono.csv','ladies_chrono.csv'):
                p=self.prepared/s/name;p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,ID\n'+(self.week-timedelta(days=1)).isoformat()+',1\n')
        self.env={'GITHUB_EVENT_NAME':'schedule','GITHUB_EVENT_PATH':str(self.event)}
    def make_input(self):
        weekly={s:{'status':'available','accepted_rows':1,'accepted_through':{'men':self.day,'ladies':self.day}} for s in self.modeled}
        weekly['alpine']={'status':'unavailable','accepted_rows':0,'reason':'migration_deferred_no_usable_week_results','accepted_through':{'men':'2026-11-29','ladies':'2026-11-29'}}
        doc={'logical_date':self.day,'intended_sports':self.intended,'model_sports':self.modeled,'weekly_coverage':weekly,'results_coverage':self.coverage};r.write(self.input,doc);r.write(self.results,self.coverage);return doc
    def invoke(self,phase,**extra):
        args=['test',phase,'--logical-date',self.day,'--ski-revision','a'*40,'--blog-revision','b'*40,'--run-id','123','--report',str(self.report),'--results-report',str(self.results),'--input-report',str(self.input),'--prepared-root',str(self.prepared),'--ski-root',str(self.root)]
        for k,v in extra.items():args+=['--'+k.replace('_','-'),str(v)]
        def receipts(*args,**kwargs):r.write(self.results,self.coverage)
        detected=[type('Sport',(),{'content_name':s}) for s in self.intended]
        with patch.object(sys,'argv',args),patch.dict(r.os.environ,self.env,clear=True),patch.object(r,'GitHub',return_value=self.api),patch.object(r,'verify_results_receipts',side_effect=receipts),patch.object(r,'detect_recap_sports',return_value=detected),patch.object(r,'attempts',return_value=self.ledger):
            with redirect_stdout(io.StringIO()):code=r.main()
        return code,json.loads(self.report.read_text())
    def publish_fixture(self,plan):
        self.calculations+=1
        hashes={}
        for s in self.modeled:
            for g in ('men','ladies'):
                for k in ('elo_change','standings_predictions','magic_numbers'):
                    path=f'data/{s}/drafts/weekly-recap/{self.week:%Y%m%d}/{g}_{k}.json';raw=b'{"headers":["Synthetic"],"rows":[[1]]}\n';self.api.outputs[path]=raw;hashes[f'{s}/{g}_{k}.json']=r.digest(raw)
        payload=base64.b64encode(json.dumps(hashes,sort_keys=True,separators=(',',':')).encode()).decode()
        refs='\n'.join('{{< '+sport+'/datatable "'+sport+'/drafts/weekly-recap/'+self.week.strftime('%Y%m%d')+'/'+g+'_'+k+'" >}}' for sport in self.modeled for g in ('men','ladies') for k in ('elo_change','standings_predictions','magic_numbers'))
        self.api.post=(f'---\ndate: {self.day}T02:00:00+00:00\ndraft: false\nrecap_input_key: {plan["input_key"]}\nrecap_snapshot_key: {plan["snapshot_key"]}\nrecap_output_seal: {payload}\n---\nSynthetic accepted post\n'+refs).encode()
    def test_missing_startlist_never_becomes_missing_results_or_refreshes_recap(self):
        self.invoke('early');doc=self.make_input();before=r.prepared_key(self.prepared,doc)
        for state in ('present','partial','missing','late'):
            doc['results_coverage']['receipts']['cross-country']['startlist_state']=state
            self.assertEqual(before,r.prepared_key(self.prepared,doc))
        _,plan=self.invoke('prepared')
        self.assertEqual(plan['action'],'generate')
        self.assertEqual(plan['product_coverage']['startlist_requirement'],'not_required')
        self.assertEqual(plan['product_coverage']['forecast_requirement'],'not_required')
        self.assertIn('not proof of every event',plan['product_coverage']['sport_receipt_scope'])
        self.assertIn('nordic-combined',plan['product_coverage']['unimplemented_sports'])

    def test_verified_no_calendar_event_is_not_missing_results(self):
        self.intended=[]
        _,plan=self.invoke('early')
        self.assertEqual(plan['status'],'no_work_verified_calendars')
        self.assertEqual(plan['lifecycle'],'no_event')
        self.assertEqual(plan['action'],'stop')
        self.assertIn('never missing results',plan['product_coverage']['no_event_authority'])
        self.assertEqual(self.calculations,0)

    def test_normal_report_does_not_call_ready_inputs_generated_or_published_live(self):
        _,early=self.invoke('early');self.assertEqual(early['lifecycle'],'not_generated')
        self.make_input();_,plan=self.invoke('prepared');self.assertEqual(plan['lifecycle'],'not_generated')
        self.publish_fixture(plan)
        _,done=self.invoke('early');self.assertEqual(done['lifecycle'],'published');self.assertFalse(done['live_verified'])

    def test_pending_later_ready_and_duplicate_completion_has_one_calculation(self):
        self.coverage['receipts'].pop('cross-country');code,plan=self.invoke('early');self.assertEqual(plan['status'],'blocked_results');self.assertEqual(self.calculations,0)
        self.coverage['receipts']['cross-country']={'status':'success','run_url':f'https://github.com/{r.REPO}/actions/runs/12'}
        code,plan=self.invoke('early');self.assertEqual(plan['action'],'prepare');self.assertFalse(plan['sports']['cross-country']['usable_history_checked'])
        self.make_input();code,plan=self.invoke('prepared');self.assertEqual(plan['action'],'generate');self.assertEqual(plan['sports']['alpine']['status'],'declared_unavailable')
        self.publish_fixture(plan)
        self.coverage['receipts']['cross-country']['run_url']=f'https://github.com/{r.REPO}/actions/runs/112';code,plan=self.invoke('early');self.assertEqual(plan['status'],'already_published_verified');self.assertEqual(self.calculations,1)
    def test_later_source_rows_do_not_recalculate_unchanged_cutoff_inputs(self):
        self.coverage['receipts']['biathlon']['accepted_histories']={'men':{'sha256':'1'*64},'ladies':{'sha256':'2'*64}}
        self.invoke('early');self.make_input();_,first=self.invoke('prepared');self.publish_fixture(first)
        self.api.blob='c'*40
        self.coverage['receipts']['biathlon']['accepted_histories']['men']['sha256']='3'*64
        _,early=self.invoke('early');self.assertEqual(early['action'],'prepare')
        self.make_input();_,later=self.invoke('prepared')
        self.assertEqual(later['input_key'],first['input_key'])
        self.assertEqual(later['action'],'stop');self.assertEqual(self.calculations,1)

    def test_failed_publish_resumes_same_sealed_calculation(self):
        self.invoke('early');self.make_input();_,first=self.invoke('prepared');self.calculations+=1
        self.ledger=[{'input_key':first['input_key'],'run_id':100,'generation_started':True,'sealed':True,'coverage':deepcopy(self.coverage)}]
        self.invoke('early');self.make_input();_,second=self.invoke('prepared');self.assertEqual(second['action'],'recover');self.assertEqual(second['reuse_run_id'],'100');self.assertEqual(self.calculations,1)
    def test_existing_original_sealed_post_skips_without_recalculation(self):
        self.invoke('early');self.make_input();_,first=self.invoke('prepared');self.publish_fixture(first)
        payload=r.marker(self.api.post)['recap_output_seal'];hashes=json.loads(base64.b64decode(payload))
        self.api.post=b'\n'.join(line for line in self.api.post.split(b'\n') if not line.startswith(b'recap_'))
        before=self.api.post;self.ledger=[{'input_key':first['input_key'],'run_id':100,'generation_started':True,'sealed':True,'coverage':self.coverage,'hashes':hashes}]
        self.invoke('early');self.make_input();_,again=self.invoke('prepared');self.assertEqual(again['status'],'already_published_original_seal_verified');self.assertEqual(before,self.api.post);self.assertEqual(self.calculations,1)

    def test_failed_or_unsealed_calculation_never_retries(self):
        k='a'*64;row={'input_key':k,'generation_started':True,'run_id':100,'sealed':False,'coverage':self.coverage}
        self.assertEqual(r.attempt_plan([row],k,self.coverage)['action'],'blocked')
        row['sealed']=True;self.assertEqual(r.attempt_plan([row],k,{'receipts':{}})['action'],'blocked')
    def test_late_alpine_available_gives_one_refresh(self):
        self.invoke('early');self.make_input();_,first=self.invoke('prepared');self.publish_fixture(first)
        self.coverage['receipts']['alpine']={'status':'success','run_url':f'https://github.com/{r.REPO}/actions/runs/110'};self.api.blob='c'*40
        previous_get=self.api.get
        self.api.get=lambda endpoint: dict(previous_get(endpoint),conclusion='success') if endpoint.endswith('/110') else previous_get(endpoint)
        self.modeled=self.intended[:];code,early=self.invoke('early');self.assertEqual(early['action'],'prepare')
        doc=self.make_input();doc['weekly_coverage']['alpine']={'status':'available','accepted_rows':2,'accepted_through':{'men':self.day,'ladies':self.day}};r.write(self.input,doc)
        _,new=self.invoke('prepared');self.assertNotEqual(first['input_key'],new['input_key']);self.assertEqual(new['action'],'generate');self.publish_fixture(new)
        _,duplicate=self.invoke('early');self.assertEqual(duplicate['action'],'stop');self.assertEqual(self.calculations,2)
    def test_unrelated_main_sha_and_equivalent_receipts_do_not_change_key(self):
        r.write(self.report,{'snapshot_key':'a'*64});doc=self.make_input();a=r.prepared_key(self.prepared,doc)
        doc['results_coverage']['receipts']['biathlon'].update(run_id='999',proof_sha256='9'*64,run_url='different')
        self.assertEqual(a,r.prepared_key(self.prepared,doc))
    def test_changed_accepted_inputs_create_new_key(self):
        doc=self.make_input();a=r.prepared_key(self.prepared,doc);(self.prepared/'biathlon/men_chrono.csv').write_text('Date,ID\n'+self.day+',2\n');self.assertNotEqual(a,r.prepared_key(self.prepared,doc))
    def test_success_receipt_with_no_usable_week_is_not_ready(self):
        self.invoke('early');doc=self.make_input();doc['weekly_coverage']['cross-country']['accepted_rows']=0;r.write(self.input,doc)
        code,out=self.invoke('prepared');self.assertEqual(code,1);self.assertEqual(out['action'],'stop')
    def test_missing_alpine_is_blocked_not_unavailable(self):
        self.coverage['receipts'].pop('alpine');_,out=self.invoke('early');self.assertEqual(out['status'],'blocked_results');self.assertEqual(out['sports']['alpine']['status'],'blocked')
    def test_untrusted_workflow_branch_or_name_is_ignored(self):
        good={'head_repository':{'full_name':r.REPO},'head_branch':'main','name':next(iter(r.UPSTREAM)),'status':'completed','conclusion':'success','path':'.github/workflows/alpine-site-data-update.yml'}
        self.assertTrue(r.trusted_event({'workflow_run':good},'workflow_run'))
        for field,value in [('head_branch','feature'),('name','Unknown'),('conclusion','failure'),('head_repository',{'full_name':'fork/repo'}),('path','wrong.yml')]:
            bad=deepcopy(good);bad[field]=value;self.assertFalse(r.trusted_event({'workflow_run':bad},'workflow_run'))
        self.assertFalse(r.trusted_event({},'push'))
    def test_actual_workflow_event_reauthenticates_and_ignores_feature_branch(self):
        self.env['GITHUB_EVENT_NAME']='workflow_run';event=self.api.get('fixture/11');event.pop('path')
        self.event.write_text(json.dumps({'workflow_run':event}));_,out=self.invoke('early');self.assertEqual(out['action'],'prepare')
        event['head_branch']='feature';self.event.write_text(json.dumps({'workflow_run':event}));_,out=self.invoke('early');self.assertEqual(out['status'],'ignored_untrusted_event')
    def test_prior_untrusted_branch_or_event_cannot_block_or_authorize(self):
        run={'id':1,'repository':{'full_name':r.REPO},'head_repository':{'full_name':r.REPO},'head_branch':'feature','path':'.github/workflows/weekly-recap.yml','event':'workflow_dispatch'}
        for field,value in [('head_branch','feature'),('event','push'),('head_repository',{'full_name':'fork/repo'})]:
            row=dict(run,head_branch='main');row[field]=value;api=Mock();api.pages.return_value=[row]
            self.assertEqual(r.attempts(api,self.week,'123'),[]);api.artifact.assert_not_called();self.assertEqual(api.pages.call_count,1)

    def test_utc_and_manual_historical_week(self):
        clock=datetime(2026,12,14,0,5,tzinfo=timezone.utc);self.assertEqual(str(r.logical_week(clock)),'2026-12-14');self.assertEqual(str(r.logical_week(clock,'2026-12-07')),'2026-12-07')
        for value in ('2026-12-15','2026-12-21'):
            with self.assertRaises(ValueError):r.logical_week(clock,value)
    def test_missing_or_changed_publication_seal_fails_closed(self):
        self.api.post=b'---\ndraft: false\n---\nLegacy post'
        self.assertFalse(r.published(self.api,'b'*40,self.week,snapshot_key='a'*64))
        self.invoke('early');self.make_input();code,out=self.invoke('prepared');self.assertEqual(code,1);self.assertEqual(out['action'],'stop')
        self.api.post=None;self.invoke('early');self.make_input();_,plan=self.invoke('prepared');self.publish_fixture(plan)
        self.api.outputs[next(iter(self.api.outputs))]=b'changed'
        code,out=self.invoke('early');self.assertEqual(code,1);self.assertEqual(out['action'],'stop')
    def test_api_pagination_is_complete_or_closed(self):
        api=r.GitHub();pages=[{'total_count':101,'items':[{'id':i} for i in range(100)]},{'total_count':101,'items':[{'id':100}]}]
        with patch.object(api,'get',side_effect=pages):self.assertEqual(len(api.pages('fixture','items')),101)
        for second in ({'total_count':102,'items':[{'id':100}]},{'total_count':101,'items':[]}):
            with patch.object(api,'get',side_effect=[pages[0],second]),self.assertRaises(ValueError):api.pages('fixture','items')
    def test_original_pre_controller_seal_derives_identical_cutoff_key(self):
        doc=self.make_input();data={}
        for sport in self.modeled:
            for name in ('races.csv','elevation.csv','fis_identity_aliases.csv','men_chrono.csv','ladies_chrono.csv'):
                path=self.prepared/sport/name;data[sport+'/'+name]={'sha256':r.digest(path.read_bytes()) if path.is_file() else None}
        doc['model_inputs']={'bindings':{'data':data}}
        self.assertEqual(r.original_input_key(doc),r.prepared_key(self.prepared,doc))

    def test_unrelated_commit_does_not_recalculate_published_inputs(self):
        self.invoke('early');self.make_input();_,plan=self.invoke('prepared');self.publish_fixture(plan)
        _,out=self.invoke('early',ski_revision='c'*40,blog_revision='d'*40)
        self.assertEqual(out['status'],'already_published_verified');self.assertEqual(self.calculations,1)
        self.assertEqual(out['accepted_ski_revision'],'c'*40)
    def test_empty_calendars_are_no_work_but_missing_or_corrupt_is_not(self):
        source=self.root/'calendar-source'
        for ski in r.SUPPORTED_SPORTS.values():
            p=source/ski/'polars/excel365/races.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date\n2000-01-01\n')
        self.assertEqual(r.detect_recap_sports(source,self.week),())
        missing=source/'ski/polars/excel365/races.csv';missing.unlink()
        with self.assertRaises(r.WeeklyRecapError):r.detect_recap_sports(source,self.week)
        missing.write_text('Date\nnot-a-date\n')
        with self.assertRaises(r.WeeklyRecapError):r.detect_recap_sports(source,self.week)
    def test_stamp_rehashes_normal_outputs_and_preserves_prefix(self):
        self.invoke('early');doc=self.make_input();_,plan=self.invoke('prepared');self.publish_fixture(plan)
        hashes=json.loads(base64.b64decode(r.marker(self.api.post)['recap_output_seal']))
        doc=json.loads(self.input.read_text());doc['model_inputs']={'producer':{'mode':'generation'},'seal':{'status':'generated_validated','artifact_sha256':hashes}};r.write(self.input,doc)
        for path,raw in self.api.outputs.items():
            parts=path.split('/');target=self.input.parent/parts[1]/parts[-1];target.parent.mkdir(parents=True,exist_ok=True);target.write_bytes(raw)
        post=self.root/'post.md';original=f'---\ndate: {self.day}\ndraft: false\n---\nSynthetic content';post.write_text(original)
        code,out=self.invoke('stamp',post=post);self.assertEqual(code,0);self.assertTrue(post.read_text().endswith(original[4:]));self.assertEqual(out['action'],'publish');self.assertEqual(out['lifecycle'],'generated');self.assertFalse(out['live_verified'])
        post.write_text(original);(self.input.parent/'biathlon/men_elo_change.json').write_text('{"headers":["Synthetic"],"rows":[[2]]}')
        code,out=self.invoke('stamp',post=post);self.assertEqual(code,1);self.assertEqual(post.read_text(),original)
    def test_actual_archive_authority_and_rehashed_tamper_negatives(self):
        self.make_input();doc=json.loads(self.input.read_text());run={'id':100,'run_attempt':1,'head_sha':'b'*40}
        payloads={f'weekly-recap-json/{sport}/{g}_{k}.json':b'{"headers":["Synthetic"],"rows":[[1]]}' for sport in self.modeled for g in ('men','ladies') for k in ('elo_change','standings_predictions','magic_numbers')}
        doc['model_inputs']={'schema':'nordicnumbers.weekly-recap-inputs/v2','bindings':{},'bindings_sha256':r.key({}),'producer':{'repo':r.REPO,'run_id':'100','run_attempt':'1','blog_revision':'b'*40,'mode':'generation','ski_repo':'syverjohansen/ski','ski_revision':'a'*40},'seal':{'status':'generated_validated','artifact_sha256':{k.removeprefix('weekly-recap-json/'):r.digest(v) for k,v in payloads.items()}}}
        def transport(d,values,meta_change=None):
            b=io.BytesIO()
            with zipfile.ZipFile(b,'w') as z:
                z.writestr('weekly-recap-json/input-report.json',json.dumps(d))
                for k,v in values.items():z.writestr(k,v)
            raw=b.getvalue();meta={'id':5,'name':f'weekly-recap-{self.week:%Y%m%d}-100','expired':False,'workflow_run':{'id':100,'head_sha':'b'*40},'size_in_bytes':len(raw),'digest':'sha256:'+r.digest(raw)}
            if meta_change:meta_change(meta)
            api=r.GitHub()
            with patch.object(api,'pages',return_value=[meta]),patch.object(r.subprocess,'check_output',return_value=raw):return api.artifact(run,self.week)
        self.assertEqual(transport(doc,payloads)['model_inputs']['producer']['run_id'],'100')
        for mutate in (lambda a:a.update(expired=True),lambda a:a['workflow_run'].update(head_sha='c'*40),lambda a:a.update(digest='sha256:'+'0'*64)):
            with self.subTest(metadata=True),self.assertRaises(ValueError):transport(doc,payloads,mutate)
        bad=deepcopy(doc);bad['model_inputs']['producer']['run_id']='999'
        with self.assertRaises(ValueError):transport(bad,payloads)
        bad=deepcopy(doc);bad['model_inputs']['seal']['artifact_sha256'].pop(next(iter(bad['model_inputs']['seal']['artifact_sha256'])))
        with self.assertRaises(ValueError):transport(bad,payloads)
        changed=dict(payloads);changed[next(iter(changed))]=b'{"headers":["Synthetic"],"rows":[[9]]}'
        with self.assertRaises(ValueError):transport(doc,changed)

    def test_workflow_wires_readiness_before_calculation_and_keeps_publisher(self):
        text=(ROOT/'.github/workflows/weekly-recap.yml').read_text()
        self.assertIn('workflow_run:',text);self.assertIn('cron: "15 */4 * * *"',text)
        self.assertIn('needs: dependency-readiness',text);self.assertIn('steps.resume.outputs.should_calculate',text)
        self.assertIn('needs: [dependency-readiness, recap-and-publish]',text)
        self.assertIn("needs.dependency-readiness.result == 'failure' || needs.recap-and-publish.result == 'failure'",text)
        self.assertLess(text.index('name: Decide generation'),text.index('name: Install R recap dependencies'))
        self.assertIn('pipelines.weekly_recap_readiness stamp',text);self.assertIn('working-directory: publication',text)
        self.assertIn('nordic-numbers-weekly-recap',text);self.assertIn('nordic-combined',str(r.report_base(self.week)))
        self.assertNotIn('gh workflow run',text)

if __name__=='__main__':unittest.main()
