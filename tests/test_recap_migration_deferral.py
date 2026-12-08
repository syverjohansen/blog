"""Synthetic retained artifacts through real verification/preparation/rendering; no R/services."""
import base64, copy, io, json, subprocess, unittest, zipfile
from unittest.mock import patch
from pipelines import recap_migration_deferral as migration
from pipelines import weekly_recap_publication as recap
from tests import test_weekly_recap_quarantine as fixtures
from tests.test_weekly_recap_publication import _write_artifacts

def desc(raw, **extra):return dict(bytes=len(raw),sha256=fixtures.digest(raw),**extra)

class MigrationTests(unittest.TestCase):
 def setUp(self):
  self.case=fixtures.RecapQuarantineTests();self.case.setUp();self.addCleanup(self.case.doCleanups)
  self.module=b'# synthetic reviewed source\n';self.modules={name:fixtures.digest(self.module) for name in json.loads((fixtures.ROOT/'pipelines/resources/recap-migration-source.json').read_text())['modules']}
  policy=self.case.root/'policy.json';policy.write_text(json.dumps({'modules':self.modules}))
  self.addCleanup(patch.stopall);patch.object(migration,'POLICY',policy).start()
  self.event=dict(date='2026-12-06',sex='M',season=2027,race=4,city='Fixture',country='Fixture',distance='Slalom',results_url='https://fixture.invalid/1')
  self.raw=b'<html>synthetic source</html>'
  self.report=dict(schema_version='nordicnumbers.alpine-results-backfill/v1',as_of='2026-12-06',identity_status='unmapped',rating_publication_ready=False,requires_rating_performance_view_migration=True,acquired_race_count=1,acquired_result_rows=1,
    races=[dict(date='2026-12-06',sex='M',season=2027,race=4,source_url=self.event['results_url'],source_sha256=fixtures.digest(self.raw),source_file='sources/1.html',output_file='races/1.csv',result_rows=1)],
    two_run_observation_views=[dict(event=self.event,file='views/1.json',status_counts={'FINISHED':1,'DNF2':1},classified_performance_rows=1,participation_rows=2,elo_eligible_rows=2)])
  self.receipt=dict(schema_version=migration.SCHEMA,status='migration_deferred',reason_code='two_run_rating_performance_view_migration_required',as_of='2026-12-06',source=dict(repository='syverjohansen/ski',revision='b'*40,modules=self.modules),execution=dict(repository=fixtures.REPO,workflow_ref=fixtures.REPO+'/.github/workflows/alpine-site-data-update.yml@refs/heads/main',workflow_sha='c'*40,run_id='777',run_attempt='1'),effects=copy.deepcopy(migration.EFFECTS),recap_scope='accepted_results_only_not_complete_week')
  self.committed_schedule=(self.case.flat/'races.csv').read_bytes()
  self.refresh_inputs();self.refresh_report()
 def refresh_inputs(self):
  self.receipt['accepted_inputs']={g+'_chrono':desc((self.case.flat/(g+'_chrono.csv')).read_bytes()) for g in ('men','ladies')}
  self.receipt['committed_baseline']={'source_repository':'syverjohansen/ski','source_revision':self.receipt['source']['revision'],'schedule':migration.schedule_descriptor(self.committed_schedule)}
  self.receipt['inputs']={'schedule':desc((self.case.flat/'races.csv').read_bytes()),'aliases':desc(b'alias')}
 def refresh_report(self):
  raw=json.dumps(self.report).encode()
  self.receipt['acquisition']=dict(report=desc(raw,file='acquisition/report.json',content_base64=base64.b64encode(raw).decode()),members=[desc(b'results',file='acquisition/results.csv'),desc(self.raw,file='acquisition/sources/1.html'),desc(b'row',file='acquisition/races/1.csv'),desc(b'view',file='acquisition/views/1.json')],deferred_events=[copy.deepcopy(self.event)])
 def run_value(self):return dict(self.case.run_value(),head_branch='main')
 def invoke(self):
  stream=io.BytesIO()
  with zipfile.ZipFile(stream,'w') as z:z.writestr('migration-deferral.json',json.dumps(self.receipt))
  archive=stream.getvalue()
  def response(endpoint):
   if endpoint.startswith('contents/'):
    p=endpoint[len('contents/'):].split('?')[0];return dict(encoding='base64',content=base64.b64encode((fixtures.ROOT/p).read_bytes()).decode())
   if '/artifacts?' in endpoint:return dict(total_count=2,artifacts=[dict(name='alpine-daily-pipeline-2026-12-06-777'),dict(id=19,name='migration-deferral-777-1',expired=False,size_in_bytes=len(archive),digest='sha256:'+fixtures.digest(archive),workflow_run=dict(id=777,head_sha='c'*40))])
   if endpoint.startswith('actions/runs/777/attempts/1'):return self.run_value()
   if endpoint.startswith('actions/workflows/') and '/runs?' in endpoint:return dict(workflow_runs=[self.run_value()])
   return self.case.response(endpoint)
  def output(cmd,**kw):
   if cmd[2].endswith('/zip'):return archive
   if '/contents/'+migration.SCHEDULE_PATH+'?' in cmd[2]:return json.dumps(dict(encoding='base64',content=base64.b64encode(self.committed_schedule).decode(),sha=migration.schedule_descriptor(self.committed_schedule)['git_blob_sha1'])).encode()
   if cmd[2].startswith('repos/syverjohansen/ski/contents/'):return json.dumps(dict(encoding='base64',content=base64.b64encode(self.module).decode())).encode()
   return json.dumps(response(cmd[2].split(fixtures.REPO+'/',1)[1])).encode()
  def run(cmd,**kw):return subprocess.CompletedProcess(cmd,0,output(cmd).decode(),'')
  with patch.object(subprocess,'run',side_effect=run),patch.object(subprocess,'check_output',side_effect=output):
   recap.verify_results_receipts(fixtures.REPO,fixtures.DAY,('alpine',),self.case.coverage)
 def prepare(self,sports=('alpine',)):
  recap.prepare_recap_histories(self.case.ski,fixtures.DAY,sports,self.case.inputs,self.case.prepared,self.case.coverage)
 def test_full_authentication_to_partial_with_stubbed_model_outputs(self):
  self.invoke();self.prepare();_write_artifacts(self.case.root/'artifacts','alpine')
  text=recap.render_post(fixtures.DAY,('alpine',),self.case.root/'artifacts',self.case.coverage,self.case.inputs)
  self.assertIn('Partial recap',text);self.assertIn('Latest standings and projections may be incomplete',text)
  self.assertEqual(json.loads(self.case.inputs.read_text())['model_sports'],['alpine'])
 def test_no_current_week_alpine_unavailable_usable_biathlon_only(self):
  target=self.case.ski/'biathlon/polars/excel365';target.mkdir(parents=True)
  for name in ('races.csv','men_chrono.csv','ladies_chrono.csv'):(target/name).write_bytes((self.case.flat/name).read_bytes())
  for g in ('men','ladies'):self.case.write_history(g,('2026-11-29',))
  self.refresh_inputs();self.invoke();coverage=json.loads(self.case.coverage.read_text());coverage['receipts']['biathlon']={'status':'success','run_url':'https://fixture.invalid/888'};self.case.coverage.write_text(json.dumps(coverage))
  self.prepare(('alpine','biathlon'));_write_artifacts(self.case.root/'artifacts','biathlon')
  text=recap.render_post(fixtures.DAY,('alpine','biathlon'),self.case.root/'artifacts',self.case.coverage,self.case.inputs)
  self.assertIn('Unavailable for 2026-11-30–2026-12-06',text);self.assertIn('No Alpine Elo changes, standings or projections were calculated',text)
  self.assertNotIn('alpine/datatable',text);self.assertIn('biathlon/datatable',text)
  report=json.loads(self.case.inputs.read_text());self.assertEqual(report['intended_sports'],['alpine','biathlon']);self.assertEqual(report['model_sports'],['biathlon']);self.assertEqual(report['weekly_coverage']['alpine']['accepted_through']['men'],'2026-11-29')
  report['weekly_coverage']['alpine']['accepted_rows']=1;self.case.inputs.write_text(json.dumps(report))
  with self.assertRaises(recap.WeeklyRecapError):recap.render_post(fixtures.DAY,('alpine','biathlon'),self.case.root/'artifacts',self.case.coverage,self.case.inputs)
 def test_all_empty_holds(self):
  for g in ('men','ladies'):self.case.write_history(g,('2026-11-29',))
  self.refresh_inputs();self.invoke()
  with self.assertRaisesRegex(recap.WeeklyRecapError,'no usable'):self.prepare()
 def test_independent_evidence_mutations_reject(self):
  mutations=[lambda r:r.update(as_of='2026-11-29'),lambda r:r['effects'].update(promotion_performed=True),lambda r:r['execution'].update(run_attempt='2'),lambda r:r['execution'].update(workflow_sha='d'*40),lambda r:r['source']['modules'].update(untrusted='0'*64),lambda r:r['acquisition']['report'].update(sha256='0'*64),lambda r:r['acquisition']['members'][1].update(sha256='0'*64),lambda r:r['acquisition'].update(deferred_events=[]),lambda r:r.update(reason_code='arbitrary_failure'),lambda r:r['effects'].update(rating_generation_performed=0)]
  original=copy.deepcopy(self.receipt)
  for mutate in mutations:
   self.receipt=copy.deepcopy(original);mutate(self.receipt)
   with self.assertRaises(recap.WeeklyRecapError):self.invoke()
 def test_rehashed_invalid_semantics_reject(self):
  original=copy.deepcopy(self.report)
  for mutate in [lambda r:r.update(acquired_race_count=2),lambda r:r.update(rating_publication_ready=True),lambda r:r['two_run_observation_views'][0].update(elo_eligible_rows=1),lambda r:r['races'][0].update(source_url='https://wrong.invalid'),lambda r:r['two_run_observation_views'][0].update(classified_performance_rows=0),lambda r:r['two_run_observation_views'][0]['status_counts'].update(DNS1=1)]:
   self.report=copy.deepcopy(original);mutate(self.report);self.refresh_report()
   with self.assertRaises(recap.WeeklyRecapError):self.invoke()
 def test_consumed_bytes_and_bad_generation_still_hold(self):
  self.invoke()
  for name in ('races.csv','men_chrono.csv'):
   p=self.case.flat/name;raw=p.read_bytes();p.write_bytes(raw+b'\n')
   with self.assertRaisesRegex(recap.WeeklyRecapError,'differs from consumed'):self.prepare()
   p.write_bytes(raw)
  self.prepare();_write_artifacts(self.case.root/'artifacts','alpine',empty='ladies_magic_numbers')
  with self.assertRaises(recap.WeeklyRecapError):recap.render_post(fixtures.DAY,('alpine',),self.case.root/'artifacts',self.case.coverage,self.case.inputs)
 def test_actual_workflow_scope_and_failure_email_preserved(self):
  import yaml
  w=yaml.safe_load((fixtures.ROOT/'.github/workflows/weekly-recap.yml').read_text());steps={s.get('name'):s for s in w['jobs']['recap-and-publish']['steps']}
  self.assertEqual(steps['Prepare accepted histories through recap cutoff']['id'],'prepared')
  for name in ('Refresh standings for input compatibility','Generate and validate per-sport recap artifacts','Record complete model input compatibility','Verify complete recap coverage'):
   self.assertEqual(steps[name]['env']['REQUESTED_SPORTS'],'${{ steps.prepared.outputs.sports }}')
  self.assertIn('--sports "${{ steps.detect.outputs.sports }}"',steps['Build combined recap post']['run']);self.assertIn('notify-failure',w['jobs'])
 def runtime_fixture(self):
  from pathlib import Path
  root=self.case.root/'runtime-ski';flat=root/'elo/python/alpine/polars/excel365';flat.mkdir(parents=True,exist_ok=True)
  for name in ('men_chrono.csv','ladies_chrono.csv','races.csv'):(flat/name).write_bytes((self.case.flat/name).read_bytes())
  for name in self.modules:(flat.parent/name).write_bytes(self.module)
  receipt=self.case.root/'migration-deferral.json';receipt.write_text(json.dumps(self.receipt))
  (receipt.parent/'report.json').write_text(json.dumps(dict(status='blocked_two_run_view_migration',migration_deferral=desc(receipt.read_bytes(),file='migration-deferral.json'))))
  env={v:self.receipt['execution'][k] for k,v in [('repository','GITHUB_REPOSITORY'),('workflow_ref','GITHUB_WORKFLOW_REF'),('workflow_sha','GITHUB_SHA'),('run_id','GITHUB_RUN_ID'),('run_attempt','GITHUB_RUN_ATTEMPT')]}
  self.runtime_baseline=self.case.root/'committed-baseline.json';self.runtime_baseline.write_text(json.dumps(self.receipt['committed_baseline']))
  return root,receipt,env
 def test_caller_seals_actual_runtime_bytes_and_rejects_stale_or_corrupt_update(self):
  from datetime import date
  root,receipt,env=self.runtime_fixture();out=self.case.root/'sealed/migration-deferral.json'
  with patch.dict('os.environ',env),patch.object(subprocess,'check_output',return_value='b'*40+'\n'),patch.object(migration,'committed_baseline',return_value=(self.receipt['committed_baseline'],self.committed_schedule)):
   migration.seal_runtime(receipt,root,date(2026,12,6),out,self.runtime_baseline)
   self.assertEqual(out.read_bytes(),receipt.read_bytes());out.unlink()
   update=receipt.parent/'report.json';raw=update.read_bytes()
   for change in [dict(status='failed'),dict(deferral_evidence_error='failed'),dict(migration_deferral={'sha256':'0'*64})]:
    data=json.loads(raw);data.update(change);update.write_text(json.dumps(data))
    with self.assertRaisesRegex(ValueError,'report/receipt'):migration.seal_runtime(receipt,root,date(2026,12,6),out,self.runtime_baseline)
   update.write_bytes(raw)
   for name in ('alpine_results_update.py','excel365/men_chrono.csv','excel365/races.csv'):
    p=root/'elo/python/alpine/polars'/name;raw=p.read_bytes();p.write_bytes(raw+b'\n')
    with self.assertRaises(ValueError):migration.seal_runtime(receipt,root,date(2026,12,6),out,self.runtime_baseline)
    p.write_bytes(raw)
 def test_unreviewed_remote_producer_bytes_reject(self):
  self.module=b'# changed remote bytes'
  with self.assertRaises(recap.WeeklyRecapError):self.invoke()
 def test_actual_generation_shell_runs_only_prepared_scope_and_holds_real_model_failure(self):
  import os,sys,yaml
  target=self.case.ski/'biathlon/polars/excel365';target.mkdir(parents=True)
  for name in ('races.csv','men_chrono.csv','ladies_chrono.csv'):(target/name).write_bytes((self.case.flat/name).read_bytes())
  for g in ('men','ladies'):self.case.write_history(g,('2026-11-29',))
  self.refresh_inputs();self.invoke();coverage=json.loads(self.case.coverage.read_text());coverage['receipts']['biathlon']={'status':'success'};self.case.coverage.write_text(json.dumps(coverage));self.prepare(('alpine','biathlon'))
  scope=json.loads(self.case.inputs.read_text())['model_sports'];self.assertEqual(scope,['biathlon'])
  artifacts=self.case.root/'artifacts';_write_artifacts(artifacts,'biathlon')
  bin=self.case.root/'bin';bin.mkdir();log=self.case.root/'model-invocations.txt'
  python=bin/'python3';python.write_text('#!'+sys.executable+'\nimport os,sys\nif sys.argv[1:3]==["-m","pipelines.weekly_recap_inputs"] or sys.argv[1].endswith("excel_to_hugo_multiple_sheets.py"):sys.exit(0)\nos.execv(sys.executable,[sys.executable]+sys.argv[1:])\n');python.chmod(0o755)
  r=bin/'Rscript';r.write_text('#!'+sys.executable+'\nimport os,sys\nfrom pathlib import Path\nwith open(os.environ["STUB_LOG"],"a") as f:f.write(Path(os.environ["NORDIC_RECAP_DATA_ROOT"]).name+"\\n")\nif os.environ.get("STUB_MODEL_FAIL"):sys.exit(1)\np=Path(os.environ["NORDIC_RECAP_OUTPUT_ROOT"])/"20261207";p.mkdir(parents=True,exist_ok=True)\nfor g in ["men","ladies"]:\n for a in ["elo_change","standings_predictions","magic_numbers"]:(p/(g+"_"+a+".xlsx")).write_bytes(b"synthetic converter input")\n');r.chmod(0o755)
  w=yaml.safe_load((fixtures.ROOT/'.github/workflows/weekly-recap.yml').read_text());step=next(s for s in w['jobs']['recap-and-publish']['steps'] if s.get('name')=='Generate and validate per-sport recap artifacts')
  script=step['run'].replace('${{ steps.parameters.outputs.date_key }}','20261207')
  env=dict(os.environ,PATH=str(bin)+os.pathsep+os.environ['PATH'],REQUESTED_SPORTS=','.join(scope),LOGICAL_DATE='2026-12-07',BLOG_SHA='c'*40,SKI_SHA='b'*40,NORDIC_RECAP_INPUT_ROOT=str(self.case.prepared),NORDIC_RECAP_XLSX_ROOT=str(self.case.root/'xlsx'),NORDIC_RECAP_JSON_ROOT=str(artifacts),GITHUB_REPOSITORY=fixtures.REPO,GITHUB_RUN_ID='999',GITHUB_RUN_ATTEMPT='1',GITHUB_OUTPUT=str(self.case.root/'github-output'),STUB_LOG=str(log))
  actual=subprocess.run(['bash','-e','-c',script],cwd=fixtures.ROOT,env=env,capture_output=True,text=True)
  self.assertEqual(actual.returncode,0,actual.stdout+actual.stderr);self.assertEqual(log.read_text(),'biathlon\n')
  failed=subprocess.run(['bash','-e','-c',script],cwd=fixtures.ROOT,env=dict(env,STUB_MODEL_FAIL='1'),capture_output=True,text=True)
  self.assertNotEqual(failed.returncode,0);self.assertIn('Incomplete weekly recap',failed.stderr);self.assertNotIn('alpine',log.read_text())
