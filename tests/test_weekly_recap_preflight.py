"""Preflight uses the production checks, never model/publication side effects; services stubbed."""
import copy
import json
import os
from pathlib import Path
import subprocess
import sys
import unittest
from unittest.mock import patch
import yaml
from pipelines import weekly_recap_inputs as material
from pipelines.weekly_recap_publication import WeeklyRecapError, SUPPORTED_SPORTS
from tests import test_recap_migration_recovery as fixtures
from tests.test_weekly_recap_publication import _write_artifacts

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=yaml.safe_load((ROOT/'.github/workflows/weekly-recap.yml').read_text())
STEPS=WORKFLOW['jobs']['recap-and-publish']['steps']

class PreflightReceiptTests(unittest.TestCase):
 def setUp(self):
  self.f=fixtures.UnavailableAlpineRecoveryTests();self.f.setUp();self.addCleanup(self.f.doCleanups)
  self.c=self.f.case;self.producer=dict(self.c.producer,mode='preflight');self.args=self.f.args
  material.record_inputs(input_report=self.c.input,producer=self.producer,**self.args)
 def finish(self):return material.finish_preflight(input_report=self.c.input,data_root=self.c.root/'diagnostic',producer=self.producer,**self.args)
 def test_actual_compatibility_report_is_diagnostic_not_model_or_publication_seal(self):
  result=self.finish();self.assertEqual(result['status'],'prepared_inputs_compatible')
  self.assertEqual(result['scope']['intended_sports'],['alpine','biathlon']);self.assertEqual(result['scope']['model_sports'],['biathlon'])
  self.assertEqual(result['job_budget']['configured_job_timeout_minutes'],120)
  self.assertIsNone(result['job_budget']['configured_generation_step_timeout_minutes'])
  self.assertFalse(result['job_budget']['actual_runtime_or_CPU_utilization_measured'])
  self.assertTrue(result['diagnostic_only']);self.assertTrue(all(v is False for v in result['effects'].values()))
  sha=result.pop('diagnostic_sha256');self.assertEqual(material.hash_value(result),sha)
  report=json.loads(self.c.input.read_text());self.assertIsNone(report['model_inputs']['seal']);self.assertEqual(report['model_inputs']['producer']['mode'],'preflight')
  with self.assertRaisesRegex(WeeklyRecapError,'original generation'):
   material.seal_inputs(input_report=self.c.input,data_root=self.c.source,producer=self.producer,**self.args)
 def test_prepared_file_changes_after_recording_cannot_be_certified(self):
  for name in ('races.csv','men_chrono.csv','men_standings.csv'):
   p=self.c.prepared/'biathlon'/name;raw=p.read_bytes();p.write_bytes(raw+b'changed\n')
   with self.assertRaisesRegex(WeeklyRecapError,'changed during preflight'):self.finish()
   self.assertFalse((self.c.root/'diagnostic/preflight-report.json').exists());p.write_bytes(raw)
 def test_full_intended_histories_and_provenance_cannot_change_after_recording(self):
  original=self.c.input.read_bytes()
  mutations=(lambda r:r.update(histories=[]),
             lambda r:r['histories'][0].update(source_sha256='f'*64),
             lambda r:r['histories'][0].update(rows=999),
             lambda r:r['histories'][0].update(latest_result_date='2099-01-01'))
  for change in mutations:
   report=json.loads(original);change(report);self.c.input.write_text(json.dumps(report))
   with self.assertRaises(WeeklyRecapError):self.finish()
   self.assertFalse((self.c.root/'diagnostic/preflight-report.json').exists())
  self.c.input.write_bytes(original)
  for name in ('men_chrono.csv','ladies_chrono.csv','races.csv'):
   path=self.c.prepared/'alpine'/name;raw=path.read_bytes()
   for removed in (False,True):
    if removed:path.unlink()
    else:path.write_bytes(raw+b'MUTATED\n')
    with self.assertRaises(WeeklyRecapError):self.finish()
    self.assertFalse((self.c.root/'diagnostic/preflight-report.json').exists());path.write_bytes(raw)
  result=self.finish()
  files=result['preparation']['prepared_files']
  self.assertIn('alpine/men_chrono.csv',files);self.assertIn('alpine/ladies_chrono.csv',files)

 def test_changed_source_bytes_cannot_reuse_an_older_preflight_record(self):
  blog=self.c.root/'copied-blog'
  for name in (*material.MODEL_FILES,'.github/workflows/weekly-recap.yml'):
   target=blog/name;target.parent.mkdir(parents=True,exist_ok=True);target.write_bytes((ROOT/name).read_bytes())
  self.args=dict(self.args,blog_root=blog)
  material.record_inputs(input_report=self.c.input,producer=self.producer,**self.args)
  p=blog/material.MODEL_FILES[0];p.write_bytes(p.read_bytes()+b'\n# changed fixture source\n')
  with self.assertRaisesRegex(WeeklyRecapError,'changed during preflight'):self.finish()
 def test_wrong_scope_producer_and_mode_fail_without_diagnostic(self):
  original=json.loads(self.c.input.read_text())
  for change in (lambda r:r.update(model_sports=['alpine','biathlon']),lambda r:r['model_inputs']['producer'].update(run_attempt='2'),lambda r:r['weekly_coverage']['alpine'].update(accepted_rows=1)):
   value=copy.deepcopy(original);change(value);self.c.input.write_text(json.dumps(value))
   with self.assertRaises(WeeklyRecapError):self.finish()
  self.c.input.write_text(json.dumps(original));self.producer=dict(self.producer,mode='generation')
  with self.assertRaisesRegex(WeeklyRecapError,'diagnostic producer'):self.finish()
 def test_preflight_artifact_cannot_claim_original_generated_recovery(self):
  material.record_inputs(input_report=self.c.source/'input-report.json',producer=self.producer,**self.args)
  with self.assertRaisesRegex(WeeklyRecapError,'producer lineage'):
   self.f.recover()
  self.assertFalse((self.c.root/'output').exists())
 def test_no_work_is_explicit_and_does_not_inspect_histories_or_R(self):
  for sport in SUPPORTED_SPORTS.values():
   p=self.c.ski/sport/'polars/excel365/races.csv';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('Date,Sex\n01/01/2020,M\n')
  args=dict(self.args,sports=())
  with patch.object(material,'runtime_environment',side_effect=AssertionError('R metadata must not run for no-work')):
   result=material.no_work_preflight(input_report=self.c.input,data_root=self.c.root/'diagnostic',producer=self.producer,**args)
  self.assertEqual(result['status'],'no_supported_races');self.assertEqual(result['compatibility_checks'],'not_applicable_no_supported_races');self.assertEqual(result['scope']['intended_sports'],[])
  p=self.c.ski/'biathlon/polars/excel365/races.csv'
  # An actual prior-week row blocks a no-work diagnosis.
  from datetime import timedelta
  p.write_text('Date,Sex\n'+(self.c.day-timedelta(days=1)).strftime('%m/%d/%Y')+',M\n')
  with self.assertRaisesRegex(WeeklyRecapError,'no-work preflight scope'):material.no_work_preflight(input_report=self.c.input,data_root=self.c.root/'other',producer=self.producer,**args)

class WorkflowShellTests(unittest.TestCase):
 def setUp(self):
  import tempfile
  self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
  self.blog=self.root/'blog';self.blog.mkdir();self.publication=self.root/'publication';self.publication.mkdir();self.bin=self.root/'bin';self.bin.mkdir()
  self.trace=self.root/'trace.jsonl';self.output=self.root/'github-output';self.json=self.root/'json';self.prepared=self.root/'prepared';self.xlsx=self.root/'xlsx'
  _write_artifacts(self.json,'biathlon')
  self.write('python3', '''import json,os,sys
from pathlib import Path
with open(os.environ['TRACE'],'a') as f:f.write(json.dumps(['python3',*sys.argv[1:]])+'\\n')
args=sys.argv[1:]
if os.environ.get('FAIL_STAGE') and os.environ['FAIL_STAGE'] in args:sys.exit(23)
if args[0]=='-c':os.execv(sys.executable,[sys.executable]+args)
if args[:3]==['-m','pipelines.weekly_recap_publication','build']:
 p=Path(args[args.index('--output')+1]);p.parent.mkdir(parents=True,exist_ok=True);p.write_text('synthetic post')
''')
  self.write('Rscript', '''import json,os,sys
from pathlib import Path
with open(os.environ['TRACE'],'a') as f:f.write(json.dumps(['Rscript',*sys.argv[1:]])+'\\n')
print('stub model live output',flush=True)
if os.environ.get('MODEL_FAIL'):sys.exit(19)
p=Path(os.environ['NORDIC_RECAP_OUTPUT_ROOT'])/'20261207';p.mkdir(parents=True,exist_ok=True)
for g in ['men','ladies']:
 for a in ['elo_change','standings_predictions','magic_numbers']:(p/(g+'_'+a+'.xlsx')).write_bytes(b'synthetic workbook boundary')
''')
  self.write('hugo', '''import json,os,sys
from pathlib import Path
with open(os.environ['TRACE'],'a') as f:f.write(json.dumps(['hugo',*sys.argv[1:]])+'\\n')
p=Path(sys.argv[sys.argv.index('--destination')+1])/'post/weekly-recap/20261207/index.html';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('synthetic html')
''')
  self.write('git', '''import json,os,sys
with open(os.environ['TRACE'],'a') as f:f.write(json.dumps(['git',*sys.argv[1:]])+'\\n')
if sys.argv[1:]==['diff','--cached','--quiet']:sys.exit(1)
''')
 def write(self,name,body):
  p=self.bin/name;p.write_text('#!'+sys.executable+'\n'+body);p.chmod(0o755)
 def context(self,preflight,work=True):
  return {'github.token':'fixture-token','inputs.preflight_only':preflight,'inputs.reuse_run_id':'','steps.detect.outputs.should_run':'true' if work else 'false','steps.detect.outputs.sports':'alpine,biathlon' if work else '', 'steps.prepared.outputs.sports':'biathlon' if work else '', 'steps.parameters.outputs.logical_date':'2026-12-07','steps.parameters.outputs.date_key':'20261207','steps.source.outputs.blog_sha':'a'*40,'steps.source.outputs.ski_sha':'b'*40,'steps.coverage.outputs.sports':'biathlon','steps.resume.outputs.should_calculate':'false' if preflight else 'true','steps.resume.outputs.reuse_run_id':''}
 def expression(self,text,context):
  for key,value in sorted(context.items(),key=lambda x:-len(x[0])):text=text.replace(key,repr(value))
  return eval(text.replace('&&',' and ').replace('||',' or ').replace('true','True').replace('false','False'),{'__builtins__':{}},{'contains':lambda value,needle:needle in value,'always':lambda:True})
 def render(self,text,context):
  import re
  return re.sub(r'\$\{\{\s*(.*?)\s*\}\}',lambda m:str(self.expression(m.group(1),context)).lower() if isinstance(self.expression(m.group(1),context),bool) else str(self.expression(m.group(1),context)),text)
 def run_path(self,preflight,fail='',work=True,model_fail=False,tee_fail=False,allow_calculation=True):
  context=self.context(preflight,work);names=[];stdout='';success=True
  if not allow_calculation:context['steps.resume.outputs.should_calculate']='false'
  env=dict(os.environ,PATH=str(self.bin)+os.pathsep+os.environ['PATH'],PYTHONPATH=str(ROOT),GITHUB_STEP_SUMMARY=str(self.root/'summary.md'),TRACE=str(self.trace),FAIL_STAGE=fail,MODEL_FAIL='1' if model_fail else '',RUNNER_TEMP=str(self.root),GITHUB_SHA='a'*40,GITHUB_REPOSITORY='fixture/repo',GITHUB_RUN_ID='123',GITHUB_RUN_ATTEMPT='1',GITHUB_OUTPUT=str(self.output),NORDIC_SKI_ROOT=str(self.root/'ski'),NORDIC_RECAP_INPUT_ROOT=str(self.prepared),NORDIC_RECAP_JSON_ROOT=str(self.json),NORDIC_RECAP_XLSX_ROOT=str(self.xlsx))
  if tee_fail:self.write('tee', 'import sys\nsys.stdout.write(sys.stdin.read())\nsys.exit(7)\n')
  first=next(i for i,s in enumerate(STEPS) if s.get('name')=='Retain explicit no-work preflight diagnosis')
  for step in STEPS[first:]:
   name=step.get('name','action');cond=step.get('if','true')
   if 'always()' in cond:continue # artifact upload action is asserted separately, no service invocation.
   if not success or not self.expression(cond,context):continue
   names.append(name)
   if 'run' not in step:continue
   variables={k:self.render(str(v),context) for k,v in step.get('env',{}).items()}
   cwd=self.publication if step.get('working-directory')=='publication' else self.blog
   r=subprocess.run(['bash','-e','-o','pipefail','-c',self.render(step['run'],context)],cwd=cwd,env=dict(env,**variables),capture_output=True,text=True)
   stdout+=r.stdout+r.stderr
   if r.returncode:success=False
  trace=[json.loads(line) for line in self.trace.read_text().splitlines()] if self.trace.exists() else []
  return success,names,trace,stdout
 def test_preflight_actual_shell_calls_same_checks_and_skips_all_side_effects(self):
  success,names,trace,stdout=self.run_path(True)
  self.assertTrue(success,stdout)
  commands=[args[3] for args in trace if args[:3]==['python3','-m','pipelines.weekly_recap_publication']]
  self.assertEqual(commands,['verify-results','prepare-histories','prepare-elevation'])
  inputs=[args for args in trace if args[:3]==['python3','-m','pipelines.weekly_recap_inputs']]
  self.assertEqual([args[3] for args in inputs],['record','preflight'])
  for args in inputs:self.assertEqual(args[args.index('--mode')+1],'preflight');self.assertEqual(args[args.index('--ski-revision')+1],'b'*40)
  self.assertFalse(any(args[0] in {'Rscript','hugo','git'} for args in trace));self.assertNotIn('Publish validated weekly recap',names)
  self.assertFalse((self.blog/'content/post/weekly-recap/20261207.md').exists())
  self.assertIn('does not mean a recap was published',(self.root/'summary.md').read_text())
 def test_real_guard_failure_stops_preflight_before_recording_or_side_effects(self):
  success,names,trace,stdout=self.run_path(True,fail='prepare-histories')
  self.assertFalse(success);self.assertNotIn('Seal successful input preflight without models',names);self.assertFalse(any(a[0] in {'Rscript','hugo','git'} for a in trace))
 def test_default_false_full_path_still_generates_validates_renders_and_publishes(self):
  success,names,trace,stdout=self.run_path(False)
  self.assertTrue(success,stdout);self.assertIn('Publish validated weekly recap',names)
  self.assertNotIn('Seal successful input preflight without models',names)
  self.assertEqual(sum(a[0]=='Rscript' for a in trace),1);self.assertTrue(any(a[0]=='hugo' for a in trace));self.assertTrue(any(a[:2]==['git','push'] for a in trace))
  self.assertIn('Recap model START sport=biathlon',stdout);self.assertIn('stub model live output',stdout);self.assertIn('Recap model END sport=biathlon r_status=0 log_status=0',stdout)
  self.assertIn('stub model live output',(self.xlsx/'biathlon/model.log').read_text())
 def test_duplicate_readiness_stop_never_calls_model_render_or_publish(self):
  success,names,trace,stdout=self.run_path(False,allow_calculation=False)
  self.assertTrue(success,stdout)
  self.assertFalse(any(a[0] in {'Rscript','hugo','git'} for a in trace))
  self.assertNotIn('Generate and validate per-sport recap artifacts',names)
  self.assertNotIn('Publish validated weekly recap',names)
 def test_R_and_log_stream_failures_remain_blocking_without_publish(self):
  for model,tee in [(True,False),(False,True)]:
   if self.trace.exists():self.trace.unlink()
   success,names,trace,stdout=self.run_path(False,model_fail=model,tee_fail=tee)
   self.assertFalse(success);self.assertIn('Incomplete weekly recap',stdout);self.assertFalse(any(a[0]=='hugo' or a[:2]==['git','push'] for a in trace))
 def test_no_work_diagnostic_skips_compatibility_models_and_publication(self):
  success,names,trace,stdout=self.run_path(True,work=False);self.assertTrue(success,stdout)
  self.assertEqual(names,['Retain explicit no-work preflight diagnosis'])
  self.assertEqual(trace[0][3],'preflight-no-work')
 def test_boolean_default_failure_alert_policy_and_reuse_rejection(self):
  trigger=WORKFLOW.get('on',WORKFLOW.get(True));self.assertIs(trigger['workflow_dispatch']['inputs']['preflight_only']['default'],False)
  self.assertIn('INPUT PREFLIGHT ONLY',self.render(WORKFLOW['run-name'],self.context(True)))
  self.assertEqual(self.render(WORKFLOW['run-name'],self.context(False)),WORKFLOW['name'])
  notify=WORKFLOW['jobs']['notify-failure']
  self.assertEqual(set(notify['needs']),{'dependency-readiness','recap-and-publish'})
  for dependency,recap,expected in [('success','success',False),('failure','skipped',True),('success','failure',True),('success','skipped',False)]:
   self.assertEqual(self.expression(notify['if'],{'needs.dependency-readiness.result':dependency,'needs.recap-and-publish.result':recap}),expected)
  step=next(s for s in notify['steps'] if s.get('name')=='Email weekly recap failure');self.assertEqual(step['env']['RECAP_PREFLIGHT_ONLY'],'${{ inputs.preflight_only || false }}')
  retention=next(s for s in STEPS if s.get('name')=='Retain weekly recap evidence');self.assertIn('always()',retention['if']);self.assertIn('inputs.preflight_only == true',retention['if'])
  resolve=next(s for s in STEPS if s.get('name')=='Resolve logical date')
  r=subprocess.run(['bash','-e','-c',resolve['run']],env=dict(os.environ,PREFLIGHT_ONLY='true',REUSE_RUN_ID='123'),capture_output=True,text=True)
  self.assertNotEqual(r.returncode,0);self.assertIn('cannot recover model artifacts',r.stderr)
 def test_normal_generation_streams_R_output_before_process_exit(self):
  import select,time
  script=self.bin/'Rscript';body=script.read_text();body=body.replace("print('stub model live output',flush=True)","""print('stub model live output',flush=True)
import time
barrier=Path(os.environ['BARRIER'])
deadline=time.monotonic()+10
while not barrier.exists() and time.monotonic()<deadline:time.sleep(.01)
if not barrier.exists():sys.exit(31)""");script.write_text(body)
  barrier=self.root/'continue-model'
  step=next(s for s in STEPS if s.get('name')=='Generate and validate per-sport recap artifacts')
  env=dict(os.environ,PATH=str(self.bin)+os.pathsep+os.environ['PATH'],PYTHONPATH=str(ROOT),TRACE=str(self.trace),FAIL_STAGE='',MODEL_FAIL='',BARRIER=str(barrier),LOGICAL_DATE='2026-12-07',REQUESTED_SPORTS='biathlon',BLOG_SHA='a'*40,SKI_SHA='b'*40,GITHUB_SHA='a'*40,GITHUB_REPOSITORY='fixture/repo',GITHUB_RUN_ID='123',GITHUB_RUN_ATTEMPT='1',GITHUB_OUTPUT=str(self.output),NORDIC_SKI_ROOT=str(self.root/'ski'),NORDIC_RECAP_INPUT_ROOT=str(self.prepared),NORDIC_RECAP_JSON_ROOT=str(self.json),NORDIC_RECAP_XLSX_ROOT=str(self.xlsx))
  child=subprocess.Popen(['bash','-e','-o','pipefail','-c',self.render(step['run'],self.context(False))],cwd=self.blog,env=env,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,bufsize=1)
  observed='';deadline=time.monotonic()+5
  try:
   while 'stub model live output' not in observed and time.monotonic()<deadline:
    readable,_,_=select.select([child.stdout],[],[],max(0,deadline-time.monotonic()))
    if not readable:break
    line=child.stdout.readline()
    if not line:break
    observed+=line
   self.assertIn('stub model live output',observed)
   self.assertIsNone(child.poll(),'R stub must still be waiting when live output is observed')
  finally:
   barrier.write_text('continue')
   tail,_=child.communicate(timeout=10)
  self.assertEqual(child.returncode,0,observed+tail)
  self.assertIn('Recap model END sport=biathlon r_status=0 log_status=0',observed+tail)
