"""Recap path with actual proof authentication and stubbed model outputs; no services/models."""
import base64
import copy
import hashlib
import io
import json
from pathlib import Path
from datetime import date
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import zipfile
from pipelines import weekly_recap_publication as recap
from pipelines import results_identity_continuation as identity
from tests.test_weekly_recap_publication import _write_artifacts

DAY=date(2026,12,7)
REPO='fixture/repo'
ROOT=Path(__file__).resolve().parents[1]
def digest(b):return hashlib.sha256(b).hexdigest()
def packed(v):
 b=json.dumps(v).encode();return {'sha256':digest(b),'base64':base64.b64encode(b).decode()}

class RecapQuarantineTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  self.ski=self.root/'ski';self.flat=self.ski/'alpine/polars/excel365';self.flat.mkdir(parents=True)
  self.coverage=self.root/'artifacts/results-receipts.json';self.inputs=self.root/'artifacts/input-report.json';self.prepared=self.root/'prepared'
  self.flat.joinpath('races.csv').write_text('Date,Sex\n12/04/2026,M\n12/06/2026,M\n')
  for gender in ('men','ladies'):self.flat.joinpath(gender+'_chrono.csv').write_text('Date,Event,ID\n2026-11-26,World Cup,1\n2026-12-04,World Cup,1\n')
  self.build_proof()
 def build_proof(self):
  histories={g:{'sha256':digest((self.flat/(g+'_chrono.csv')).read_bytes()),'rows':2,'latest_date':'2026-12-04'} for g in ('men','ladies')}
  self.saved={'schema_id':'nordicnumbers.accepted-forecast-fallback/v1','status':'validated_pretarget','sport':'alpine','logical_date':'2026-12-06','as_of':'2026-12-06','ski_commit':'b'*40,'origin_run_id':'777','origin_attempt':'1','histories':histories,'today_event_count':1,'schedule_sha256':digest((self.flat/'races.csv').read_bytes())}
  snap=packed(self.saved)
  decision={'schema_id':'nordicnumbers.identity-quarantine-continuation/v1','eligible':True,'reason':'identity_quarantined_use_pinned_accepted_history','sport':'alpine','logical_date':'2026-12-06','ski_ref':'b'*40,'histories':histories,'accepted_snapshot_sha256':snap['sha256'],'identity_report_sha256':'d'*64,'unresolved_count':1}
  self.proof={'schema_id':'nordicnumbers.retained-identity-quarantine/v1','sport':'alpine','origin':{**identity._controller_hashes('alpine','update'),'repository':REPO,'run_id':'777','attempt':'1','controller_sha':'c'*40},'snapshot':snap,'decision':packed(decision)}
  self.refresh_zip()
 def refresh_zip(self):
  stream=io.BytesIO()
  with zipfile.ZipFile(stream,'w') as z:z.writestr('continuation-proof.json',json.dumps(self.proof))
  self.zip=stream.getvalue()
 def run_value(self):
  return {'id':777,'run_attempt':1,'workflow_id':22,'path':'.github/workflows/alpine-site-data-update.yml','head_sha':'c'*40,'repository':{'full_name':REPO},'head_repository':{'full_name':REPO},'event':'workflow_dispatch','status':'completed','conclusion':'failure','html_url':'https://github.com/fixture/repo/actions/runs/777'}
 def response(self,path):
  if path.startswith('actions/workflows/') and '/runs?' in path:return {'workflow_runs':[self.run_value()]}
  if path.startswith('actions/workflows/'):return {'id':22,'path':'.github/workflows/alpine-site-data-update.yml'}
  if '/artifacts?' in path:return {'total_count':2,'artifacts':[{'name':'alpine-daily-pipeline-2026-12-06-777'}, {'id':9,'name':'identity-quarantine-777-1','expired':False,'size_in_bytes':len(self.zip),'digest':'sha256:'+digest(self.zip),'workflow_run':{'id':777,'head_sha':'c'*40}}]}
  if path.startswith('actions/runs/777/attempts/1'):return self.run_value()
  if path.startswith('contents/'):
   p=path[len('contents/'):].split('?')[0];return {'encoding':'base64','content':base64.b64encode((ROOT/p).read_bytes()).decode()}
  raise AssertionError(path)
 def invoke(self):
  def run(cmd,**kw):return subprocess.CompletedProcess(cmd,0,json.dumps(self.response(cmd[2].split(REPO+'/',1)[1])), '')
  def output(cmd,**kw):
   p=cmd[2].split(REPO+'/',1)[1]
   return self.zip if p.endswith('/zip') else json.dumps(self.response(p)).encode()
  with patch.object(subprocess,'run',side_effect=run),patch.object(subprocess,'check_output',side_effect=output):
   recap.verify_results_receipts(REPO,DAY,('alpine',),self.coverage)
 def prepare(self):recap.prepare_recap_histories(self.ski,DAY,('alpine',),self.inputs,self.prepared,self.coverage)
 def test_authenticated_receipt_to_history_to_stub_generation_to_partial_publication(self):
  before={p:p.read_bytes() for p in self.flat.glob('*.csv')};self.invoke();self.prepare()
  _write_artifacts(self.root/'artifacts','alpine') # deterministic generation stub only
  text=recap.render_post(DAY,('alpine',),self.root/'artifacts',self.coverage,self.inputs)
  self.assertIn('Partial recap — accepted results only',text);self.assertIn('2026-11-30–2026-12-06',text)
  self.assertIn('men: 2026-12-04; ladies: 2026-12-04',text);self.assertIn('not counted as zero',text)
  self.assertNotIn("The biggest men's",text);self.assertEqual(before,{p:p.read_bytes() for p in before})
  for p in self.prepared.glob('alpine/*_chrono.csv'):
   self.assertNotIn('2026-12-06',p.read_text());self.assertNotIn('999',p.read_text())
  v=json.loads(self.inputs.read_text());self.assertEqual(2,v['weekly_coverage']['alpine']['accepted_rows'])
 def test_scrape_missing_or_corrupt_proof_block(self):
  for mode in ('missing','corrupt','nonidentity'):
   with self.subTest(mode=mode):
    self.build_proof()
    if mode=='missing':
     with patch.object(identity,'_artifact_json',side_effect=ValueError('missing proof')):
      with self.assertRaises(recap.WeeklyRecapError):self.invoke()
    else:
     if mode=='corrupt':self.proof['snapshot']['sha256']='0'*64
     else:
      v=json.loads(base64.b64decode(self.proof['decision']['base64']));v['eligible']=False;self.proof['decision']=packed(v)
     self.refresh_zip()
     with self.assertRaises(recap.WeeklyRecapError):self.invoke()
 def test_wrong_week_and_sport_reject(self):
  for mode in ('week','sport'):
   self.build_proof()
   if mode=='week':v=copy.deepcopy(self.saved);v['as_of']='2026-11-29';self.proof['snapshot']=packed(v)
   else:self.proof['sport']='nordic-combined'
   self.refresh_zip()
   with self.assertRaises(recap.WeeklyRecapError):self.invoke()
 def test_source_prefix_schedule_or_history_changed_after_proof_reject(self):
  for name in ('races.csv','men_chrono.csv'):
   self.build_proof();self.invoke();p=self.flat/name;before=p.read_bytes();p.write_bytes(before+b'\n')
   with self.assertRaisesRegex(recap.WeeklyRecapError,'differs from consumed source'):self.prepare()
   p.write_bytes(before)
 def test_empty_week_cannot_be_published_as_partial(self):
  for g in ('men','ladies'):self.flat.joinpath(g+'_chrono.csv').write_text('Date,Event,ID\n2026-11-26,World Cup,1\n')
  self.build_proof();self.invoke()
  with self.assertRaisesRegex(recap.WeeklyRecapError,'no usable accepted'):self.prepare()
 def test_corrupt_or_empty_generation_and_coverage_mutation_still_block(self):
  self.invoke();self.prepare();_write_artifacts(self.root/'artifacts','alpine',empty='ladies_magic_numbers')
  with self.assertRaisesRegex(recap.WeeklyRecapError,'has no rows'):recap.render_post(DAY,('alpine',),self.root/'artifacts',self.coverage,self.inputs)
  _write_artifacts(self.root/'artifacts','alpine');v=json.loads(self.coverage.read_text());v['receipts']['alpine']['status']='success';self.coverage.write_text(json.dumps(v))
  with self.assertRaisesRegex(recap.WeeklyRecapError,'does not match consumed'):recap.render_post(DAY,('alpine',),self.root/'artifacts',self.coverage,self.inputs)
 def test_changed_coverage_receipt_rejects_recovered_outputs(self):
  from tests.test_weekly_recap_recovery import RecoveryTests
  case=RecoveryTests();case.setUp();self.addCleanup(case.doCleanups)
  (case.prepared/'results-receipts.json').write_text('{"coverage":"changed"}')
  case.assert_rejected('material inputs changed')
 def test_corrupt_accepted_date_is_not_hidden_by_cutoff_filter(self):
  (self.flat/'men_chrono.csv').write_text('Date,Event,ID\n2026-12-04corrupt,World Cup,1\n')
  self.build_proof();self.invoke()
  with self.assertRaisesRegex(recap.WeeklyRecapError,'invalid accepted history date'):self.prepare()

if __name__=='__main__':unittest.main()
