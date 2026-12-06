"""Recap path with actual proof authentication and stubbed model outputs; no services/models."""
import base64
import copy
import csv
import re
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
  for gender in ('men','ladies'):self.write_history(gender)
  self.build_proof()
 def write_history(self,gender,dates=('2026-11-26','2026-12-04')):
  fields=['Date','Event','ID','Place','result_status','Season','Race','Skier','Nation','City','Country','Distance','Sex',*recap.ALPINE_RATINGS]
  with (self.flat/(gender+'_chrono.csv')).open('w',newline='') as handle:
   writer=csv.DictWriter(handle,fields);writer.writeheader()
   for i,day in enumerate(dates):
    row=dict(Date=day,Event='World Cup',ID='1',Place='1',result_status='FINISHED',Season='2027',Race=str(i+1),Skier='Fixture Athlete',Nation='Norway',City='Levi',Country='Finland',Distance='Slalom',Sex='M' if gender=='men' else 'L')
    row.update({key:'1400' for key in recap.ALPINE_RATINGS});row['Elo']=str(1400+i*10);writer.writerow(row)
 def build_proof(self):
  histories={}
  for g in ('men','ladies'):
   path=self.flat/(g+'_chrono.csv')
   with path.open() as handle:rows=list(csv.DictReader(handle))
   histories[g]={'sha256':digest(path.read_bytes()),'rows':len(rows),'latest_date':max(r['Date'][:10] for r in rows)}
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
  for g in ('men','ladies'):self.write_history(g,('2026-11-26',))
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
  self.write_history('men',('2026-12-04corrupt',))
  self.build_proof();self.invoke()
  with self.assertRaisesRegex(recap.WeeklyRecapError,'invalid accepted history date'):self.prepare()

 def test_classified_and_rating_fields_are_required_in_actual_preparation(self):
  cases=[('dated-ID-only',None,None),('missing-event','Event',None),('blank-event','Event',''),
         ('missing-place','Place',None),('blank-place','Place',''),('NaN-place','Place','NaN'),
         ('infinite-place','Place','inf'),('fractional-place','Place','1.5'),('DNF-place','Place','DNF'),
         ('DNF-status','result_status','DNF'),('missing-rating','Elo',None),('blank-rating','Pelo',''),
         ('NaN-rating','Elo','NaN'),('infinite-rating','Pelo','inf'),('missing-discipline','Slalom_Pelo',None),
         ('corrupt-discipline','Slalom_Pelo','bad')]
  for label,key,value in cases:
   with self.subTest(label=label):
    self.write_history('men');path=self.flat/'men_chrono.csv'
    with path.open() as handle:reader=csv.DictReader(handle);fields=list(reader.fieldnames);rows=list(reader)
    if key is None:fields=['Date','ID'];rows=[{k:r[k] for k in fields} for r in rows]
    elif value is None:
     fields.remove(key)
     for row in rows:row.pop(key)
    else:
     for row in rows:row[key]=value
    with path.open('w',newline='') as handle:writer=csv.DictWriter(handle,fields);writer.writeheader();writer.writerows(rows)
    self.build_proof();self.invoke()
    with self.assertRaises(recap.WeeklyRecapError):self.prepare()
 def test_fixture_matches_actual_R_streams_and_preserves_blank_discipline_policy(self):
  source=(ROOT/'content/post/shared/alpine_feature_state.R').read_text()
  block=re.search(r'alpine_streams <- c\((.*?)\)',source,re.S).group(1)
  streams=re.findall(r'"([^"]+)"',block);expected=set(streams+[x.removesuffix('Elo')+'Pelo' for x in streams])
  self.assertEqual(expected,set(recap.ALPINE_RATINGS))
  path=self.flat/'men_chrono.csv'
  with path.open() as handle:reader=csv.DictReader(handle);fields=reader.fieldnames;rows=list(reader)
  for row in rows:row['Downhill_Pelo']=''
  with path.open('w',newline='') as handle:writer=csv.DictWriter(handle,fields);writer.writeheader();writer.writerows(rows)
  self.build_proof();self.invoke();self.prepare()
  with (self.prepared/'alpine/men_chrono.csv').open() as handle:self.assertTrue(all(r['Downhill_Pelo']=='' for r in csv.DictReader(handle)))

 def set_weekly_numeric(self,values):
  for gender in ('men','ladies'):
   self.write_history(gender);path=self.flat/(gender+'_chrono.csv')
   with path.open() as handle:reader=csv.DictReader(handle);fields=reader.fieldnames;rows=list(reader)
   for row in rows:
    if row['Date']=='2026-12-04':row.update(values)
   with path.open('w',newline='') as handle:writer=csv.DictWriter(handle,fields);writer.writeheader();writer.writerows(rows)
  self.build_proof();self.invoke()
 def test_numeric_underscores_reject_in_actual_authenticated_preparation(self):
  for key,value in [('Place','1_0'),('Elo','1_400'),('Pelo','1_400'),('Slalom_Pelo','1_400')]:
   with self.subTest(field=key):
    self.set_weekly_numeric({key:value})
    with self.assertRaisesRegex(recap.WeeklyRecapError,'nonclassified|invalid usable'):self.prepare()
 def test_decimal_and_scientific_values_remain_unchanged_in_actual_preparation(self):
  for values in [{'Place':'1.0','Elo':'+1400.0','Pelo':'1400.','Slalom_Pelo':'1400.0'},
                 {'Place':'1e0','Elo':'1.4e3','Pelo':'+1.4E+03','Slalom_Pelo':'.14e4'}]:
   with self.subTest(values=values):
    self.set_weekly_numeric(values);self.prepare()
    for gender in ('men','ladies'):
     with (self.prepared/'alpine'/(gender+'_chrono.csv')).open() as handle:row=next(r for r in csv.DictReader(handle) if r['Date']=='2026-12-04')
     self.assertEqual(values,{key:row[key] for key in values})
    self.assertEqual(2,json.loads(self.inputs.read_text())['weekly_coverage']['alpine']['accepted_rows'])

if __name__=='__main__':unittest.main()
