"""Fictional explicit-null anchor contract; no producer/data/network/model calls."""
import copy,json,shutil,tempfile,unittest
from pathlib import Path
from pipelines import cross_country_provider_ledger as p
FIXTURE=Path(__file__).resolve().parent/'fixtures/xc_provider_prediction'
def evidence(root):
 root=root.resolve()
 shutil.copytree(FIXTURE,root/'evidence');f=root/'evidence'
 paths=dict(capture=f/'captured/report.json',observations=f/'captured/source-observations.csv',qualification=f/'qualification.json',policy=f/'policy.json',ledger=f/'ledger/provider-prediction-ledger.json',report=f/'ledger/report.json')
 return dict(**paths,pins={k:p.digest(v.read_bytes()) for k,v in paths.items()})
def write(ev,key,obj):
 ev[key].write_text(json.dumps(obj,allow_nan=False)+'\n');ev['pins'][key]=p.digest(ev[key].read_bytes())
def v2(ev):
 q=json.loads(ev['qualification'].read_bytes());q['schema_version']=p.PREFIX+'prediction-qualification/v2'
 for a in q['anchors']:
  a['ratings']['Sprint_C_Elo']=None;a['previous']['Sprint_C_Elo']=None
 write(ev,'qualification',q);l=json.loads(ev['ledger'].read_bytes());l['schema_version']=p.PREFIX+'fixed-anchor-ledger/v2';l['source_sha256']['qualification']=ev['pins']['qualification'];write(ev,'ledger',l);r=json.loads(ev['report'].read_bytes());r['schema_version']=p.PREFIX+'fixed-anchor-report/v2';r['source_sha256']['qualification']=ev['pins']['qualification'];r['ledger_sha256']=ev['pins']['ledger'];write(ev,'report',r);return q
class Tests(unittest.TestCase):
 def test_v1_frozen_fixture_stays_valid(self):
  with tempfile.TemporaryDirectory() as d:self.assertEqual(len(p.validate_provider_ledger(**evidence(Path(d)))['ledger']['rows']),2)
 def test_v2_explicit_null_inactive_agrees_with_finite_oracle(self):
  with tempfile.TemporaryDirectory() as d:
   ev=evidence(Path(d));q=v2(ev);before=ev['qualification'].read_bytes();result=p.validate_provider_ledger(**ev)
   self.assertEqual(before,ev['qualification'].read_bytes());self.assertTrue(result['ledger']['schema_version'].endswith('/v2'))
   for row in result['ledger']['rows']:self.assertEqual(row['ratings']['Sprint_C_Elo'],row['previous']['Sprint_C_Elo'])
 def test_missing_needed_version_nonfinite_and_event_fail(self):
  mutations=[lambda q:q.update(schema_version=p.PREFIX+'prediction-qualification/v1'),lambda q:q['anchors'][0]['ratings'].__setitem__('Elo',None),lambda q:q['anchors'][0]['ratings'].__setitem__('Sprint_C_Elo','NaN'),lambda q:q['anchors'][0]['previous'].__setitem__('Sprint_C_Elo',True),lambda q:q['events'][0].update(distance='Sprint',technique='C'),lambda q:q['events'][0].update(format='roller')]
  for edit in mutations:
   with self.subTest(edit=edit),tempfile.TemporaryDirectory() as d:
    ev=evidence(Path(d));q=v2(ev);edit(q);write(ev,'qualification',q)
    with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)
 def test_rehashed_returned_arithmetic_and_inactive_tamper_fail(self):
  for field in ('Elo','Sprint_C_Elo'):
   with self.subTest(field=field),tempfile.TemporaryDirectory() as d:
    ev=evidence(Path(d));v2(ev);l=json.loads(ev['ledger'].read_bytes());l['rows'][0]['ratings'][field]+=1;write(ev,'ledger',l);r=json.loads(ev['report'].read_bytes());r['ledger_sha256']=ev['pins']['ledger'];write(ev,'report',r)
    with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)
 def test_Offseason_requires_previous_active_not_unused_current(self):
  anchor={'event':'Offseason','ratings':{s:None for s in p.STREAMS},'previous':{s:1400 for s in p.STREAMS}}
  anchor['previous']['Sprint_C_Elo']=None;required=tuple(s for s in p.STREAMS if p.active(s,'Distance','F'))
  self.assertEqual(set(p.applicable_anchor_values(anchor,required)),{'Elo','Distance_Elo','Distance_F_Elo','Freestyle_Elo'})
  anchor['previous']['Distance_F_Elo']=None
  with self.assertRaises(p.ProviderLedgerError):p.applicable_anchor_values(anchor,required)
 def test_v2_overlay_receipt_binds_new_producer_v1_keeps_original(self):
  with tempfile.TemporaryDirectory() as d:
   ev=evidence(Path(d));v=p.validate_provider_ledger(**ev);_,old=p.apply_provider_overlay(v,{},{});self.assertEqual(old['producer_sha256'],p.PRODUCER_SHA256)
   v2(ev);v=p.validate_provider_ledger(**ev);_,new=p.apply_provider_overlay(v,{},{});self.assertEqual(new['producer_revision'],p.V2_PRODUCER_REVISION);self.assertEqual(new['producer_sha256'],p.V2_PRODUCER_SHA256);self.assertNotEqual(new['producer_sha256'],old['producer_sha256'])
if __name__=='__main__':unittest.main()
