import base64,copy,hashlib,json,re,tempfile,unittest
from datetime import date
from pathlib import Path
from pipelines.weekly_market_recap import render_market_section,validate,SCHEMA

class MarketRecapTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  self.path='data/cross-country/drafts/race-picks/20261212/odds-men-win.json';p=self.root/self.path;p.parent.mkdir(parents=True)
  self.table={'headers':['Skier','ID','Sex','Model probability (%)','Market implied (%)'],'rows':[['One',1,'M',60,40],['Two',2,'M',40,60]]};p.write_text(json.dumps(self.table))
  self.record=dict(schema=SCHEMA,event_key='FIS:CC:52105',event_date='2026-12-12',sport='cross-country',sex='M',label='Race',target='win',forecast_status='original_pre_race',forecast_available_at='2026-12-11T20:00:00Z',market_available_at='2026-12-11T20:00:00Z',event_start_at='2026-12-12T13:30:00Z',timestamp_authority='public_git_publication',public_comparison_commit='a'*40,public_comparison_path=self.path,source_sha256={'comparison_table':hashlib.sha256(p.read_bytes()).hexdigest(),'official_results':'b'*64},coverage='partial',rows=[dict(athlete_id='1',name='One',model_percent=60,market_percent=40,finish_rank=2,outcome_status='classified'),dict(athlete_id='2',name='Two',model_percent=40,market_percent=60,finish_rank=1,outcome_status='classified')])
 def put(self,r=None,name='one.json'):
  folder=self.root/'race-picks/market-evaluations';folder.mkdir(parents=True,exist_ok=True);(folder/name).write_text(json.dumps(self.record if r is None else r))
 def render(self):return '\n'.join(render_market_section(date(2026,12,14),self.root))
 def payload(self):return json.loads(base64.b64decode(re.search(r' data="([^"]+)"',self.render()).group(1)))
 def test_actual_week_original_favourites_and_finishes(self):
  self.put();p=self.payload();self.assertEqual(p['comparisons'][0]['model'],[dict(name='One',percent=60,finish_rank=2)]);self.assertEqual(p['comparisons'][0]['market'],[dict(name='Two',percent=60,finish_rank=1)]);self.assertIn('[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)',self.render())
 def test_retrospective_or_late_never_scored(self):
  for key,value in [('forecast_status','retrospective'),('forecast_available_at','2026-12-13T01:00:00Z'),('market_available_at','2026-12-13T01:00:00Z')]:
   r=copy.deepcopy(self.record);r[key]=value
   with self.assertRaises(ValueError):validate(r,self.root)
 def test_changed_probability_or_outcome_missing_cannot_be_invented(self):
  r=copy.deepcopy(self.record);r['rows'][0]['model_percent']=61
  with self.assertRaises(ValueError):validate(r,self.root)
  r=copy.deepcopy(self.record);r['rows'][0].update(finish_rank=0,outcome_status='unavailable')
  with self.assertRaises(ValueError):validate(r,self.root)
 def test_unknown_finish_stays_unavailable(self):
  r=copy.deepcopy(self.record);r['rows'][0].update(finish_rank=None,outcome_status='unavailable');self.put(r);self.assertIsNone(self.payload()['comparisons'][0]['model'][0]['finish_rank'])
 def test_duplicate_and_wrong_sex_keys_rejected(self):
  r=copy.deepcopy(self.record);r['rows'].append(r['rows'][0])
  with self.assertRaises(ValueError):validate(r,self.root)
  r=copy.deepcopy(self.record);r['sex']='L'
  with self.assertRaises(ValueError):validate(r,self.root)
 def test_invalid_optional_record_does_not_block_good_event(self):
  self.put();bad=copy.deepcopy(self.record);bad['event_key']='FIS:CC:999';bad['rows'][0]['model_percent']=float('nan');self.put(bad,'bad.json');self.assertEqual(len(self.payload()['comparisons']),1);self.assertEqual(self.payload()['invalid_count'],1)
 def test_outside_week_not_counted(self):
  r=copy.deepcopy(self.record);r['event_date']='2026-12-01';self.put(r);self.assertEqual(self.payload()['comparisons'],[])
 def test_no_records_explicitly_unavailable(self):self.assertEqual(self.payload()['comparisons'],[])
 def test_unsafe_source_and_changed_source_hash_rejected(self):
  r=copy.deepcopy(self.record);r['public_comparison_path']='../private.json'
  with self.assertRaises(ValueError):validate(r,self.root)
  (self.root/self.path).write_text('{}')
  with self.assertRaises(ValueError):validate(self.record,self.root)
 def test_duplicate_event_never_overweights_table(self):
  self.put();self.put(name='two.json');self.assertEqual(len(self.payload()['comparisons']),1)
 def test_tied_favourites_are_all_shown_without_arbitrary_winner(self):
  self.table['rows'][0][-1]=60
  p=self.root/self.path;p.write_text(json.dumps(self.table));self.record['source_sha256']['comparison_table']=hashlib.sha256(p.read_bytes()).hexdigest();self.record['rows'][0]['market_percent']=60
  self.put();self.assertEqual(self.payload()['comparisons'][0]['market'],[dict(name='One',percent=60,finish_rank=2),dict(name='Two',percent=60,finish_rank=1)])
 def test_official_source_authority_required(self):
  r=copy.deepcopy(self.record);del r['source_sha256']['official_results']
  with self.assertRaises(ValueError):validate(r,self.root)
 def test_monday_required(self):
  with self.assertRaises(ValueError):render_market_section(date(2026,12,13),self.root)
