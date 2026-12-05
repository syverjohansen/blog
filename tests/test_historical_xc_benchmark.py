"""No-fit temporal/metric regressions for the separate retrospective protocol."""
import copy,csv,json,math,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import historical_xc_benchmark as h

class HistoricalBenchmarkTests(unittest.TestCase):
 def setUp(self):
  source=h.ROOT/'tests/fixtures/xc-historical-source-9cf562.R'
  self.assertEqual(h.digest(source),'9cf56275455dda9d411c03505e635de03de1493b8674aae4b0a8a82575582221')
  binding=patch.object(h,'SOURCE',source);binding.start();self.addCleanup(binding.stop)
 def test_historical_registration_is_not_retagged_as_current_source(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root)
   self.assertEqual(m['source_sha256'],h.digest(h.SOURCE))
   current=h.ROOT/'content/post/cross-country/drafts/race-picks-simulation.R'
   self.assertNotEqual(h.digest(current),m['source_sha256'])
   with patch.object(h,'SOURCE',current),self.assertRaisesRegex(ValueError,'Pinned source/data mismatch'):h.prepare(m,raw,elev,root/'out')
 def test_strict_same_date_lag_and_current_target_exclusion(self):
  rows=[{'ID':'one','Date':d,'Distance':'10','Technique':'F','points':p,'_source_line':i}for i,(d,p)in enumerate([('2025-01-01',10),('2025-01-02',20),('2025-01-02',999),('2025-01-03',30)])]
  lags=h.strict_lag(rows,.01);self.assertEqual(lags[0],0);self.assertEqual(lags[1],10);self.assertEqual(lags[2],10);self.assertAlmostEqual(lags[3],(10*math.exp(-.02)+(20+999)*math.exp(-.01))/(math.exp(-.02)+2*math.exp(-.01)))
 def test_lag_matches_literal_strict_date_formula_cross_product(self):
  rows=[]
  for athlete in ['a','b']:
   for i in range(20):rows.append({'ID':athlete,'Date':f'2025-01-{i//2+1:02}','Distance':'Sprint'if i%3==0 else'10','Technique':['C','F','P'][i%3],'points':float(i*3+2),'_source_line':len(rows)})
  lags=h.strict_lag(rows,.003)
  for r in rows:
   prior=[x for x in rows if x['ID']==r['ID']and x['Date']<r['Date']and h.lookup_category(r)in h.categories(x)]
   weights=[math.exp(-.003*(h.date.fromisoformat(r['Date'])-h.date.fromisoformat(x['Date'])).days)for x in prior]
   expected=sum(x['points']*w for x,w in zip(prior,weights))/sum(weights)if weights else 0
   self.assertAlmostEqual(lags[r['_source_line']],expected)
 def fixture(self,folder,modify=False):
  manifest=json.loads((h.ROOT/'internal/historical_benchmark/trondheim-development.json').read_text());event=manifest['event'];rows=[]
  for i in range(1,112):
   rows.append({**event,'ID':str(i),'Date':'2025-12-01','Race':'1','Place':str(i),**{c:1300+i for c in h.CHANNELS},'Elo':99999})
   rows.append({**event,'ID':str(i),'Place':str(112-i if modify else i),**{c:999999 if modify else 1 for c in h.CHANNELS},'Elo':-99999})
  rows.append({**event,'ID':'future','Date':'2026-02-01','Season':'9999','Race':'9999','Place':'POISON',**{c:-100000 for c in h.CHANNELS},'Elo':0})
  path=folder/('altered.csv'if modify else'raw.csv')
  with path.open('w')as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
  manifest['history_sha256']=h.digest(path);elev=folder/'elev.csv';elev.write_text('City,Country,Elevation\nTrondheim,Norway,186\n')
  return manifest,path,elev
 def test_heldout_labels_ratings_and_later_rows_never_change_prepared_predictors(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);a=h.prepare(m,raw,elev,root/'a');m2,raw2,elev=self.fixture(root,True);b=h.prepare(m2,raw2,elev,root/'b')
   self.assertEqual(a['prepared_history_sha256'],b['prepared_history_sha256']);self.assertEqual(a['prefix_rows'],111);self.assertEqual(a['prefix_max_date'],'2025-12-01');self.assertNotEqual(a['labels_sha256'],b['labels_sha256'])
   request=json.loads((root/'a/request.json').read_text());self.assertNotIn('labels',request);self.assertNotIn('Place',request);self.assertNotIn('points',request);self.assertEqual(len(request['athlete_ids']),111)
 def test_changed_history_hash_rejects_before_fit(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);m['history_sha256']='0'*64
   with self.assertRaisesRegex(ValueError,'Pinned'):h.prepare(m,raw,elev,root/'a')
 def test_observed_field_cannot_silently_shrink(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);m['expected_observed_field']=110
   with self.assertRaisesRegex(ValueError,'field mismatch'):h.prepare(m,raw,elev,root/'a')
 def test_tampered_prepared_input_never_starts_R(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);h.prepare(m,raw,elev,root/'a');(root/'a/history.csv').write_text('poison')
   with patch.object(h.subprocess,'run')as run:
    with self.assertRaisesRegex(ValueError,'mismatch'):h.execute(root/'a')
    run.assert_not_called()
 def test_one_shot_reservation_prevents_second_fit(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);h.prepare(m,raw,elev,root/'a');(root/'a/execution-reserved').touch()
   with patch.object(h.subprocess,'run')as run:
    with self.assertRaises(FileExistsError):h.execute(root/'a')
    run.assert_not_called()
 def test_metrics_perfect_and_cohort_rejection(self):
  labels=[{'athlete_id':str(i),'place':i}for i in range(1,4)];rows=[{'athlete_id':str(i),'top_1':1000 if i==1 else 0,'top_3':1000}for i in range(1,4)];arm={'counts':rows,'distributions':[{'athlete_id':str(i),'mean':4-i}for i in range(1,4)]};o={'arms':{a:copy.deepcopy(arm)for a in ['current_extra_mean','no_extra_mean']},'n_simulations':1000}
  result=h.score(o,labels);self.assertEqual(result['current_extra_mean']['win_brier_entry_mean'],0);self.assertEqual(result['current_extra_mean']['classified_pair_rank_accuracy'],1)
  o['arms']['no_extra_mean']['counts'].append(copy.deepcopy(rows[-1]))
  with self.assertRaisesRegex(ValueError,'field changed'):h.score(o,labels)
 def test_reserved_window_never_becomes_development_event(self):
  with tempfile.TemporaryDirectory()as temp:
   root=Path(temp);m,raw,elev=self.fixture(root);m['reserved_later_window']['start']='2025-12-01'
   with self.assertRaisesRegex(ValueError,'window'):h.prepare(m,raw,elev,root/'a')
if __name__=='__main__':unittest.main()

class GuardTests(unittest.TestCase):
 def test_tiny_no_R_timeout_kills_process_group(self):
  import sys
  with tempfile.TemporaryFile(mode='w')as log:
   r=h.run_guarded([sys.executable,'-c','import time;time.sleep(10)'],log,wall_seconds=.2)
  self.assertEqual(r['termination_reason'],'parent_wall_timeout');self.assertNotEqual(r['returncode'],0)
 def test_tiny_no_R_memory_guard_kills_process_group(self):
  import sys
  with tempfile.TemporaryFile(mode='w')as log:
   r=h.run_guarded([sys.executable,'-c','import time;time.sleep(10)'],log,memory_bytes=1)
  self.assertEqual(r['termination_reason'],'monitored_process_tree_RSS_exceeded');self.assertNotEqual(r['returncode'],0)
