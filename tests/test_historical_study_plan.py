"""No real parameter selection/fits/draws; synthetic learner inputs + metadata planner."""
import copy,csv,hashlib,json,math,shutil,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import historical_xc_benchmark as h

class StudyPlanTests(unittest.TestCase):
 def setUp(self):self.proposal=json.loads((h.ROOT/'internal/historical_benchmark/study-proposal.json').read_text())
 def synthetic_metrics(self):
  cs=h.study_candidates(self.proposal);rows=[];events=[e for e in self.proposal['events']if e['role']=='settings_selection'];metadata={'proposal_sha256':hashlib.sha256(h.canonical(self.proposal)).hexdigest(),'events':[]}
  for e in events:
   day=e['event_key']['Date'];cohort=hashlib.sha256(('synthetic:'+day).encode()).hexdigest();metadata['events'].append({'event_key':e['event_key'],'cohort_sha256':cohort})
   for i,c in enumerate(cs):rows.append({'event_date':day,'candidate_id':c['candidate_id'],'role':'settings_selection','training_label_max_date':str(h.date.fromisoformat(day)-__import__('datetime').timedelta(days=1)),'n_entries':e['expected_observed_entries'],'forecasted_entries':e['expected_observed_entries'],'cohort_sha256':cohort,'fit_sha256':'a'*64,'podium_brier_entry_mean':.01+i*.005,'win_brier_entry_mean':.005+i*.001})
  return rows,metadata
 def prep(self):return {'label_cutoff_exclusive':self.proposal['preparation_decay']['fit_before'],'label_max_date':'2021-12-11','half_life_days':180,'decay_lambda':math.log(2)/180}
 def test_seed_roles_and_dates_are_frozen_and_arms_share_seed(self):
  self.assertEqual(h.study_seed(self.proposal,'2025-12-07','simulation'),h.study_seed(self.proposal,'2025-12-07','simulation'));self.assertNotEqual(h.study_seed(self.proposal,'2025-12-07','simulation'),h.study_seed(self.proposal,'2025-12-14','simulation'));self.assertNotEqual(h.study_seed(self.proposal,'2025-12-07','fill','001'),h.study_seed(self.proposal,'2025-12-07','fill','1'))
 def test_frozen_objective_and_two_arm_pilot_cannot_drift(self):
  for field,value in [('phase','accuracy_study'),('arms',['current_extra_mean','no_extra_mean','third']),('selection_objective',{'primary':'rank_accuracy'})]:
   p=copy.deepcopy(self.proposal);p[field]=value
   with self.assertRaises(ValueError):h.study_candidates(p)
 def test_freeze_receipt_must_match_registered_selection_cutoff(self):
  rows,m=self.synthetic_metrics();r=h.select_study_candidate(rows,self.proposal,m);r['label_cutoff_exclusive']='2023-03-01'
  with self.assertRaises(ValueError):h.validate_study_settings_for_event(r,'2024-12-06',self.proposal,self.prep())
 def test_four_coherent_vectors_no_postevent_values(self):
  c=h.study_candidates(self.proposal);self.assertEqual(len(c),4);self.assertEqual({x['n_history_required']for x in c},{10,24});self.assertTrue(all(x['gam_fill_weight_factor']==1 and x['sd_scale_factor']==1 and x['sd_min']==5 and x['sd_max']==100 for x in c))
 def test_complete_selection_properloss_then_freeze(self):
  rows,metadata=self.synthetic_metrics();r=h.select_study_candidate(rows,self.proposal,metadata);s=h.validate_study_settings_for_event(r,'2024-12-06',self.proposal,self.prep());self.assertEqual(r['selected_candidate_id'],'H10_half180');self.assertIn('preparation_decay_lambda',s);self.assertFalse(r['execution_authority'])
 def test_selection_rejects_development_or_future_feedback(self):
  rows,m=self.synthetic_metrics();rows[0]['event_date']='2025-12-07'
  with self.assertRaises(ValueError):h.select_study_candidate(rows,self.proposal,m)
 def test_selection_requires_all_24_cells(self):
  rows,m=self.synthetic_metrics()
  with self.assertRaisesRegex(ValueError,'Incomplete'):h.select_study_candidate(rows[:-1],self.proposal,m)
 def test_frozen_field_hash_not_just_same_count(self):
  rows,m=self.synthetic_metrics()
  for r in rows:r['cohort_sha256']='b'*64
  with self.assertRaisesRegex(ValueError,'frozen observed'):h.select_study_candidate(rows,self.proposal,m)
 def test_candidate_cannot_refit_or_shrink_field(self):
  for key,value in [('fit_sha256','b'*64),('forecasted_entries',1)]:
   rows,m=self.synthetic_metrics();rows[1][key]=value
   with self.assertRaises(ValueError):h.select_study_candidate(rows,self.proposal,m)
 def test_training_label_at_event_cutoff_rejected(self):
  rows,m=self.synthetic_metrics();rows[0]['training_label_max_date']=rows[0]['event_date']
  with self.assertRaisesRegex(ValueError,'cutoff'):h.select_study_candidate(rows,self.proposal,m)
 def test_preparation_learning_earlier_points_objective(self):
  rows=[{'ID':'synthetic-a','Date':f'2020-01-{i+1:02}','Distance':'10','Technique':'F','MS':'0','points':float(100-i*4),'_source_line':i}for i in range(10)]
  r=h.learn_preparation_decay(rows,self.proposal);self.assertEqual(len(r['losses']),5);self.assertIn(r['half_life_days'],[90,180,365,730,1460]);self.assertEqual(r['objective'],'training_point_MSE_not_probability_loss')
  rows.append({**rows[-1],'Date':'2021-12-12'})
  with self.assertRaisesRegex(ValueError,'future'):h.learn_preparation_decay(rows,self.proposal)
 def test_settings_receipts_cannot_cross_evaluation(self):
  rows,m=self.synthetic_metrics();r=h.select_study_candidate(rows,self.proposal,m);r['label_max_date']='2025-12-07'
  with self.assertRaises(ValueError):h.validate_study_settings_for_event(r,'2024-12-06',self.proposal,self.prep())
 def test_preparation_receipt_cannot_use_selection_labels(self):
  rows,m=self.synthetic_metrics();r=h.select_study_candidate(rows,self.proposal,m);prep=self.prep();prep['label_max_date']='2022-12-18'
  with self.assertRaisesRegex(ValueError,'Preparation'):h.validate_study_settings_for_event(r,'2024-12-06',self.proposal,prep)
 def make_history(self,root):
  p=copy.deepcopy(self.proposal);rows=[]
  for e in p['events']:
   e['expected_observed_entries']=2
   for i in range(2):rows.append({**e['event_key'],'ID':f'synthetic-{i}','Place':str(i+1)})
  rows.append({**rows[0],'Date':'2020-12-01','Season':'2021'})
  rows.append({**rows[0],'Date':'2026-02-01','Season':'POISON','Place':'FORBIDDEN_FINAL_LABEL'})
  path=root/'history.csv'
  with path.open('w')as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
  p['history_sha256']=h.digest(path);return p,path
 def test_materialization_reads_no_final_labels_or_current_params_or_R(self):
  with tempfile.TemporaryDirectory()as tmp:
   root=Path(tmp);p,path=self.make_history(root)
   with patch.object(h,'PARAMS',root/'DO_NOT_READ'),patch.object(h.subprocess,'run',side_effect=AssertionError('No process')):
    r=h.materialize_study_plan(p,path,root/'plan')
   self.assertEqual(r['fits_executed'],0);self.assertEqual(r['draws_executed'],0);self.assertFalse(r['settings_selection_executed']);self.assertEqual(len(r['events']),12);self.assertTrue(all(e['prior_max_date']<e['event_key']['Date']for e in r['events']))
 def test_pursuit_cannot_hide_behind_F_MS0(self):
  with tempfile.TemporaryDirectory()as tmp:
   root=Path(tmp);p,path=self.make_history(root);p['events'][0]['official_label']=p['events'][0]['official_label'].replace('Interval Start','Pursuit')
   with self.assertRaisesRegex(ValueError,'format'):h.materialize_study_plan(p,path,root/'plan')
 def test_plan_cannot_self_enable_execution(self):
  with tempfile.TemporaryDirectory()as tmp:
   root=Path(tmp);p,path=self.make_history(root);p['execution_authorized']=True
   with self.assertRaisesRegex(ValueError,'authority'):h.materialize_study_plan(p,path,root/'plan')
 @unittest.skipUnless(shutil.which('Rscript'),'Actual source SD audit requires Rscript/dplyr')
 def test_actual_source_SD_floor_valid_bound_and_fallback_without_draws(self):
  available=subprocess.run(['Rscript','--vanilla','-e','quit(status=if(requireNamespace("dplyr",quietly=TRUE))0 else 1)'],stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL)
  if available.returncode:self.skipTest('dplyr unavailable')
  r=subprocess.run(['Rscript','--vanilla',str(h.ROOT/'tests/historical_study_sd_audit.R'),str(h.SOURCE)],capture_output=True,text=True,timeout=20)
  self.assertEqual(r.returncode,0,r.stderr);self.assertIn('no fits or draws',r.stdout)
if __name__=='__main__':unittest.main()
