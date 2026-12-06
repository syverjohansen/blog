"""Synthetic complete receipt chains only: no actual learning/fits/draws."""
import copy,csv,hashlib,json,math,shutil,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import historical_xc_benchmark as h

class StudyPlanTests(unittest.TestCase):
 def setUp(self):
  source=h.ROOT/'tests/fixtures/xc-historical-source-9cf562.R'
  self.assertEqual(h.digest(source),'9cf56275455dda9d411c03505e635de03de1493b8674aae4b0a8a82575582221')
  binding=patch.object(h,'SOURCE',source);binding.start();self.addCleanup(binding.stop)
  self.proposal=json.loads((h.ROOT/'internal/historical_benchmark/study-proposal.json').read_text())
  self.points=[{'ID':'synthetic-a','Date':f'2020-01-{i+1:02}','Distance':'10','Technique':'F','MS':'0','points':float(100-i*4),'_source_line':i}for i in range(10)]
  events=[]
  for e in self.proposal['events']:
   day=e['event_key']['Date'];events.append({**e,'cohort_sha256':h.study_hash('synthetic-cohort:'+day),'recorded_labels_sha256':h.study_hash('synthetic-labels:'+day),'prior_row_reference_sha256':h.study_hash('synthetic-prefix:'+day),'prior_max_date':str(h.date.fromisoformat(day)-__import__('datetime').timedelta(days=1)),'fit_seed':h.study_seed(self.proposal,day,'fit'),'simulation_seed':h.study_seed(self.proposal,day,'simulation')})
  self.meta=h.bind_study_plan({'events':events,'fits_executed':0,'draws_executed':0,'settings_selection_executed':False,'approval_status':'pending_root_and_E'},self.proposal,h.preparation_row_evidence(self.points,self.proposal))
  self.preparation=h.learn_preparation_decay(self.points,self.proposal,self.meta)
 def prep(self):return copy.deepcopy(self.preparation)
 def synthetic_metrics(self):
  rows=[];fits=[];forecasts=[];context=h.study_receipt_context(self.proposal,self.meta)
  for e in self.proposal['events']:
   if e['role']!='settings_selection':continue
   day=e['event_key']['Date'];c=h.study_event_receipt_context(self.proposal,self.meta,self.preparation,day)
   fit=h.indexed_study_receipt('nordicnumbers.study-fit-evidence/v2',{**c,'model_sha256':h.study_hash('synthetic-model:'+day),'prepared_history_sha256':h.study_hash('synthetic-prepared:'+day),'automatic_fit_policy':'production_automatic_BIC_positive_filter_REML_once_shared','fit_count':1,'execution_authority':False});fits.append(fit)
   for i,candidate in enumerate(h.study_candidates(self.proposal)):
    cell={'event_date':day,'candidate_id':candidate['candidate_id'],'role':'settings_selection','training_label_max_date':c['training_label_max_date'],'n_entries':e['expected_observed_entries'],'forecasted_entries':e['expected_observed_entries'],'cohort_sha256':c['cohort_sha256'],'fit_sha256':fit['model_sha256'],'podium_brier_entry_mean':.01+i*.005,'win_brier_entry_mean':.005+i*.001}
    forecast=h.indexed_study_receipt('nordicnumbers.study-forecast-evidence/v2',{**c,'candidate_id':candidate['candidate_id'],'candidate_settings_sha256':h.study_hash(candidate),'fit_receipt_sha256':h.study_hash(fit),'output_artifact_sha256':h.study_hash('synthetic-output:'+day+candidate['candidate_id']),'arm':'current_extra_mean','n_simulations':self.proposal['n_simulations'],'cell':cell,'execution_authority':False});forecasts.append(forecast);rows.append({**cell,'forecast_receipt_sha256':h.study_hash(forecast)})
  self.evidence=h.indexed_study_receipt('nordicnumbers.study-selection-evidence/v2',{**context,'preparation_receipt_sha256':h.study_hash(self.preparation),'fit_receipts':fits,'forecast_receipts':forecasts,'execution_authority':False})
  return rows,copy.deepcopy(self.meta)
 def select(self,rows=None,metadata=None):
  if rows is None:rows,metadata=self.synthetic_metrics()
  return h.select_study_candidate(rows,self.proposal,metadata,self.preparation,self.evidence)
 def validate(self,receipt,proposal=None,prep=None,metadata=None,evidence=None):
  return h.validate_study_settings_for_event(receipt,'2024-12-06',proposal or self.proposal,prep or self.preparation,metadata=metadata or self.meta,selection_evidence=evidence or self.evidence)
 @staticmethod
 def retag(value):
  r=copy.deepcopy(value);r['receipt_id']='sha256:'+h.study_hash({k:v for k,v in r.items()if k!='receipt_id'});return r
 def test_seed_roles_and_dates_are_frozen_and_arms_share_seed(self):
  self.assertEqual(h.study_seed(self.proposal,'2025-12-07','simulation'),h.study_seed(self.proposal,'2025-12-07','simulation'));self.assertNotEqual(h.study_seed(self.proposal,'2025-12-07','simulation'),h.study_seed(self.proposal,'2025-12-14','simulation'));self.assertNotEqual(h.study_seed(self.proposal,'2025-12-07','fill','001'),h.study_seed(self.proposal,'2025-12-07','fill','1'))
 def test_frozen_objective_and_two_arm_pilot_cannot_drift(self):
  for field,value in [('phase','accuracy_study'),('arms',['current_extra_mean','no_extra_mean','third']),('selection_objective',{'primary':'rank_accuracy'})]:
   p=copy.deepcopy(self.proposal);p[field]=value
   with self.assertRaises(ValueError):h.study_candidates(p)
 def test_four_coherent_vectors_no_postevent_values(self):
  c=h.study_candidates(self.proposal);self.assertEqual(len(c),4);self.assertEqual({x['n_history_required']for x in c},{10,24});self.assertTrue(all(x['gam_fill_weight_factor']==1 and x['sd_scale_factor']==1 and x['sd_min']==5 and x['sd_max']==100 for x in c))
 def test_complete_selection_and_genuine_preparation_positive(self):
  receipt=self.select();settings=self.validate(receipt);self.assertEqual(receipt['selected_candidate_id'],'H10_half180');self.assertEqual(settings['preparation_decay_lambda'],self.preparation['decay_lambda']);self.assertFalse(receipt['execution_authority']);self.assertEqual(len(receipt['selection_cells']),24)
 def test_registered_nonwinner_rejected_even_with_retagged_receipt(self):
  r=self.select();r['selected_candidate_id']='H24_half730';r['settings']=h.study_candidates(self.proposal)[-1]
  with self.assertRaisesRegex(ValueError,'winner'):self.validate(self.retag(r))
 def test_preparation_nonwinner_rejected_even_with_retagged_receipt(self):
  r=self.select();prep=self.prep();self.assertEqual(prep['half_life_days'],90);prep.update(half_life_days=180,decay_lambda=math.log(2)/180)
  with self.assertRaisesRegex(ValueError,'winner'):self.validate(r,prep=self.retag(prep))
 def test_missing_schema_scores_authority_or_loss_evidence_rejected(self):
  receipt=self.select()
  for field in ['schema_id','version','execution_authority','scores','selection_cells','selection_evidence_sha256','proposal_sha256','plan_sha256','receipt_id']:
   r=copy.deepcopy(receipt);r.pop(field)
   with self.subTest(field=field),self.assertRaises(ValueError):self.validate(self.retag(r)if field!='receipt_id'else r)
  for field in ['schema_id','version','execution_authority','losses','training_rows_sha256','objective','rows_scored','loss_evidence_sha256']:
   prep=self.prep();prep.pop(field)
   with self.subTest(prep_field=field),self.assertRaises(ValueError):self.validate(receipt,prep=self.retag(prep))
 def test_proposal_source_history_seed_or_policy_change_rejects_old_receipts(self):
  receipt=self.select()
  for field,value in [('source_sha256','f'*64),('history_sha256','e'*64),('seed',987654),('selection_freeze_exclusive','2023-03-01')]:
   p=copy.deepcopy(self.proposal);p[field]=value
   with self.subTest(field=field),self.assertRaises(ValueError):self.validate(receipt,proposal=p)
 def test_rebound_changed_proposal_also_rejects_old_evidence(self):
  receipt=self.select()
  for key,value in [('source_sha256','d'*64),('history_sha256','c'*64)]:
   p=copy.deepcopy(self.proposal);p[key]=value;m=h.bind_study_plan(self.meta,p,self.meta['preparation_evidence'])
   with self.subTest(key=key),self.assertRaises(ValueError):self.validate(receipt,proposal=p,metadata=m)
 def test_changed_external_plan_rejects_old_receipt(self):
  receipt=self.select();m=copy.deepcopy(self.meta);m['events'][0]['prior_row_reference_sha256']='b'*64;m=h.bind_study_plan(m,self.proposal,m['preparation_evidence'])
  with self.assertRaises(ValueError):self.validate(receipt,metadata=m)
 def test_no_external_plan_or_selection_evidence_fails_closed(self):
  receipt=self.select()
  with self.assertRaisesRegex(ValueError,'external plan'):h.validate_study_settings_for_event(receipt,'2024-12-06',self.proposal,self.preparation)
  with self.assertRaises(ValueError):h.validate_study_settings_for_event(receipt,'2024-12-06',self.proposal,self.preparation,metadata=self.meta)
 def test_selection_requires_all_24_cells_and_only_earlier_roles(self):
  rows,m=self.synthetic_metrics()
  with self.assertRaisesRegex(ValueError,'Incomplete'):self.select(rows[:-1],m)
  rows[0]['event_date']='2025-12-07'
  with self.assertRaises(ValueError):self.select(rows,m)
 def test_changed_field_fit_or_cutoff_cell_rejected(self):
  for key,value in [('cohort_sha256','b'*64),('fit_sha256','b'*64),('forecasted_entries',1),('training_label_max_date','2025-12-07')]:
   rows,m=self.synthetic_metrics();rows[0][key]=value
   with self.subTest(key=key),self.assertRaises(ValueError):self.select(rows,m)
 def test_source_prefix_seed_label_or_preparation_fit_forecast_bindings(self):
  for collection,key,value in [('fit_receipts','source_sha256','b'*64),('fit_receipts','history_sha256','b'*64),('fit_receipts','prefix_row_reference_sha256','b'*64),('fit_receipts','preparation_receipt_sha256','b'*64),('fit_receipts','fit_seed',1),('fit_receipts','automatic_fit_policy','manual_features'),('fit_receipts','fit_count',True),('forecast_receipts','arm','no_extra_mean'),('forecast_receipts','n_simulations',10),('forecast_receipts','simulation_seed',1),('forecast_receipts','label_values_sha256','b'*64),('forecast_receipts','candidate_settings_sha256','b'*64),('forecast_receipts','fit_receipt_sha256','b'*64)]:
   rows,m=self.synthetic_metrics();e=copy.deepcopy(self.evidence);e[collection][0][key]=value;e[collection][0]=self.retag(e[collection][0]);e=self.retag(e)
   with self.subTest(collection=collection,key=key),self.assertRaises(ValueError):h.select_study_candidate(rows,self.proposal,m,self.preparation,e)
 def test_missing_fit_or_forecast_evidence_rejected(self):
  for collection in ['fit_receipts','forecast_receipts']:
   rows,m=self.synthetic_metrics();e=copy.deepcopy(self.evidence);e[collection].pop();e=self.retag(e)
   with self.assertRaises(ValueError):h.select_study_candidate(rows,self.proposal,m,self.preparation,e)
 def test_preparation_loss_grid_counts_finite_mse_and_objective(self):
  receipt=self.select()
  for mutation in ['missing','duplicate','nan','negative','count','float_count','mse','objective','rowset','cutoff','winner_tie']:
   p=self.prep()
   if mutation=='missing':p['losses'].pop()
   elif mutation=='duplicate':p['losses'][-1]=copy.deepcopy(p['losses'][0])
   elif mutation=='nan':p['losses'][0]['training_point_MSE']=float('nan')
   elif mutation=='negative':p['losses'][0]['squared_error_sum']=-1
   elif mutation=='count':p['losses'][0]['rows_scored']+=1
   elif mutation=='float_count':p['losses'][0]['rows_scored']=float(p['losses'][0]['rows_scored'])
   elif mutation=='mse':p['losses'][0]['training_point_MSE']+=1
   elif mutation=='objective':p['objective']='downstream_Brier'
   elif mutation=='rowset':p['training_rows_sha256']='b'*64
   elif mutation=='cutoff':p['label_max_date']='2022-12-18'
   else:
    for x in p['losses']:x['squared_error_sum']=x['rows_scored'];x['training_point_MSE']=1.0
    p['half_life_days']=180;p['decay_lambda']=math.log(2)/180
   if mutation=='nan':
    with self.assertRaises(ValueError):h.validate_preparation_receipt(p,self.proposal,self.meta)
    continue
   p['loss_evidence_sha256']=h.study_hash(p['losses']);p=self.retag(p)
   with self.subTest(mutation=mutation),self.assertRaises(ValueError):h.validate_preparation_receipt(p,self.proposal,self.meta)
 def test_finite_preparation_tie_rule_positive(self):
  points=copy.deepcopy(self.points)
  for row in points:row['points']=0.0
  metadata=h.bind_study_plan(self.meta,self.proposal,h.preparation_row_evidence(points,self.proposal))
  prep=h.learn_preparation_decay(points,self.proposal,metadata);self.assertEqual(prep['half_life_days'],90);self.assertTrue(all(x['training_point_MSE']==0 for x in prep['losses']));h.validate_preparation_receipt(prep,self.proposal,metadata)
 def test_distribution_objective_tie_rule_positive(self):
  rows,m=self.synthetic_metrics();e=copy.deepcopy(self.evidence)
  for f in e['forecast_receipts']:
   f['cell']['podium_brier_entry_mean']=.01;f['cell']['win_brier_entry_mean']=.005
  e['forecast_receipts']=[self.retag(f)for f in e['forecast_receipts']];e=self.retag(e)
  rows=[{**f['cell'],'forecast_receipt_sha256':h.study_hash(f)}for f in e['forecast_receipts']]
  receipt=h.select_study_candidate(rows,self.proposal,m,self.preparation,e);self.assertEqual(receipt['selected_candidate_id'],'H10_half180');self.validate(receipt,evidence=e)
 def test_preparation_learning_earlier_points_and_exact_input_rowset(self):
  self.assertEqual(len(self.preparation['losses']),5);self.assertEqual(self.preparation['objective'],'training_point_MSE_not_probability_loss')
  rows=copy.deepcopy(self.points);rows[0]['points']=1
  with self.assertRaisesRegex(ValueError,'rowset'):h.learn_preparation_decay(rows,self.proposal,self.meta)
  rows=copy.deepcopy(self.points);rows[0]['Date']='2021-12-12'
  with self.assertRaisesRegex(ValueError,'future'):h.learn_preparation_decay(rows,self.proposal,self.meta)
 def make_history(self,root):
  p=copy.deepcopy(self.proposal);rows=[]
  for e in p['events']:
   e['expected_observed_entries']=2
   for i in range(2):rows.append({**e['event_key'],'ID':f'synthetic-{i}','Place':str(i+1)})
  rows.append({**rows[0],'Date':'2020-12-01','Season':'2021'});rows.append({**rows[0],'Date':'2026-02-01','Season':'POISON','Place':'FORBIDDEN_FINAL_LABEL'})
  path=root/'history.csv'
  with path.open('w')as f:w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
  p['history_sha256']=h.digest(path);return p,path
 def test_materialization_reads_no_final_labels_or_current_params_or_R(self):
  with tempfile.TemporaryDirectory()as tmp:
   root=Path(tmp);p,path=self.make_history(root)
   with patch.object(h,'PARAMS',root/'DO_NOT_READ'),patch.object(h.subprocess,'run',side_effect=AssertionError('No process')):r=h.materialize_study_plan(p,path,root/'plan')
   self.assertEqual(r['fits_executed'],0);self.assertEqual(r['draws_executed'],0);self.assertFalse(r['settings_selection_executed']);self.assertEqual(len(r['events']),12);self.assertTrue(all(e['prior_max_date']<e['event_key']['Date']for e in r['events']));h.validate_frozen_study_plan(r,p)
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
