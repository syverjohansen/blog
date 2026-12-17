"""Source-only controls: supplied ranks/context; no fit, draws or provider data."""
import copy
import hashlib
import importlib.util
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT=Path(__file__).resolve().parents[1]
FIXTURES=ROOT/'tests/fixtures/stage_rank_observer'
SPEC=importlib.util.spec_from_file_location('c_rank_prepare',ROOT/'pipelines/prepare_rank_observer.py')
api=importlib.util.module_from_spec(SPEC);SPEC.loader.exec_module(api)
MODEL=ROOT/'content/post/cross-country/drafts/weekly-picks-simulation.R'
CANONICAL=FIXTURES/'canonical_weekly_simulation.R'
OBSERVER=ROOT/'pipelines/cross_country_rank_observer.R'
SHARED=ROOT/'pipelines/xc_wc_payoff'

def sha(p):return hashlib.sha256(Path(p).read_bytes()).hexdigest()
class ObserverTests(unittest.TestCase):
 def setUp(self):
  self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
 def request(self,component='STAGE_FINISH',sex='M',n=3):
  x=json.loads((FIXTURES/'FICTIONAL_LOOKUP_REQUEST.json').read_text())
  ids=['42','43','-110925'] if n==3 else [str(i) for i in range(1,n+1)]
  x['typed_actor_order']=[dict(sex=sex,actor_id=i) for i in ids];x['event_template'].update(sex=sex,event_id='FICTIONAL_'+sex+'_FINAL',component_type=component)
  if component=='ORDINARY_FINISH':
   x['event_template'].update(event_kind='ORDINARY_INTERVAL',tour_id=None)
   x['forecast_target']['target_rank_hypothesis']='ORDINARY_FINAL_WC_CLASSIFICATION'
  if component=='TOUR_FINAL_GC':x['event_template'].update(event_kind='TOUR_FINAL_GC')
  x['forecast_target'].update(simulator_source_sha256=sha(MODEL),observer_source_sha256=sha(OBSERVER),lookup_context_id='FICTIONAL_CONTEXT_'+sex+'_'+component)
  return x
 def prepare(self,request,name):
  p=self.root/(name+'.json');p.write_text(json.dumps(request));out=self.root/name
  manifest=api.prepare(request=p,request_sha256=sha(p),payoff_source=SHARED,simulator_source=MODEL,observer_source=OBSERVER,canonical_source=CANONICAL,n_columns=4,output=out)
  api.verify_transport(out,sha(out/'manifest.json'))
  return out,manifest
 def test_exact_source_inverse_default_off_and_no_observer_rng_or_rank_calls(self):
  s=MODEL.read_text();s=s.replace('max_points = 100, rank_observer = NULL)','max_points = 100)')
  hook='''  # Source-only opt-in passive observer. Default has no additional calls/state.
  if (!is.null(rank_observer)) {
    nn_observe_original_ranks(rank_observer, athlete_ids, ranks_matrix)
  }
'''
  s=s.replace(hook,'')
  s=s.replace('points_system = wc_points, rank_observer_factory = NULL)', 'points_system = wc_points)')
  point_hook="""    # Optional supplied event observer. The factory is read-only and guarded;
    # no participation law or normal model output is changed.
    rank_observer <- if (is.null(rank_observer_factory)) NULL else
      nn_prepare_point_observer(rank_observer_factory, gender, i, race,
        as.character(race_startlist$ID), athlete_distributions, reference_date)

"""
  self.assertIn(point_hook,s);s=s.replace(point_hook,'')
  s=s.replace('sd_max = race_params$sd_max,\n      rank_observer = rank_observer','sd_max = race_params$sd_max')
  s=s.replace(',\n    rank_observer_factory = getOption("nordicnumbers.point_observer_factory", NULL)', '')
  self.assertEqual(s,CANONICAL.read_text())
  import re
  self.assertIsNone(re.search(r'\b(rnorm|runif|sample|rank|set\.seed)\s*\(',OBSERVER.read_text()))
 def test_context_once_projection_echo_and_no_raw_rank_transport(self):
  out,m=self.prepare(self.request(),'stage');p=json.loads((out/'shared_projection.json').read_text())
  self.assertEqual([v['points'] for v in p['lookup']],[50,47,44]);self.assertFalse(p['official_results_claimed']);self.assertFalse(p['source_parity_authenticated']);self.assertFalse(m['rank_or_score_dump'])
  self.assertEqual(m['canonical_model_source_sha256'],sha(CANONICAL));self.assertEqual(m['executed_simulator_source_sha256'],sha(MODEL));self.assertNotEqual(sha(MODEL),sha(CANONICAL))
  self.assertTrue(all(p[k] is None for k in ['p_start','conditional_mean_points','unconditional_mean_points']))
 def test_unsupported_GC_is_not_mis_scored_as_stage(self):
  for kind in ['TOUR_FINAL_GC']:
   out,_=self.prepare(self.request(kind),kind);p=json.loads((out/'shared_projection.json').read_text());self.assertFalse(p['supported']);self.assertTrue(all(v['points'] is None for v in p['lookup']))
 def test_shared_dated_daily_stage_is_not_ordinary_base(self):
  spec=importlib.util.spec_from_file_location('fixture_shared_stage_api',SHARED/'stage_points.py');shared=importlib.util.module_from_spec(spec);spec.loader.exec_module(shared)
  registry=json.loads((SHARED/'RULES_MAP.json').read_text());record=copy.deepcopy(self.request()['event_template'])
  record.update(actor_id='42',rank=1,rank_basis='OFFICIAL_STAGE_WC_CLASSIFICATION',classification_source_ref='fixture:classification-NOT-REAL',eligibility_source_ref='fixture:eligibility-NOT-REAL',component_eligible=True,classification_status='CLASSIFIED')
  self.assertEqual(shared.mapped_component(record,registry)['points'],50)
  record.update(component_type='ORDINARY_FINISH',event_kind='ORDINARY_INTERVAL',tour_id=None,rank_basis='OFFICIAL_RACE_FINAL_CLASSIFICATION')
  self.assertEqual(shared.mapped_component(record,registry)['points'],100)
 def test_all5_memberships_cannot_reconstruct_shared_stage_payoff(self):
  out,_=self.prepare(self.request(n=31),'31');p=json.loads((out/'shared_projection.json').read_text());values={v['rank']:v['points'] for v in p['lookup']}
  a=list(range(1,32));b=a[:];b[1],b[2]=b[2],b[1]
  membership=lambda ranks:[[int(x<=k) for k in [1,3,5,10,30]] for x in ranks]
  self.assertEqual(membership(a),membership(b));self.assertEqual([values[a[1]],values[b[1]]],[47,44])
 def test_typed_M_L_same_local_remains_distinct(self):
  m,_=self.prepare(self.request(sex='M'),'M');l,_=self.prepare(self.request(sex='L'),'L')
  a=json.loads((m/'shared_projection.json').read_text());b=json.loads((l/'shared_projection.json').read_text())
  self.assertEqual(a['typed_actor_order'][0]['actor_id'],b['typed_actor_order'][0]['actor_id']);self.assertNotEqual(a['typed_actor_order'][0]['sex'],b['typed_actor_order'][0]['sex']);self.assertNotEqual(a['context_sha256'],b['context_sha256'])
 def test_no_rank_body_official_evidence_or_source_substitution(self):
  x=self.request();x['rank_matrix']=[[1,2,3]]
  with self.assertRaisesRegex(ValueError,'context-only'):self.prepare(x,'raw')
  x=self.request();x['forecast_target']['rank_matrix']=[[1,2,3]]
  with self.assertRaisesRegex(ValueError,'bodies forbidden'):self.prepare(x,'nested-raw')
  x=self.request();x['event_template']['classification_source_ref']='pretend-official'
  with self.assertRaisesRegex(ValueError,'projection failed'):self.prepare(x,'official')
  x=self.request();x['forecast_target']['observer_source_sha256']='0'*64
  with self.assertRaisesRegex(ValueError,'source differs'):self.prepare(x,'source')
 def test_ordinary_lookup_tail_zero_and_hypothesis_guard(self):
  out,_=self.prepare(self.request('ORDINARY_FINISH',n=60),'ordinary-tail')
  lookup=json.loads((out/'shared_projection.json').read_text())['lookup']
  self.assertEqual([r['points'] for r in lookup[:3]],[100,95,90])
  self.assertTrue(all(r['points']==0 for r in lookup[50:]))
  wrong=self.request('ORDINARY_FINISH');wrong['forecast_target']['target_rank_hypothesis']='STAGE_DAILY_WC_CLASSIFICATION'
  with self.assertRaisesRegex(ValueError,'projection failed'):self.prepare(wrong,'wrong-hypothesis')
 def test_manifest_is_independently_pinned_and_outputs_immutable(self):
  out,_=self.prepare(self.request(),'capture');pin=sha(out/'manifest.json');(out/'rank_payoff.csv').write_text('changed')
  with self.assertRaisesRegex(ValueError,'bytes changed'):api.verify_transport(out,pin)
  m=json.loads((out/'manifest.json').read_text());m['files']['rank_payoff.csv']=sha(out/'rank_payoff.csv');(out/'manifest.json').write_text(json.dumps(m))
  with self.assertRaisesRegex(ValueError,'manifest differs'):api.verify_transport(out,pin)
  with self.assertRaisesRegex(ValueError,'exists'):self.prepare(self.request(),'capture')
 @unittest.skipUnless(shutil.which('Rscript'),'native R supplied-control runtime required')
 def test_actual_original_sampler_control_with_supplied_scores_no_random_draws(self):
  r=subprocess.run(['Rscript',str(FIXTURES/'test_rank_observer.R'),str(OBSERVER),str(CANONICAL),str(MODEL)],text=True,capture_output=True,timeout=15)
  self.assertEqual(r.returncode,0,r.stdout+r.stderr);self.assertIn('no actual draws',r.stdout)
 @unittest.skipUnless(shutil.which('Rscript'),'native R supplied-control runtime required')
 def test_shared_API_to_R_bounded_stage_and_null_unsupported_aggregates(self):
  for kind,sex in [('STAGE_FINISH','M'),('STAGE_FINISH','L'),('ORDINARY_FINISH','M'),('TOUR_FINAL_GC','M')]:
   out,m=self.prepare(self.request(kind,sex),kind+sex)
   cmd=['Rscript',str(FIXTURES/'test_shared_projection.R'),str(OBSERVER),str(out/'actor_context.csv'),str(out/'rank_payoff.csv'),m['context_sha256'],m['canonical_model_source_sha256'],m['executed_simulator_source_sha256'],m['observer_source_sha256'],str(out/'aggregate.csv'),kind]
   r=subprocess.run(cmd,text=True,capture_output=True,timeout=10);self.assertEqual(r.returncode,0,r.stdout+r.stderr)
   self.assertLess((out/'aggregate.csv').stat().st_size,1048576)
 @unittest.skipUnless(shutil.which('Rscript'),'native R supplied-control runtime required')
 def test_normal_per_event_caller_and_paired_export_with_supplied_inputs(self):
  for sex,rescore in [('M',False),('L',False),('L',True)]:
   request=self.request('ORDINARY_FINISH',sex)
   if rescore:
    rules=json.loads((SHARED/'RULES_MAP.json').read_text())['seasons']['2025/26']
    request['event_template'].update(season='2025/26',rules_id=rules['rules_id'],rule_body_sha256=rules['body_sha256'],event_date='2024-12-15',settlement_utc='2024-12-15T14:00:00Z')
    request['forecast_target'].update(scoring_policy='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES',historical_source_season='2024/25',target_rule_reference_date='2025-11-28')
   out,m=self.prepare(request,'caller'+sex+str(rescore))
   cmd=['Rscript',str(FIXTURES/'test_point_caller.R'),str(OBSERVER),str(CANONICAL),str(MODEL),str(out/'actor_context.csv'),str(out/'rank_payoff.csv'),m['context_sha256'],m['canonical_model_source_sha256'],m['executed_simulator_source_sha256'],m['observer_source_sha256'],str(out),sex]
   r=subprocess.run(cmd,text=True,capture_output=True,timeout=15)
   self.assertEqual(r.returncode,0,r.stdout+r.stderr);self.assertIn('no actual fits/draws',r.stdout)
if __name__=='__main__':unittest.main()
