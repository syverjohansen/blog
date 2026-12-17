"""Pure dated/type WC component payoff map. No fitting/ranks/RNG/game scorer.

Default mode accepts supplied official component classifications. Explicit forecast
mode accepts only hypothetical ordinary/stage finish target ranks, without official evidence.
Sprint heat result,
pursuit elapsed-time order, Tour jersey points and seconds are not substituted.
"""
from datetime import datetime,date
WC_TYPES={'ORDINARY_FINISH','STAGE_FINISH','TOUR_FINAL_GC','SPRINT_QUALIFIER_WC','MASS_START_INTERMEDIATE_WC'}
NON_WC={'TOUR_BONUS_SECONDS':'SECONDS','TOUR_SPRINT_JERSEY':'TOUR_SPRINT_JERSEY_POINTS','TOUR_CLIMBER_JERSEY':'TOUR_CLIMBER_JERSEY_POINTS','PRIZE_MONEY':'MONEY'}
STAGES={'STAGE_SPRINT','STAGE_INTERVAL','STAGE_HEAT_MS','STAGE_PURSUIT','STAGE_FINAL_CLIMB'}
BASE={'ORDINARY_FINISH','STAGE_FINISH'}
ORDINARY_EVENTS={'ORDINARY_INTERVAL','ORDINARY_MASS_START','ORDINARY_SPRINT'}


def utc(s):
 value=datetime.fromisoformat(s.replace('Z','+00:00'))
 if value.utcoffset() is None:raise ValueError('settlement timezone required')
 return value


def mapped_component(r,registry,*,input_role='OFFICIAL_CLASSIFICATION'):
 if input_role not in {'OFFICIAL_CLASSIFICATION','FORECAST_TARGET_SCENARIO','FORECAST_TARGET_LOOKUP'}:raise ValueError('explicit input role required')
 forecast=input_role!='OFFICIAL_CLASSIFICATION'
 if forecast:
  validate_forecast_target(r,input_role)
 season=r['season']
 if season not in registry['seasons']:raise ValueError('no cross-season default')
 rules=registry['seasons'][season]
 if r['rules_id']!=rules['rules_id'] or r['rule_body_sha256']!=rules['body_sha256']:raise ValueError('dated event/rule binding required')
 day=date.fromisoformat(r['event_date']);start=int(season[:4]);rule_day=day
 if forecast:
  env=r['forecast_target'];policy=env.get('scoring_policy','DATED_EVENT_RULES')
  if policy=='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES':
   source_season=env.get('historical_source_season','')
   if len(source_season)!=7 or source_season[4]!='/' or not source_season[:4].isdigit() or not source_season[5:].isdigit():raise ValueError('explicit historical source season required')
   source_year=int(source_season[:4])
   if int(source_season[5:])!=(source_year+1)%100 or day.year not in {source_year,source_year+1}:raise ValueError('true historical event date/source season conflict')
   rule_day=date.fromisoformat(env['target_rule_reference_date'])
   if day>=rule_day:raise ValueError('historical rescore requires earlier true source event date')
  elif policy!='DATED_EVENT_RULES':raise ValueError('explicit scoring policy required')
 if rule_day.year not in {start,start+1}:raise ValueError('event/scoring reference date/target season conflict')
 utc(r['settlement_utc'])
 kind=r['component_type'];event_kind=r['event_kind']
 def result(points,state,reason,alternatives=None):
  return dict(points=points,state=state,reason=reason,alternatives=alternatives,units='OFFICIAL_WC_POINTS',
   component_type=kind,season=season,rule_body_sha256=rules['body_sha256'])
 unknown=lambda reason:result(None,'UNKNOWN',reason)
 if kind in NON_WC:
  out=result(None,'OUTSIDE_WC_TARGET','Distinct '+NON_WC[kind]+' component');out['units']=NON_WC[kind];return out
 if kind not in WC_TYPES:raise ValueError('explicit component type required')
 if not r.get('actor_id') or not r.get('event_id'):raise ValueError('stable actor/physical event IDs')
 if not forecast and not r.get('classification_source_ref'):return unknown('OFFICIAL_COMPONENT_CLASSIFICATION_SOURCE_MISSING')
 if kind=='STAGE_FINISH':
  if event_kind not in STAGES or not r.get('tour_id'):raise ValueError('stage route/series ID required')
  table=rules['stage_finish_points'];basis='OFFICIAL_STAGE_WC_CLASSIFICATION'
 elif kind=='TOUR_FINAL_GC':
  if event_kind!='TOUR_FINAL_GC' or not r.get('tour_id'):raise ValueError('final Tour GC route required')
  if r.get('is_final_settlement') is not True:raise ValueError('GC is paid only at final settlement')
  if not r.get('last_stage_settlement_utc'):return unknown('FINAL_STAGE_SETTLEMENT_BINDING_MISSING')
  if utc(r['settlement_utc'])<utc(r['last_stage_settlement_utc']):raise ValueError('GC cannot settle before final stage')
  table=rules['tour_gc_points'];basis='OFFICIAL_FINAL_TOUR_GC'
 elif kind=='ORDINARY_FINISH':
  if event_kind not in ORDINARY_EVENTS or r.get('tour_id') is not None:raise ValueError('ordinary base cannot be added to stage base')
  table=rules['ordinary_finish_points'];basis='OFFICIAL_RACE_FINAL_CLASSIFICATION'
 elif kind=='SPRINT_QUALIFIER_WC':
  if event_kind not in {'ORDINARY_SPRINT','STAGE_SPRINT'}:raise ValueError('sprint qualifier route required')
  table=rules['sprint_qualification_wc_points'];basis='OFFICIAL_SPRINT_QUALIFICATION'
 else:
  if event_kind not in STAGES|{'ORDINARY_MASS_START'}:raise ValueError('mass-start bonus route required')
  if r.get('checkpoint_units')!='WC_POINTS':return unknown('JERSEY_OR_UNKNOWN_CHECKPOINT_IS_NOT_WC_BONUS')
  if not r.get('checkpoint_id'):raise ValueError('distinct checkpoint ID required')
  if event_kind in STAGES and not r.get('tour_specific_wc_checkpoint_ref'):return unknown('TOUR_SPECIFIC_WC_CHECKPOINT_APPLICABILITY_UNBOUND')
  if type(r.get('finish_requirement_satisfied')) is not bool or not r.get('finish_status_source_ref'):return unknown('BONUS_FINISH_RETAINING_ELIGIBILITY_UNKNOWN')
  if r['finish_requirement_satisfied'] is False:return result(0,'KNOWN','WC_BONUS_REQUIRES_FINISH_NO_REALLOCATION')
  table=rules['mass_start_wc_points'];basis='OFFICIAL_WC_BONUS_CHECKPOINT'
 if forecast:
  # This is a target hypothesis, never an observed official classification.
  rank=r['rank']
  state='HYPOTHETICAL_PAYOFF';reason='SUPPLIED_FORECAST_TARGET_RANK_COMPONENT_TABLE'
 else:
  if r.get('rank_basis')!=basis:return unknown('WRONG_OR_MISSING_PHASE_RANK_BASIS')
  eligible=r.get('component_eligible')
  if type(eligible) is not bool:return unknown('COMPONENT_ELIGIBILITY_UNKNOWN')
  if not r.get('eligibility_source_ref'):return unknown('COMPONENT_ELIGIBILITY_AUTHORITY_MISSING')
  if not eligible:return result(0,'KNOWN','EXPLICIT_COMPONENT_INELIGIBILITY')
  status=r.get('classification_status')
  if status in {'DNS','DNF','DSQ'}:return result(0,'KNOWN','EXPLICIT_TERMINAL_COMPONENT_CLASSIFICATION_'+status)
  if status!='CLASSIFIED':return unknown('COMPONENT_CLASSIFICATION_STATUS_UNKNOWN')
  rank=r.get('rank')
  if type(rank) is not int or rank<1:return unknown('PUBLISHED_COMPONENT_RANK_UNKNOWN')
  state='KNOWN';reason='PUBLISHED_SHARED_RANK_COMPONENT_TABLE'
 if kind=='TOUR_FINAL_GC' and str(rank) in rules['gc_conflicts']:
  return result(None,'SOURCE_CONFLICT','ONE_DATED_GC_CELL_CONFLICT',rules['gc_conflicts'][str(rank)])
 out=result(table[rank-1] if rank<=len(table) else 0,state,reason)
 if forecast:
  out.update(input_role=input_role,official_result_claimed=False,conditioning=r['forecast_target']['conditioning'])
  if r['forecast_target'].get('scoring_policy')=='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES':out.update(scoring_policy='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES',historical_source_event_date=r['event_date'],historical_source_season=r['forecast_target']['historical_source_season'],target_rule_reference_date=r['forecast_target']['target_rule_reference_date'])
 return out



def validate_forecast_target(r,input_role):
 """Only per-race ordinary/stage-finish target conversion, no invented official evidence."""
 if r['component_type'] not in {'STAGE_FINISH','ORDINARY_FINISH'}:raise ValueError('forecast observer supports ordinary/stage finish ONLY; no GC/bonus/game inference')
 if r.get('sex') not in {'M','L'}:raise ValueError('explicit typed actor sex')
 for key in ['classification_source_ref','eligibility_source_ref','classification_status','component_eligible','rank_basis']:
  if r.get(key) is not None:raise ValueError('forecast rank cannot manufacture official classification/eligibility evidence')
 env=r.get('forecast_target',{})
 if env.get('schema_version')!='xc-stage-forecast-target/v1':raise ValueError('explicit forecast-target envelope')
 if env.get('actor_id_namespace')!='SKI_CC_LOCAL_ID':raise ValueError('explicit original local-ID namespace, no game/FIS bridge inference')
 if env.get('source_rank_kind')!='UNCHANGED_WEEKLY_RANDOM_TIE_FULLFIELD_RANK':raise ValueError('original full-rank observer only, not top-k/count reconstruction')
 target_basis='STAGE_DAILY_WC_CLASSIFICATION' if r['component_type']=='STAGE_FINISH' else 'ORDINARY_FINAL_WC_CLASSIFICATION'
 if env.get('target_rank_hypothesis')!=target_basis:raise ValueError('explicit component target interpretation hypothesis')
 if env.get('conditioning')!='CONDITIONAL_ON_SUPPLIED_SIMULATED_MODEL_FIELD':raise ValueError('no attendance/finish probability inference')
 if env.get('finish_pool_hypothesis')!='ALL_SUPPLIED_ACTORS_CLASSIFIED_FOR_TARGET_CONVERSION_ONLY':raise ValueError('explicit hypothetical full-finisher-pool target assumption')
 keys=['field_binding_ref','source_rank_observer_ref']
 if input_role=='FORECAST_TARGET_LOOKUP':
  keys+=['lookup_context_id']
  if any(env.get(k) is not None for k in ['original_scenario_set_id','original_column_id']):raise ValueError('lookup support is not an observed scenario column')
 else:keys+=['original_scenario_set_id','original_column_id','source_rng_parity_ref','rank_mutation_parity_ref']
 for key in keys:
  if not isinstance(env.get(key),str) or not env[key]:raise ValueError('forecast source/column/field/parity binding required')
 for key in ['simulator_source_sha256','observer_source_sha256']:
  value=env.get(key)
  if not isinstance(value,str) or len(value)!=64 or any(c not in '0123456789abcdef' for c in value):raise ValueError('source SHA256 required')
 if type(r.get('rank')) is not int or r['rank']<1:raise ValueError('unchanged positive model rank required')


def component_key(r):
 kind=r['component_type'];sex=r.get('sex')
 if sex not in {'M','L'}:raise ValueError('explicit actor sex required for component key')
 if kind=='TOUR_FINAL_GC':return (sex,r['actor_id'],r['tour_id'],'TOUR_FINAL_GC')
 if kind=='MASS_START_INTERMEDIATE_WC':return (sex,r['actor_id'],r['event_id'],kind,r.get('checkpoint_id'))
 return (sex,r['actor_id'],r['event_id'],kind)


def sum_supplied_scenario(records,registry,window,required_keys):
 """One supplied coherent scenario, no generating/coupling or marginal sums."""
 if len(records)>2000:raise ValueError('bounded supplied scenario')
 start=utc(window['start_utc']);end=utc(window['end_utc'])
 if start>=end:raise ValueError('fixed settlement window')
 seen=set();base=set();observed=set();unknown=[];excluded=[];subtotal=0;bindings=set()
 for r in records:
  key=component_key(r)
  if key in seen:raise ValueError('duplicate stage/bonus/GC award, including GC repeated on each stage')
  seen.add(key)
  if r['component_type'] in BASE:
   b=(r['actor_id'],r['event_id'])
   if b in base:raise ValueError('two base awards for same actor/event')
   base.add(b)
  bindings.add((r['scenario_set_id'],r['scenario_id'],r['original_joint_binding_ref']))
  result=mapped_component(r,registry)
  if not start<=utc(r['settlement_utc'])<end:excluded.append(dict(key=key,reason='OUTSIDE_SETTLEMENT_WINDOW'));continue
  if r['component_type'] not in WC_TYPES:excluded.append(dict(key=key,reason='NON_WC_UNITS'));continue
  observed.add(key)
  if result['points'] is None:unknown.append(dict(key=key,result=result))
  else:subtotal+=result['points']
 if len(bindings)>1 or any(any(v is None for v in b) for b in bindings):raise ValueError('same original supplied scenario binding required; no independent-index coupling')
 required={tuple(k) for k in required_keys}
 if observed-required:raise ValueError('unexpected WC component outside frozen target coverage')
 missing=required-observed
 return dict(schema_version='xc-supplied-stage-scenario-points/v1',known_wc_subtotal=subtotal,
  total_wc_points=subtotal if not unknown and not missing else None,unknown_components=unknown,missing_components=[list(k) for k in sorted(missing)],
  excluded=excluded,shared_scenario_binding=list(next(iter(bindings))) if bindings else None,
  original_joint_law_authenticated=False,joint_team_risk_claimed=False,generated_draws=False,
  interpretation='sum of components in one supplied scenario only; no marginal SD/quantile or independence claim')
