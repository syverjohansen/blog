"""One projected shared-function lookup per future event; NO rank input/output.

R observer can use full original rank histograms with these function-projected
points, aggregate once/actor, and retain no rank/payoff matrix or rule-table fork.
"""
from copy import deepcopy
from pathlib import Path
import hashlib,json,sys
import stage_points
ROOT=Path(__file__).resolve().parent
RULES_SHA='d25c6842768350f6338ea88779706861645c1dc48933895749a4917e20814083'
PARENT_MANIFEST='11ef5ef8a48fde2821ba4056c17396bac430c6cb2646ebf9acd773f77d75c5a7'


def digest(value):return hashlib.sha256(json.dumps(value,sort_keys=True,separators=(',',':'),ensure_ascii=False,allow_nan=False).encode()).hexdigest()


def prepare_lookup(request):
 if request['schema_version']!='xc-stage-payoff-lookup-request/v1':raise ValueError('projected lookup request version')
 if any(k in request for k in ['rank_rows','rank_matrix','all_sims','legacy_outputs']):raise ValueError('lookup transport accepts context only, never rank/score bodies')
 body=(ROOT/'RULES_MAP.json').read_bytes()
 if hashlib.sha256(body).hexdigest()!=RULES_SHA or request['rules_map_sha256']!=RULES_SHA:raise ValueError('same shared rules map required')
 registry=json.loads(body);actors=request['typed_actor_order'];event=request['event_template'];env=request['forecast_target']
 if not 1<=len(actors)<=500:raise ValueError('bounded full field metadata')
 keys=[]
 for a in actors:
  if a['sex'] not in {'M','L'} or a['sex']!=event['sex'] or not isinstance(a['actor_id'],str) or not a['actor_id']:raise ValueError('original typed per-sex actor order required')
  keys.append((a['sex'],a['actor_id']))
 if len(set(keys))!=len(keys):raise ValueError('duplicate typed actor')
 if event['season'] not in registry['seasons']:raise ValueError('dated rule season required')
 rules=registry['seasons'][event['season']]
 if event['rules_id']!=rules['rules_id'] or event['rule_body_sha256']!=rules['body_sha256']:raise ValueError('event/rules vintage handshake')
 supported=(event['component_type']=='STAGE_FINISH' and event['event_kind'] in stage_points.STAGES) or (event['component_type']=='ORDINARY_FINISH' and event['event_kind'] in stage_points.ORDINARY_EVENTS)
 lookup=[]
 for rank in range(1,len(actors)+1):
  if supported:
   record=deepcopy(event);record.update(actor_id=actors[0]['actor_id'],rank=rank,forecast_target=deepcopy(env))
   mapped=stage_points.mapped_component(record,registry,input_role='FORECAST_TARGET_LOOKUP')
   lookup.append(dict(rank=rank,points=mapped['points'],state=mapped['state']))
  else:lookup.append(dict(rank=rank,points=None,state='UNSUPPORTED_FORECAST_COMPONENT'))
 return dict(schema_version='xc-stage-payoff-lookup/v1',input_role='FORECAST_TARGET_LOOKUP',field_size=len(actors),
  typed_actor_order=deepcopy(actors),event_template=deepcopy(event),forecast_target=deepcopy(env),
  context_sha256=digest(request),lookup=lookup,supported=supported,
  source_handshake=dict(accepted_parent_manifest_sha256=PARENT_MANIFEST,rules_map_sha256=RULES_SHA,
   shared_module_sha256=hashlib.sha256((ROOT/'stage_points.py').read_bytes()).hexdigest(),
   lookup_transport_sha256=hashlib.sha256((ROOT/'prepare_lookup_transport.py').read_bytes()).hexdigest(),
   declared_simulator_source_sha256=env['simulator_source_sha256'],declared_observer_source_sha256=env['observer_source_sha256']),
  actor_id_namespace='SKI_CC_LOCAL_ID',aggregate_field='model_full_finisher_pool_component_mean',mean_basis='CONDITIONAL_ON_HYPOTHETICAL_FULL_FINISHER_POOL',
  official_results_claimed=False,source_parity_authenticated=False,complete_race_total=False,
  conditional_mean_points=None,unconditional_mean_points=None,p_start=None,GC_qualifier_bonus_game_claimed=False,
  rank_input_or_dump=False,fit_or_draw_calls=0)


if __name__=='__main__':
 try:
  raw=sys.stdin.buffer.read(131073)
  if len(raw)>131072:raise ValueError('context-only request128KiB cap')
  result=prepare_lookup(json.loads(raw));body=json.dumps(result,separators=(',',':'),allow_nan=False).encode()
  if len(body)>262144:raise ValueError('projected lookup256KiB response cap')
  sys.stdout.buffer.write(body)
 except Exception as error:
  sys.stderr.write(json.dumps({'status':'OBSERVER_LOOKUP_FAILED','error_type':type(error).__name__})+'\n');sys.exit(2)
