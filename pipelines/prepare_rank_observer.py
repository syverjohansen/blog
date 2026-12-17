"""Context-only shared payoff lookup -> bounded R-readable transport.

No raw rank/score input, model, RNG, classification evidence, q or publication.
The normal source owner independently pins this fresh transport before/after R.
"""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

FILES={'prepare_lookup_transport.py':'9ad64a3040a608181424cea68813fd1c42cb7f4d1d660534e1fbccd0c7610600',
 'stage_points.py':'56426ee9a9a861f0d3602704af83a9817711a78668a857e41331beb81341ed8a',
 'RULES_MAP.json':'d25c6842768350f6338ea88779706861645c1dc48933895749a4917e20814083'}

def sha(p):return hashlib.sha256(Path(p).read_bytes()).hexdigest()
def require(ok,message):
 if not ok:raise ValueError(message)
def body_sha(value):return hashlib.sha256(json.dumps(value,sort_keys=True,separators=(',',':'),ensure_ascii=False,allow_nan=False).encode()).hexdigest()

def verify_source(root):
 root=Path(root).resolve()
 for name,digest in FILES.items():
  p=root/name;require(p.is_file() and not p.is_symlink() and sha(p)==digest,'shared payoff source pin differs')
 return root

def prepare(*,request,request_sha256,payoff_source,simulator_source,observer_source,canonical_source,n_columns,output):
 request=Path(request);require(request.stat().st_size<=131072 and sha(request)==request_sha256,'independent context request pin differs')
 supplied=json.loads(request.read_text());require(supplied['schema_version']=='xc-stage-payoff-lookup-request/v1','context request schema')
 require(set(supplied)=={'schema_version','rules_map_sha256','typed_actor_order','event_template','forecast_target'},'context-only request fields required')
 def reject_bodies(value):
  if isinstance(value,dict):
   require(not (set(value)&{'rank','ranks','rank_rows','rank_matrix','all_sims','legacy_outputs','scenario_ids','scenario_set_id'}),'rank/score/scenario bodies forbidden')
   for item in value.values():reject_bodies(item)
  elif isinstance(value,list):
   for item in value:reject_bodies(item)
 reject_bodies(supplied)
 require(type(n_columns) is int and 1<=n_columns<=100000,'bounded original column count required')
 env=supplied['forecast_target'];require(env['simulator_source_sha256']==sha(simulator_source) and env['observer_source_sha256']==sha(observer_source),'declared executed source differs')
 source=verify_source(payoff_source)
 result=subprocess.run([sys.executable,'-B',str(source/'prepare_lookup_transport.py')],input=json.dumps(supplied,allow_nan=False).encode(),stdout=subprocess.PIPE,stderr=subprocess.PIPE,timeout=5,env={**os.environ,'PYTHONDONTWRITEBYTECODE':'1'})
 require(result.returncode==0,'shared context-only projection failed')
 require(len(result.stdout)<=262144,'shared projection byte bound')
 projected=json.loads(result.stdout);verify_source(source)
 require(projected['schema_version']=='xc-stage-payoff-lookup/v1' and projected['input_role']=='FORECAST_TARGET_LOOKUP','shared projection role/version')
 require(projected['context_sha256']==body_sha(supplied) and projected['typed_actor_order']==supplied['typed_actor_order'] and projected['event_template']==supplied['event_template'] and projected['forecast_target']==env,'context/actor echo differs')
 hand=projected['source_handshake']
 require(hand['rules_map_sha256']==FILES['RULES_MAP.json'] and hand['shared_module_sha256']==FILES['stage_points.py'] and hand['lookup_transport_sha256']==FILES['prepare_lookup_transport.py'],'shared API handshake differs')
 require(projected['official_results_claimed'] is False and projected['source_parity_authenticated'] is False and projected['complete_race_total'] is False,'unsupported authority/total claim')
 require(all(projected[k] is None for k in ['p_start','conditional_mean_points','unconditional_mean_points']),'no q/start-conditioned means in payoff projection')
 event=projected['event_template'];actors=projected['typed_actor_order'];n=len(actors)
 require(1<=n<=500 and projected['field_size']==n and [x['rank'] for x in projected['lookup']]==list(range(1,n+1)),'bounded full-field support differs')
 output=Path(output);require(not output.exists(),'first observer lookup transport exists');output.mkdir(parents=True)
 header=dict(sex=event['sex'],event_id=event['event_id'],target_rule_season=event['season'],component_type=event['component_type'],scope='SIMULATED_FULL_FINISHER_POOL',n_columns=n_columns,projection_supported=str(projected['supported']).lower(),
  source_event_day=event['event_date'],scoring_policy=env.get('scoring_policy','DATED_EVENT_RULES'),
  historical_source_season=env.get('historical_source_season',event['season']),
  target_rule_reference_date=env.get('target_rule_reference_date',''),
  field_mask_sha256=body_sha(dict(sex=event['sex'],namespace='SKI_CC_LOCAL_ID',ordered_ids=[a['actor_id'] for a in actors])),
  label_measure='historical_finish_rescored_under_target_rules' if env.get('scoring_policy')=='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES' else 'hypothetical_component_under_actual_dated_rules',
  rule_body_sha256=event['rule_body_sha256'],shared_api_source_sha256=FILES['stage_points.py'],context_sha256=projected['context_sha256'],
  canonical_model_source_sha256=sha(canonical_source),executed_simulator_source_sha256=sha(simulator_source),observer_source_sha256=sha(observer_source),
  event_column_binding_ref='event-local-order:'+projected['context_sha256']+':'+str(n_columns))
 header['target_rule_id']='::'.join([event['rules_id'],event['component_type'],header['label_measure'],header['target_rule_reference_date'] or event['event_date']])
 def csv_file(name,rows):
  with (output/name).open('w',newline='') as f:
   writer=csv.DictWriter(f,fieldnames=list(rows[0]));writer.writeheader();writer.writerows(rows)
 csv_file('actor_context.csv',[{**header,'actor_index':i+1,'actor_id':a['actor_id']} for i,a in enumerate(actors)])
 csv_file('rank_payoff.csv',[{**header,**row} for row in projected['lookup']])
 (output/'shared_projection.json').write_text(json.dumps(projected,indent=2,allow_nan=False)+'\n')
 manifest=dict(schema_version='xc-rank-observer-transport/v1',request_sha256=request_sha256,context_sha256=projected['context_sha256'],
  canonical_model_source_sha256=sha(canonical_source),executed_simulator_source_sha256=sha(simulator_source),observer_source_sha256=sha(observer_source),
  shared_files=FILES,n_columns=n_columns,scenario_handshake='event-local original column order only; not a joint Tour or RNG-state authentication',
  files={p.name:sha(p) for p in output.iterdir() if p.is_file()},rank_or_score_dump=False,stage_activation=False)
 (output/'manifest.json').write_text(json.dumps(manifest,indent=2)+'\n')
 require(sum(p.stat().st_size for p in output.iterdir())<=1048576,'bounded observer preparation output')
 return manifest

def verify_transport(root,manifest_sha256):
 root=Path(root);require(sha(root/'manifest.json')==manifest_sha256,'independent observer transport manifest differs');m=json.loads((root/'manifest.json').read_text())
 require(m['schema_version']=='xc-rank-observer-transport/v1','transport version')
 for name,digest in m['files'].items():
  require(Path(name).name==name and sha(root/name)==digest,'observer transport bytes changed')
 return m

if __name__=='__main__':
 p=argparse.ArgumentParser(description=__doc__)
 for name in ['request','payoff-source','simulator-source','observer-source','canonical-source','output']:p.add_argument('--'+name,type=Path,required=True)
 p.add_argument('--request-sha256',required=True);p.add_argument('--n-columns',type=int,required=True)
 a=p.parse_args();prepare(**{k.replace('-','_'):v for k,v in vars(a).items()})
