"""Optional normal caller adapter. No model, price/provider call, DP or publish.

Consumes the same normal run, source admission and sole normal price capture.
Existing event audit values are copied; never divide aggregate scores by q.
"""
import csv
from datetime import datetime,timezone
from decimal import Decimal
import hashlib
import io
import json
from pathlib import Path
import shutil
import os
import tempfile
from urllib.parse import urlparse,parse_qs
from pipelines.forecast_coverage import consumed_roster
from pipelines.fantasy_builder_dataset import validate_dataset

from pipelines import cross_country_weekend_race_export as export
from pipelines.cross_country_fantasy_contract import BUDGET,ATHLETES_PER_SEX,PRICE_SOURCE
from pipelines.registry_display_source import verify as verify_display
from pipelines.fantasy_builder_dataset import load_bundle,assemble

SCHEMA='nordicnumbers.normal-builder-request/v1'

def read(p):return json.loads(Path(p).read_bytes())
def write(p,obj):
 p=Path(p);p.parent.mkdir(parents=True,exist_ok=True)
 with tempfile.NamedTemporaryFile(mode='w',dir=p.parent,delete=False) as f:
  json.dump(obj,f,indent=2,sort_keys=True,allow_nan=False);f.write('\n');f.flush();os.fsync(f.fileno())
 os.replace(f.name,p)
def root(args):return getattr(args,'builder_output',None) or args.root/'delivery/builder'
def save(args,status):write(root(args)/'status.json',status);return status

def bound(parent,pin):
 p=Path(pin['path']);export.require(not p.is_absolute() and '..' not in p.parts,'unsafe builder request input')
 p=parent/p;export.require(p.is_file() and not p.is_symlink() and export.digest(p)==pin['sha256'],'builder request input differs');return p

def prepare(args,authority,plan,*,clock):
 request=getattr(args,'builder_request',None)
 if request is None:return {'state':'pending','reason':'no independently reviewed builder request; ordinary siblings unchanged'}
 try:
  export.require(export.digest(request)==args.builder_request_sha256,'independent builder request pin differs')
  b=read(request);export.require(b['schema_version']==SCHEMA and b['logical_date']==args.logical_date and b['target_scope']=='ordinary_events_only','builder request date/version/scope')
  schedule=export.rows(args.root/'runtime/weekends.csv')
  source_ids={p['source_race_id'] for p in plan}
  selected=[e for e in schedule if parse_qs(urlparse(e['Startlist']).query).get('raceid',[None])[0] in source_ids]
  if any(e.get('Stage') not in (None,'','0') or e.get('Final_Climb') not in (None,'','0') for e in selected):
   return save(args,{'state':'unsupported','reason':'stage/overall retained-award applicability not certified; no ordinary-game substitution'})
  if not plan:return save(args,{'state':'pending','reason':'no compatible independently certified physical event plan'})
  rules_path=bound(request.parent,b['rules']);rules_receipt=read(rules_path);rules=rules_receipt['rules']
  export.require(rules_receipt['schema_version']=='qualified-fantasy-individual-rules/v1' and rules_receipt['source_ref'],'normal rules receipt required')
  export.require(rules['budget_price_units']==BUDGET and all(rules['roster_by_sex'][s]=={'exact':ATHLETES_PER_SEX,'max':ATHLETES_PER_SEX} for s in ['M','L']),'rules differ from existing normal individual contract')
  deadline=datetime.fromisoformat(rules['selection_deadline_utc'].replace('Z','+00:00'))
  export.require(deadline.tzinfo and clock<deadline and rules['selection_deadline_utc']==authority['fantasy_deadline_utc'],'builder deadline late/unbound')
  native_path=bound(request.parent,b['game_schema']);native=read(native_path)
  export.require(native['schema_version']=='qualified-fantasy-catalogue-schema/v1' and native['source_url']==PRICE_SOURCE and native['game_id_field'] in {'id','game_id','athlete_id'} and native['authority_ref'],'native game schema authority required')
  authority_path=bound(request.parent,b['display_authority']);display=read(authority_path)
  meta=read(args.root/'run_metadata.json')
  if display['accepted_revision']=='normal_run_ski_commit':
   display['accepted_revision']=meta['ski_commit']  # Explicit request policy; exact code/resource pins still required.
  export.require(display['accepted_revision']==meta['ski_commit'],'display source must match the normal accepted Ski snapshot')
  display['source_root']=str(args.ski_repository.resolve());verify_display(display)
  dst=root(args);dst.mkdir(exist_ok=True)
  plan_path=dst/'plan.csv'
  with plan_path.open('w',newline='') as f:
   writer=csv.DictWriter(f,fieldnames=export.PLAN_FIELDS);writer.writeheader();writer.writerows(plan)
  prepared={'state':'prepared','request_sha256':export.digest(request),'request_path':str(request),'rules':rules,'display_authority':display,'game_id_field':native['game_id_field'],
   'prepared_inputs':{str(p):export.digest(p) for p in [request,rules_path,native_path,authority_path,args.phase_authority,args.root/'runtime/weekends.csv',args.root/'run_metadata.json',plan_path,Path(__file__)] + [Path(__file__).with_name(name) for name in ['registry_display_source.py','fantasy_builder_dataset.py','fantasy_team_builder_export.py']]},
   'masks_path':str(args.root/'reports/participation_masks.json'),'masks_sha256':export.digest(args.root/'reports/participation_masks.json'),'phase_authority':str(args.phase_authority),'phase_sha256':args.phase_authority_sha256,'events':plan,'source_basis':'normal independently validated participation; roster observation not fabricated entries'}
  write(dst/'prepared.json',prepared);return save(args,{'state':'pending','reason':'prepared; await same normal model and sole price capture','prepared':True})
 except Exception as e:return save(args,{'state':'failed','reason':str(e)})

def price_kwargs(args):
 p=root(args)/'prepared.json'
 if not p.exists():return {}
 prepared=read(p)
 for f,sha in prepared['prepared_inputs'].items():export.require(export.digest(Path(f))==sha,'prepared builder input changed')
 return dict(builder_game_id_field=prepared['game_id_field'],builder_display_authority=prepared['display_authority'])

def audit_transport(audit,plan,output,logical_date):
 """Copy source q and locations; preserve blanks; no estimate/reweight/labels."""
 export.require(Path(audit).stat().st_size<=2*1024*1024,'event audit exceeds bounded builder input size')
 rows=export.rows(audit);seen=set();out=[]
 for r in rows:
  if r['schema_version']!='nordicnumbers.xc-weekend-points-audit/v1' or r['logical_date']!=logical_date:raise ValueError('audit source version/date differs')
  selected=[p for p in plan if p['sex']==r['sex'] and str(p['race_index'])==r['race_index']]
  if not selected:continue
  p=selected[0];key=(r['sex'],r['race_index'],r['canonical_athlete_id'])
  export.require(key not in seen,'duplicate audit actor/event');seen.add(key)
  export.require(r['scoring_target']=='WC_finish_points_score' and r['race_distance']==p['distance'] and r['race_technique']==p['technique'],'audit source definition/route differs')
  q=Decimal(r['q_after_quota']);mu=r['conditional_wc_finish_points_score']
  export.require(q.is_finite() and 0<=q<=1,'audit source q invalid')
  if q>0:export.require(mu!='','positive-q producer location missing')
  if mu:export.require(Decimal(mu).is_finite() and Decimal(mu)>=0,'invalid existing source location')
  out.append(dict(sex=r['sex'],race_index=r['race_index'],source_race_id=p['source_race_id'],final_native_id=p['final_native_id'],canonical_athlete_id=r['canonical_athlete_id'],p_start=r['q_after_quota'],mean_points=mu,units='legacy_surrogate',mean_basis='CONDITIONAL_ON_START',mean_definition='production_distribution_location_before_draw_clamp'))
 export.require(out and {(r['sex'],r['race_index']) for r in out}=={(p['sex'],str(p['race_index'])) for p in plan},'audit missing planned physical event')
 with Path(output).open('w',newline='') as f:
  writer=csv.DictWriter(f,fieldnames=list(out[0]));writer.writeheader();writer.writerows(out)
 return len(out)

def finish(args,price_report,*,clock):
 p=root(args)/'prepared.json'
 if not p.exists():return read(root(args)/'status.json') if (root(args)/'status.json').exists() else {'state':'pending','reason':'builder request not configured'}
 sealed_dataset=root(args)/'fantasy_team_builder.json'
 if sealed_dataset.exists():
  try:
   status=read(root(args)/'status.json');price_kwargs(args)
   export.require(status['state']=='ready' and export.digest(sealed_dataset)==status['sha256'],'sealed builder dataset changed')
   return status  # Read-only reuse; never reissue generation time or replace first output.
  except Exception as e:return {'state':'failed','reason':str(e),'sealed_output_preserved':True}
 try:
  prepared=read(p);price_kwargs(args)
  deadline=datetime.fromisoformat(prepared['rules']['selection_deadline_utc'].replace('Z','+00:00'))
  export.require(clock<deadline,'builder selection deadline passed')
  pool_path=args.root/'fantasy/fantasy_builder_pool.json'
  if not pool_path.exists():return save(args,{'state':'failed' if price_report.get('builder_pool',{}).get('status')=='failed_nonblocking' else 'pending','reason':price_report.get('builder_pool',{}).get('reason','normal price admission produced no complete pool')})
  export.require(export.digest(pool_path)==price_report['outputs'][pool_path.name]['sha256'],'normal admitted pool pin differs')
  pool=read(pool_path);meta=read(args.root/'run_metadata.json');dst=root(args);day=args.logical_date.replace('-','')
  issued=datetime.fromisoformat(meta['started_at'].replace('Z','+00:00'));priced=datetime.fromisoformat(pool['price_source']['retrieved_at'].replace('Z','+00:00'))
  export.require(issued.tzinfo and priced.tzinfo and issued<=clock and priced<=clock,'future/undated runtime or price receipt')
  audit=args.root/f'predictions/{day}/weekend_points_audit.csv'
  if not audit.exists():return save(args,{'state':'pending','reason':'normal event audit missing; aggregate workbook cannot supply per-event conditional locations; do not refit'})
  audit_transport(audit,prepared['events'],dst/'means.csv',args.logical_date)
  inputs={}
  originals={'plan':dst/'plan.csv','schedule':args.root/'runtime/weekends.csv','projections':dst/'means.csv','producer':Path(__file__),
   'weekly_model':args.blog_root/'content/post/cross-country/drafts/weekly-picks-simulation.R','phase':args.phase_authority,'audit':audit,'model_receipt':args.root/'run_metadata.json','price_receipt':args.root/'reports/fantasy_price_report.json'}
  for key,source in originals.items():
   target=dst/('input-'+key+source.suffix)
   export.require(sum(p.stat().st_size for p in dst.rglob('*') if p.is_file())+source.stat().st_size<=4*1024*1024,'builder retained-output budget exceeded')
   shutil.copyfile(source,target);inputs[key]={'path':target.name,'sha256':export.digest(target)}
  phase=read(args.phase_authority)
  for source in phase['sources']:
   rel=Path(source['file']);export.require(not rel.is_absolute() and '..' not in rel.parts,'unsafe phase evidence')
   target=dst/rel;target.parent.mkdir(parents=True,exist_ok=True)
   export.require(sum(p.stat().st_size for p in dst.rglob('*') if p.is_file())+(args.phase_authority.parent/rel).stat().st_size<=4*1024*1024,'builder phase evidence budget exceeded')
   shutil.copyfile(args.phase_authority.parent/rel,target)
  masks=read(Path(prepared['masks_path']));export.require(export.digest(Path(prepared['masks_path']))==prepared['masks_sha256'],'consumed source masks changed')
  events=[];observations={}
  for e in prepared['events']:
   fmt=('Sprint ' if e['distance']=='Sprint' else 'Distance ')+e['technique']
   members=[dict(id=a['canonical_athlete_id'],**m) for a in masks['athletes'] if a['sex']==e['sex'] for m in a['events'] if m['race_id']==e['source_race_id']]
   observation=consumed_roster(members);observations[e['final_native_id']]=observation
   events.append(dict(event_id=f"CC:{e['sex']}:{e['race_date']}:{e['final_native_id']}",native_id=e['final_native_id'],race_index=int(e['race_index']),format=fmt,eligible_sexes=[e['sex']],eligibility_authority_ref=inputs['phase']['sha256'],eligibility_mapping_version=phase['schema_version'],
    startlist=dict(state={'present':'confirmed','partial':'partial','missing':'missing'}[observation['list_state']],authority_ref=prepared['masks_sha256'],asof=meta['started_at'],refresh_after=None)))
  bundle={'schema_version':'normal-weekend-builder-projections/v1','logical_date':args.logical_date,'dataset_id':f"normal-{args.logical_date}-{pool['price_source']['sha256'][:12]}",'generated_at':clock.isoformat(),'units':'legacy_surrogate',
   'model':dict(version='normal-weekly-distribution-location/v1',source_sha256=inputs['weekly_model']['sha256'],forecast_asof=meta['started_at'],supported_formats=sorted({e['format'] for e in events})),
   'rules':prepared['rules'],'price_snapshot':dict(version=pool['price_source']['sha256'],asof=pool['price_source']['retrieved_at'],authority_ref=PRICE_SOURCE),'prediction_input':pool['prediction_source'],'events':events,'inputs':inputs}
  write(dst/'bundle.json',bundle);bound_bundle,rows=load_bundle(dst/'bundle.json',export.digest(dst/'bundle.json'));dataset=assemble(pool,bound_bundle,rows)
  for actor in dataset['athletes']:
   if actor['local_id'] is None:continue
   for projection in actor['projections']:
    if projection['applicability']!='applicable':continue
    event=next(e for e in prepared['events'] if f"CC:{e['sex']}:{e['race_date']}:{e['final_native_id']}"==projection['event_id'])
    known=[m for a in masks['athletes'] if a['sex']==actor['sex'] and a['canonical_athlete_id']==actor['local_id'] for m in a['events'] if m['race_id']==event['source_race_id'] and (m['official'] or m['announced'])]
    if known:
     export.require(len(known)==1 and projection['p_start']==known[0]['probability'],'known source participation changed')
     projection['participation_state']='confirmed_starter' if known[0]['probability']==1 else 'confirmed_dns'
  validate_dataset(dataset)
  output=dst/'fantasy_team_builder.json';export.require(not output.exists(),'first builder dataset already retained; no overwrite')
  export.require(sum(p.stat().st_size for p in dst.rglob('*') if p.is_file())+len((json.dumps(dataset,indent=2,sort_keys=True,allow_nan=False)+'\n').encode())<=4*1024*1024-4096,'builder dataset budget exceeded')
  write(output,dataset)
  return save(args,{'state':'ready','logical_date':args.logical_date,'dataset':str(output),'sha256':export.digest(output),'actors':len(dataset['athletes']),'events':len(events),'units':'legacy_surrogate','generated_at':clock.isoformat(),'selection_deadline_utc':prepared['rules']['selection_deadline_utc'],
   'publication':'local candidate only; no remote post activation','source_basis':prepared['source_basis'],'roster_observations':observations,'event_scope':'admitted compatible physical events, not all formats/weekend overall','audit_sha256':export.digest(audit)})
 except Exception as e:return save(args,{'state':'failed','reason':str(e)})
