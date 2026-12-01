"""Separate retrospective observed-field DEVELOPMENT diagnostic, never production."""
import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import re
import resource
import signal
import subprocess
import sys
import time
from datetime import date
from itertools import groupby

ROOT = Path(__file__).resolve().parents[1]
SOURCE = ROOT / 'content/post/cross-country/drafts/race-picks-simulation.R'
PARAMS = ROOT / 'content/post/shared/sport_params.R'
R_ADAPTER = ROOT / 'pipelines/historical_xc_benchmark.R'
CHANNELS = ['Pelo','Distance_Pelo','Distance_C_Pelo','Distance_F_Pelo','Sprint_Pelo','Sprint_C_Pelo','Sprint_F_Pelo','Classic_Pelo','Freestyle_Pelo']
EVENT_KEYS = ['Date','Season','Race','City','Country','Event','Sex','Distance','Technique','MS']

def canonical(value):return json.dumps(value,sort_keys=True,separators=(',',':'),allow_nan=False).encode()
def digest(path):return hashlib.sha256(Path(path).read_bytes()).hexdigest()
def write(path,value):Path(path).write_bytes(canonical(value))
def row_route(row):return row['Distance']not in ['Sprint','0','Rel','Ts']and row['Technique']=='F'and row['MS']=='0'
def period(race,maximum):return max(1,math.ceil(maximum/5))if maximum<=25 else math.ceil(race/(maximum/5))
def number(value):
 try:
  x=float(value)
  return x if math.isfinite(x)else None
 except (ValueError,TypeError):return None

def categories(row):
 distance=row['Distance']!='Sprint';technique=row['Technique']
 if distance:return ['distance_all']+(['distance_'+technique]if technique in ['C','F']else [])
 return ['sprint_'+technique]if technique in ['C','F']else []
def lookup_category(row):
 if row['Distance']=='Sprint':return 'sprint_'+row['Technique']if row['Technique']in ['C','F']else None
 return 'distance_'+row['Technique']if row['Technique']in ['C','F']else 'distance_all'

def strict_lag(rows, decay):
 """Exact exponential point mean of strictly earlier dates, updated after each date batch."""
 states={};out={};ordered=sorted(rows,key=lambda r:(r['ID'],r['Date'],r['_source_line']))
 for athlete,person_iter in groupby(ordered,key=lambda r:r['ID']):
  person=list(person_iter)
  for day,batch_iter in groupby(person,key=lambda r:r['Date']):
   batch=list(batch_iter);ordinal=date.fromisoformat(day).toordinal()
   for r in batch:
    state=states.get((athlete,lookup_category(r)));out[r['_source_line']]=state[0]/state[1]if state else 0.0
   for r in batch:
    for category in categories(r):
     key=(athlete,category);old=states.get(key);factor=math.exp(-decay*(ordinal-old[2]))if old else 0
     states[key]=((old[0]*factor if old else 0)+r['points'],(old[1]*factor if old else 0)+1,ordinal)
 return out

def prepare(manifest,history,elevation,output):
 if manifest.get('schema_id')!='nordicnumbers.historical-development/v1'or manifest.get('diagnostic_only')is not True or manifest['role']!='development_smoke_not_final':raise ValueError('Separate development protocol required')
 if manifest['arms']!=['current_extra_mean','no_extra_mean']or manifest['rating_policy']!='supplied_historical_ratings_uncertified':raise ValueError('Structural scope changed')
 for path,key in [(SOURCE,'source_sha256'),(PARAMS,'parameters_sha256'),(history,'history_sha256')]:
  if digest(path)!=manifest[key]:raise ValueError('Pinned source/data mismatch')
 event=manifest['event'];cutoff=event['Date']
 if cutoff>=manifest['reserved_later_window']['start']or not row_route(event):raise ValueError('Heldout scope/window mismatch')
 if event!={'Date':'2025-12-07','Season':'2026','Race':'6','City':'Trondheim','Country':'Norway','Event':'World Cup','Sex':'M','Distance':'10','Technique':'F','MS':'0'}:raise ValueError('One declared development event only')
 points_text=re.search(r'wc_points\s*<-\s*c\(([^)]+)\)',SOURCE.read_text()).group(1);point_values=[float(x.strip())for x in points_text.split(',')]
 prefix=[];labels=[]
 with Path(history).open()as f:
  for line,row in enumerate(csv.DictReader(f),start=2):
   # Access future rows only to compare dates, never use their labels/features/season maxima.
   if row['Date']==cutoff and all(row[k]==event[k]for k in EVENT_KEYS):
    place=number(row['Place'])
    if place is None or place<1 or place!=int(place):raise ValueError('Unknown observed-field result status; do not invent a classification')
    labels.append({'athlete_id':row['ID'],'place':int(place),'status':'recorded_classified'})
   if row['Date']>=cutoff:continue
   if row['Place']=='0'or row['Distance']=='0':continue
   selected={k:row[k]for k in ['ID','Date','Season','Race','City','Country','Distance','Technique','MS','Place']+CHANNELS}
   place=number(row['Place']);selected['points']=point_values[int(place)-1]if place is not None and place>=1 and place==int(place)and place<=len(point_values)else 0.0
   selected['_source_line']=line;prefix.append(selected)
 ids=[r['athlete_id']for r in labels]
 if len(ids)!=manifest['expected_observed_field']or len(set(ids))!=len(ids):raise ValueError('Observed field mismatch or duplicate')
 if sum(r['place']==1 for r in labels)!=1 or sum(r['place']<=3 for r in labels)!=3:raise ValueError('Ambiguous winner/podium labels')
 # Literal current sport default used only for historical lag preparation; no parameter search.
 parameter_text=PARAMS.read_text();match=re.search(r'cross-country.*?decay_lambda\s*=\s*([0-9.]+)',parameter_text,re.S)
 if match is None:raise ValueError('Cannot identify pinned preprocessing decay')
 decay=float(match.group(1));lags=strict_lag(prefix,decay)
 floor=max(int(r['Season'])for r in prefix)-10;prefix=[r for r in prefix if int(r['Season'])>=floor]
 maxima={};ratings={}
 with Path(elevation).open()as f:elevations={(r['City'],r['Country']):number(r['Elevation'])for r in csv.DictReader(f)}
 for r in prefix:
  maxima[r['Season']]=max(maxima.get(r['Season'],0),int(r['Race']))
  for channel in CHANNELS:
   value=number(r[channel]);key=(r['Season'],r['Race'],channel)
   if value is not None:ratings[key]=max(ratings.get(key,-math.inf),value)
 prepared=[]
 for r in prefix:
  item={k:r[k]for k in ['ID','Date','Season','Race','City','Distance','Technique','MS','Place']};item['points']=r['points'];item['prev_points_weighted']=lags[r['_source_line']]
  for channel in CHANNELS:
   value=number(r[channel]);maximum=ratings.get((r['Season'],r['Race'],channel));item[channel+'_pct']=value/maximum if value is not None and maximum else None
  item['Period']=period(int(r['Race']),maxima[r['Season']]);height=elevations.get((r['City'],r['Country']));item['AltitudeCategory']=int(height>=1300)if height is not None else 0
  prepared.append(item)
 elevation_value=elevations.get((event['City'],event['Country']))
 if elevation_value is None:raise ValueError('Missing event elevation metadata')
 info={'event_date':cutoff,'event_key':event,'athlete_ids':ids,'elevation':elevation_value,'period':period(int(event['Race']),maxima[event['Season']]),'manifest':manifest,
       'prefix_max_date':max(r['Date']for r in prepared),'prefix_rows':len(prepared),'training_route_rows':sum(row_route(r)for r in prepared),'history_hash':digest(history),'elevation_hash':digest(elevation),'source_hash':digest(SOURCE),'parameter_hash':digest(PARAMS),'runner_hash':digest(Path(__file__)),'adapter_hash':digest(R_ADAPTER),'preparation_decay_lambda':decay,
       'temporal_assertions':{'all_predictor_history_dates_strictly_before_event':all(r['Date']<cutoff for r in prepared),'no_heldout_outcomes_in_R_request':True,'lag_excludes_same_date':True,'no_post_Elo_columns':not any(k.endswith('_Elo')or k=='Elo'for k in prepared[0]),'reserved_window_not_used':True},
       'limitations':['Observed classified result field only, not an official startlist or participation/DNS evaluation','Supplied historical ratings/K uncertified; fixed current parameters generated2026-03-20 postdate development event and may include later tuning information; no parameter chronology claim','Retrospective source/elevation vintage, no independently trusted pre-race timing','Causal date-prefix reconstruction of lag/period/normalization differs original supplied production replay']}
 if not all(info['temporal_assertions'].values()):raise ValueError('Temporal assertions failed')
 out=Path(output);out.mkdir(mode=0o700,parents=False,exist_ok=False)
 with(out/'history.csv').open('w')as f:
  writer=csv.DictWriter(f,fieldnames=list(prepared[0]));writer.writeheader();writer.writerows(prepared)
 write(out/'labels.json',labels);write(out/'cohort.json',{'athlete_ids':ids,'scope':'all_observed_classified_result_rows_only'})
 request={k:v for k,v in info.items()if k not in ['limitations','temporal_assertions']};request.update({'production_source':str(SOURCE),'parameter_source':str(PARAMS),'history_csv':str(out.resolve()/'history.csv'),'model_output':str(out.resolve()/'fit.rds'),'seed':manifest['seed'],'n_simulations':manifest['n_simulations']})
 write(out/'request.json',request);info['prepared_history_sha256']=digest(out/'history.csv');info['request_sha256']=digest(out/'request.json');info['labels_sha256']=digest(out/'labels.json');write(out/'dry-run.json',info)
 for p in out.iterdir():p.chmod(0o600)
 return info

def limit_cpu():
 resource.setrlimit(resource.RLIMIT_CPU,(1200,1200))

def process_tree_rss(pid):
 text=subprocess.check_output(['ps','-axo','pid=,ppid=,pgid=,rss='],text=True,timeout=5)
 rows=[tuple(map(int,line.split()))for line in text.splitlines()if line.strip()]
 members={pid};changed=True
 while changed:
  before=len(members);members.update(p for p,parent,group,rss in rows if parent in members or group==pid);changed=len(members)>before
 return sum(rss*1024 for p,parent,group,rss in rows if p in members)

def run_guarded(command,log,env=None,wall_seconds=1200,memory_bytes=4*1024**3):
 # CPU support is probed using a tiny no-R process; wall and RSS guards always apply.
 cpu=subprocess.run([sys.executable,'-c','import resource;resource.setrlimit(resource.RLIMIT_CPU,(1200,1200))'],stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,timeout=5).returncode==0
 child=subprocess.Popen(command,stdout=log,stderr=subprocess.STDOUT,env=env,start_new_session=True,preexec_fn=limit_cpu if cpu else None)
 start=time.monotonic();peak=0;reason=None
 try:
  while child.poll()is None:
   if time.monotonic()-start>wall_seconds:reason='parent_wall_timeout';break
   rss=process_tree_rss(child.pid);peak=max(peak,rss)
   if rss>=memory_bytes:reason='monitored_process_tree_RSS_exceeded';break
   time.sleep(.1)
  if reason is not None:os.killpg(child.pid,signal.SIGKILL)
  code=child.wait(timeout=5)
 except BaseException:
  try:os.killpg(child.pid,signal.SIGKILL)
  except ProcessLookupError:pass
  child.wait(timeout=5);raise
 return {'returncode':code,'termination_reason':reason,'peak_monitored_tree_RSS_bytes':peak,'memory_guard':'process_tree_RSS_monitor_NOT_address_space_hard_limit','memory_threshold_bytes':memory_bytes,'wall_timeout_seconds':wall_seconds,'cpu_limit_seconds':1200 if cpu else None,'poll_interval_seconds':.1}

def execute(work):
 work=Path(work);dry=json.loads((work/'dry-run.json').read_text());request=json.loads((work/'request.json').read_text())
 if not all(dry['temporal_assertions'].values())or digest(work/'history.csv')!=dry['prepared_history_sha256']or digest(work/'request.json')!=dry['request_sha256']or digest(work/'labels.json')!=dry['labels_sha256']:raise ValueError('Prepared receipt mismatch')
 if digest(SOURCE)!=dry['source_hash']or digest(PARAMS)!=dry['parameter_hash']or digest(Path(__file__))!=dry['runner_hash']or digest(R_ADAPTER)!=dry['adapter_hash']:raise ValueError('Production source changed')
 # One-shot reservation precedes any actual fit; retry requires a new explicit authorization.
 fd=os.open(work/'execution-reserved',os.O_CREAT|os.O_EXCL|os.O_WRONLY,0o600);os.close(fd)
 env={**os.environ,**{k:'1'for k in ['OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS','NUMEXPR_NUM_THREADS']}}
 started=time.monotonic();write(work/'attempt-ledger.json',{'role':'development_smoke','status':'started','fit_authorizations':1,'arms':['current_extra_mean','no_extra_mean']})
 with(work/'R-private.log').open('w')as log:
  guard=run_guarded(['Rscript','--vanilla',str(R_ADAPTER),str(work/'request.json'),str(work/'R-output.json')],log,env=env)
 write(work/'resource-receipt.json',guard)
 if guard['returncode']:
  write(work/'attempt-ledger.json',{'role':'development_smoke','status':'failed','returncode':guard['returncode'],'retry_authorized':False});raise RuntimeError('Diagnostic R failed; private log retained, no retry authorized')
 output=json.loads((work/'R-output.json').read_text());labels=json.loads((work/'labels.json').read_text());metrics=score(output,labels)
 result={'schema_id':'nordicnumbers.historical-development-result/v1','diagnostic_only':True,'event_date':request['event_date'],'event_key':request['event_key'],'field_scope':'conditional_on_111_recorded_classified_outcomes_not_participation','n_events':1,'n_entries':len(labels),'seed':request['seed'],'n_simulations':request['n_simulations'],'fit_count':1,'wall_seconds':time.monotonic()-started,'resource_guard':guard,'source_sha256':dry['source_hash'],'parameter_sha256':dry['parameter_hash'],'prepared_history_sha256':dry['prepared_history_sha256'],'private_fit_sha256':digest(work/'fit.rds'),'metrics':metrics,'parity':output['parity'],'coverage':{k:v for k,v in output['coverage'].items()if not k.endswith('_ids')},'fit_summary':output['fit_summary'],'limitations':dry['limitations'],'adoption':'not_evaluated_one_development_event_only','real_backend_enabled':False}
 write(work/'result.json',result);write(work/'attempt-ledger.json',{'role':'development_smoke','status':'completed','fit_count':1,'arms':['current_extra_mean','no_extra_mean'],'adoption':False});return result

def score(output,labels):
 truth={r['athlete_id']:r['place']for r in labels};answer={}
 for arm in ['current_extra_mean','no_extra_mean']:
  rows=output['arms'][arm]['counts'];ids=[str(r['athlete_id'])for r in rows]
  if len(ids)!=len(truth)or len(set(ids))!=len(truth)or set(ids)!=set(truth):raise ValueError('Scoring field changed')
  N=output['n_simulations'];values={}
  if type(N)is not int or N<1 or any(r['top_1']>r['top_3']for r in rows):raise ValueError('Bad denominator/nesting')
  for k,name in [(1,'win'),(3,'podium')]:
   probs=[r['top_'+str(k)]/N for r in rows];ys=[int(truth[str(r['athlete_id'])]<=k)for r in rows]
   if sum(r['top_'+str(k)]for r in rows)!=N*k or any(p<0 or p>1 for p in probs):raise ValueError('Incoherent rank counts')
   eps=1e-7;values[name+'_brier_entry_mean']=sum((p-y)**2 for p,y in zip(probs,ys))/len(ys);values[name+'_binary_log_loss_entry_mean']=sum(-y*math.log(max(eps,min(1-eps,p)))-(1-y)*math.log(max(eps,min(1-eps,1-p)))for p,y in zip(probs,ys))/len(ys)
   bins={}
   for p,y in zip(probs,ys):bins.setdefault(min(9,int(p*10)),[]).append((p,y))
   values[name+'_ece_10_fixed_bins']=sum(abs(sum(p-y for p,y in b))/len(ys)for b in bins.values())
  means={str(d['athlete_id']):d['mean']for d in output['arms'][arm]['distributions']};pairs=[];keys=list(truth)
  for i,a in enumerate(keys):
   for b in keys[i+1:]:
    if truth[a]==truth[b]:continue
    delta=(means[a]-means[b])*(truth[b]-truth[a]);pairs.append(1 if delta>0 else .5 if delta==0 else 0)
  values['classified_pair_rank_accuracy']=sum(pairs)/len(pairs);answer[arm]=values
 answer['difference_no_extra_minus_current']={k:answer['no_extra_mean'][k]-answer['current_extra_mean'][k]for k in answer['current_extra_mean']}
 return answer


def study_seed(proposal,event_date,phase,athlete_id=None):
 if phase not in ['fit','fill','simulation']:raise ValueError('Unknown RNG phase')
 identity=''if athlete_id is None else str(athlete_id)
 text=f"{proposal['seed']}|{event_date}|{phase}|{identity}"
 return int(hashlib.sha256(text.encode()).hexdigest()[:8],16)%(2**31-1)


def study_candidates(proposal):
 """Four predeclared structural settings; never read post-event tuned parameter values."""
 if proposal.get('phase')!='development_pilot_only_not_accuracy_or_adoption_study'or proposal.get('arms')!=['current_extra_mean','no_extra_mean']:raise ValueError('Pilot/two-arm scope changed')
 expected_objective={'primary':'equal_event_mean_podium_Brier_entry_mean','tie_break':['equal_event_mean_win_Brier_entry_mean','candidate_id'],'method':'baseline_gated_only_cached_training_fit','approval':'pending'}
 if proposal.get('selection_objective')!=expected_objective:raise ValueError('Frozen selection objective changed')
 spec=proposal['distribution_candidates'];fixed=spec['shared_structural_settings']
 if spec['history_lengths']!=[10,24]or spec['half_lives_days']!=[180,730]:raise ValueError('Unreviewed candidate grid')
 if fixed!={'gam_fill_weight_factor':1.0,'sd_scale_factor':1.0,'sd_min':5.0,'sd_max':100.0}:raise ValueError('Structural settings changed')
 return [{'candidate_id':f'H{H}_half{half}', 'n_history_required':H,'decay_lambda':math.log(2)/half,'history_half_life_days':half,**fixed}for H in spec['history_lengths']for half in spec['half_lives_days']]


def learn_preparation_decay(rows,proposal):
 """Training-only one-step POINT squared loss, not downstream probability loss.

 Pure helper tested on synthetic rows; study-plan never calls it on real data.
 """
 policy=proposal['preparation_decay'];cutoff=policy['fit_before']
 if any(r['Date']>=cutoff for r in rows):raise ValueError('Preparation setting sees selection/future labels')
 targets=[r for r in rows if row_route(r)and r['Date']>=policy['loss_window_start']]
 if not targets:raise ValueError('No training point-loss observations')
 losses=[]
 for half in policy['half_life_days_grid']:
  lags=strict_lag(rows,math.log(2)/half)
  losses.append({'half_life_days':half,'training_point_MSE':math.fsum((r['points']-lags[r['_source_line']])**2 for r in targets)/len(targets)})
 selected=min(losses,key=lambda x:(x['training_point_MSE'],x['half_life_days']))
 return {'schema_id':'nordicnumbers.training-preparation-setting/v1','label_max_date':max(r['Date']for r in rows),'label_cutoff_exclusive':cutoff,'half_life_days':selected['half_life_days'],'decay_lambda':math.log(2)/selected['half_life_days'],'losses':losses,'rows_scored':len(targets),'training_rows_sha256':hashlib.sha256(canonical(rows)).hexdigest(),'objective':'training_point_MSE_not_probability_loss','execution_authority':False}


def select_study_candidate(metrics,proposal,metadata):
 """Select on ALL six earlier events only; no missing-cell/intersection tuning."""
 candidates=study_candidates(proposal);ids={c['candidate_id']for c in candidates}
 if metadata['proposal_sha256']!=hashlib.sha256(canonical(proposal)).hexdigest():raise ValueError('Frozen plan mismatch')
 frozen_cohorts={e['event_key']['Date']:e['cohort_sha256']for e in metadata['events']}
 events={e['event_key']['Date']:e for e in proposal['events']if e['role']=='settings_selection'}
 expected={(day,c)for day in events for c in ids};seen=set();by_candidate={c:[]for c in ids};by_event={}
 for m in metrics:
  key=(m['event_date'],m['candidate_id'])
  if key not in expected or key in seen or m['role']!='settings_selection':raise ValueError('Selection/evaluation role, grid or duplicate cell violation')
  if m['training_label_max_date']>=m['event_date']or m['event_date']>=proposal['selection_freeze_exclusive']:raise ValueError('Selection label cutoff violation')
  if m['n_entries']!=events[m['event_date']]['expected_observed_entries']or m['forecasted_entries']!=m['n_entries']:raise ValueError('Selection field incomplete')
  if not re.fullmatch(r'[0-9a-f]{64}',m['cohort_sha256'])or not re.fullmatch(r'[0-9a-f]{64}',m['fit_sha256']):raise ValueError('Cohort/fit receipt hash required')
  if m['cohort_sha256']!=frozen_cohorts[m['event_date']]:raise ValueError('Changed frozen observed field')
  pair=(m['cohort_sha256'],m['fit_sha256'])
  if m['event_date']in by_event and by_event[m['event_date']]!=pair:raise ValueError('Changed cohort or fit across settings')
  by_event[m['event_date']]=pair
  for name in ['podium_brier_entry_mean','win_brier_entry_mean']:
   if type(m[name])not in (int,float)or not math.isfinite(m[name])or not 0<=m[name]<=1:raise ValueError('Invalid selection proper loss')
  seen.add(key);by_candidate[m['candidate_id']].append(m)
 if seen!=expected:raise ValueError('Incomplete selection attempt ledger')
 scores=[{'candidate_id':c,'podium':math.fsum(x['podium_brier_entry_mean']for x in rows)/len(rows),'win':math.fsum(x['win_brier_entry_mean']for x in rows)/len(rows)}for c,rows in by_candidate.items()]
 best=min(scores,key=lambda x:(x['podium'],x['win'],x['candidate_id']))
 return {'schema_id':'nordicnumbers.training-only-distribution-setting/v1','selected_candidate_id':best['candidate_id'],'settings':next(c for c in candidates if c['candidate_id']==best['candidate_id']),'selection_event_dates':sorted(events),'label_max_date':max(events),'label_cutoff_exclusive':proposal['selection_freeze_exclusive'],'selection_objective':'equal_event_podium_Brier_entry_mean_then_win_then_ID','scores':scores,'execution_authority':False}


def validate_study_settings_for_event(receipt,event_date,proposal,preparation_receipt):
 expected=sorted(e['event_key']['Date']for e in proposal['events']if e['role']=='settings_selection')
 if receipt['label_cutoff_exclusive']!=proposal['selection_freeze_exclusive']or receipt['selection_event_dates']!=expected or receipt['label_max_date']!=max(expected)or receipt['label_max_date']>=receipt['label_cutoff_exclusive']or receipt['label_cutoff_exclusive']>=event_date:raise ValueError('Learned settings cross future/evaluation boundary')
 allowed={c['candidate_id']:c for c in study_candidates(proposal)}
 if receipt['selected_candidate_id']not in allowed or receipt['settings']!=allowed[receipt['selected_candidate_id']]:raise ValueError('Unregistered learned configuration')
 policy=proposal['preparation_decay'];prep=preparation_receipt
 if prep['label_cutoff_exclusive']!=policy['fit_before']or prep['label_max_date']>=policy['fit_before']or prep['half_life_days']not in policy['half_life_days_grid']or prep['decay_lambda']!=math.log(2)/prep['half_life_days']:raise ValueError('Preparation setting sees future labels or unregistered decay')
 return {**receipt['settings'],'preparation_decay_lambda':prep['decay_lambda']}


def materialize_study_plan(proposal,history,output):
 """Real metadata only: no parameter learning, target scoring, R process or draws."""
 if proposal.get('schema_id')!='nordicnumbers.historical-study-proposal/v1'or proposal.get('execution_authorized')is not False or proposal.get('approval_status')!='pending_root_and_E':raise ValueError('No study execution authority')
 if digest(history)!=proposal['history_sha256']or digest(SOURCE)!=proposal['source_sha256']:raise ValueError('Study source/vintage mismatch')
 events=proposal['events'];selection=[e for e in events if e['role']=='settings_selection'];development=[e for e in events if e['role']=='rolling_development']
 if len(selection)!=6 or len(development)!=6 or len({e['event_key']['Date']for e in events})!=12:raise ValueError('Frozen 6+6 date set required')
 for e in events:
  event=e['event_key'];label=date.fromisoformat(event['Date']).strftime('%d.%m.%Y')+" - Men's "+event['Distance']+'km Interval Start Free | WC'
  if not row_route(event)or event['Sex']!='M'or event['Event']!='World Cup'or event['Distance']not in ['10','15','20']or e['official_label']!=label:raise ValueError('Official nonpursuit interval format mismatch')
 cutoff=proposal['reserved_later_window']['start']
 if max(e['event_key']['Date']for e in selection)>=proposal['selection_freeze_exclusive']or proposal['selection_freeze_exclusive']>=min(e['event_key']['Date']for e in development)or max(e['event_key']['Date']for e in development)>=cutoff:raise ValueError('Chronological split violation')
 if proposal['preparation_decay']['fit_before']!=min(e['event_key']['Date']for e in selection):raise ValueError('Preparation fit crosses selection period')
 records=[];fields={e['event_key']['Date']:[]for e in events};unknown={d:0 for d in fields};inventory={}
 with Path(history).open()as f:
  for line,row in enumerate(csv.DictReader(f),2):
   # Reserved/future labels and predictors are never accessed by this planner.
   if row['Date']>=cutoff:continue
   if row_route(row)and row['Event']=='World Cup'and row['Sex']=='M':
    key=tuple(row[k]for k in EVENT_KEYS);item=inventory.setdefault(key,{'ids':set(),'rows':0,'unknown_status':0})
    item['ids'].add(row['ID']);item['rows']+=1;item['unknown_status']+=not(row['Place'].isdigit()and int(row['Place'])>0)
   if row['Date']in fields:
    e=next(e for e in events if e['event_key']['Date']==row['Date'])
    if all(row[k]==e['event_key'][k]for k in EVENT_KEYS):
     if not row['Place'].isdigit()or int(row['Place'])<1:unknown[row['Date']]+=1
     fields[row['Date']].append((line,row['ID']))
   if row['Place']=='0'or row['Distance']=='0':continue
   records.append({'line':line,'ID':row['ID'],'Date':row['Date'],'Season':int(row['Season']),'route':row_route(row)})
 materialized=[]
 for e in events:
  day=e['event_key']['Date'];field=fields[day];ids=[x[1]for x in field]
  if len(field)!=e['expected_observed_entries']or len(set(ids))!=len(ids)or unknown[day]:raise ValueError('Observed field data quality mismatch')
  prior=[r for r in records if r['Date']<day];floor=max(r['Season']for r in prior)-10;window=[r for r in prior if r['Season']>=floor]
  materialized.append({**e,'event_id':'fis:CC:'+e['source_event_id']+':individual-overall','cohort_sha256':hashlib.sha256(canonical(ids)).hexdigest(),'source_row_identity_sha256':hashlib.sha256(canonical(field)).hexdigest(),'prior_max_date':max(r['Date']for r in prior),'retained_season_floor':floor,'prior_window_rows':len(window),'prior_target_route_rows':sum(r['route']for r in window),'prior_row_reference_sha256':hashlib.sha256(canonical([(r['line'],r['ID'],r['Date'])for r in window])).hexdigest(),'unknown_recorded_status_rows':unknown[day],'conditioning':'all_recorded_classified_field_not_participation','fit_seed':study_seed(proposal,day,'fit'),'simulation_seed':study_seed(proposal,day,'simulation'),'fill_seed_recipe':'SHA256(base|event_date|fill|source_athlete_ID) first32bits mod(2^31-1); reset perID, build once and share arms'})
 candidates=study_candidates(proposal)
 inventory_events=[];verified={tuple(e['event_key'][k]for k in EVENT_KEYS):e for e in events};excluded={e['Date']:e for e in proposal.get('known_excluded_candidates',[])}
 for key,entry in sorted(inventory.items()):
  event=dict(zip(EVENT_KEYS,key));week=date.fromisoformat(event['Date']).isocalendar();checked=verified.get(key)
  inventory_events.append({'event_key':event,'date':event['Date'],'venue':event['City'],'season':event['Season'],'distance_km':event['Distance'],'ISO_weekend_block':f'{week.year}-W{week.week:02}','recorded_rows':entry['rows'],'unique_recorded_ids':len(entry['ids']),'duplicate_event_identity_rows':entry['rows']-len(entry['ids']),'unknown_recorded_status_rows':entry['unknown_status'],'format_status':'official_interval_nonpursuit_verified'if checked else'official_pursuit_excluded'if event['Date']in excluded else'metadata_route_candidate_only_may_include_pursuit','official_source_url':checked['source_url']if checked else excluded[event['Date']]['official_source_url']if event['Date']in excluded else None,'performance_scores_computed':False})
 seasons=sorted({e['season']for e in inventory_events});inventory_receipt={'schema_id':'nordicnumbers.historical-route-inventory/v1','cutoff_exclusive':cutoff,'event_inclusion':'all_available_pre2026_men_WorldCup_F_MS0_nonsprint_route_rows_not_all_verified_nonpursuit','candidate_events':len(inventory_events),'verified_interval_events':len(verified),'verified_pursuit_exclusions':len(excluded),'season_summaries':[{'season':season,'route_candidate_events':sum(e['season']==season for e in inventory_events),'weekend_blocks':len({e['ISO_weekend_block']for e in inventory_events if e['season']==season})}for season in seasons],'events':inventory_events,'scores_computed':False,'fits':0,'draws':0,'limitation':'Unverified route counts can include pursuit/miscoded formats; no exhaustive official fetch, eligibility or power claim.'}
 plan={'schema_id':'nordicnumbers.historical-no-fit-plan/v1','phase':'development_pilot_only_not_accuracy_or_adoption_study','power_evaluated':False,'adoption_eligible':False,'proposal_sha256':hashlib.sha256(canonical(proposal)).hexdigest(),'approval_status':'pending_root_and_E','fits_executed':0,'draws_executed':0,'settings_selection_executed':False,'settings_source':'declared_train_only_recipe_no_current_tuned_parameter_values','events':materialized,'candidate_vectors':candidates,'preparation_decay_recipe':proposal['preparation_decay'],'selection_objective':proposal['selection_objective'],'budget':proposal['budget'],'reserved_later_window':proposal['reserved_later_window'],'actual_training_feature_path':'strict_lag + historical race normalizers + source automatic BIC/positive-filter/REML per prefix','existing_R_adapter_blockers':['215 execute path intentionally remains one-event DEVELOPMENT only','Study batch fit-cache and all-six-selection forecast receipt adapter not enabled in this proposal','Future execution must inject complete learned settings and training-only prep decay; never call current sport_params as fallback'],'learned_settings_available':False,'distance_shift':'selection15km/10km/20km; later development10km; no distance predictor or field-strength solution claimed','runtime_claim':'budget caps only; prior2.435s460MiB smoke is not an estimate for this study'}
 out=Path(output);out.mkdir(mode=0o700,parents=False,exist_ok=False);write(out/'plan.json',plan);write(out/'proposal.json',proposal);write(out/'inventory.json',inventory_receipt)
 return plan

def main():
 p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='command',required=True)
 prep=sub.add_parser('prepare');prep.add_argument('--manifest',type=Path,required=True);prep.add_argument('--history',type=Path,required=True);prep.add_argument('--elevation',type=Path,required=True);prep.add_argument('--output',type=Path,required=True)
 run=sub.add_parser('development-smoke');run.add_argument('--work',type=Path,required=True)
 study=sub.add_parser('study-plan');study.add_argument('--proposal',type=Path,required=True);study.add_argument('--history',type=Path,required=True);study.add_argument('--output',type=Path,required=True)
 a=p.parse_args()
 if a.command=='prepare':r=prepare(json.loads(a.manifest.read_text()),a.history,a.elevation,a.output);print(json.dumps({k:r[k]for k in ['prefix_max_date','prefix_rows','training_route_rows','temporal_assertions']}))
 elif a.command=='study-plan':r=materialize_study_plan(json.loads(a.proposal.read_text()),a.history,a.output);print(json.dumps({'selection_events':6,'development_events':6,'candidate_vectors':len(r['candidate_vectors']),'fits':0,'draws':0,'approval_status':r['approval_status']}))
 else:r=execute(a.work);print(json.dumps({'fit_count':1,'n_events':1,'n_entries':r['n_entries'],'diagnostic_only':True}))
if __name__=='__main__':main()
