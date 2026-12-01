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

def main():
 p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='command',required=True)
 prep=sub.add_parser('prepare');prep.add_argument('--manifest',type=Path,required=True);prep.add_argument('--history',type=Path,required=True);prep.add_argument('--elevation',type=Path,required=True);prep.add_argument('--output',type=Path,required=True)
 run=sub.add_parser('development-smoke');run.add_argument('--work',type=Path,required=True)
 a=p.parse_args()
 if a.command=='prepare':r=prepare(json.loads(a.manifest.read_text()),a.history,a.elevation,a.output);print(json.dumps({k:r[k]for k in ['prefix_max_date','prefix_rows','training_route_rows','temporal_assertions']}))
 else:r=execute(a.work);print(json.dumps({'fit_count':1,'n_events':1,'n_entries':r['n_entries'],'diagnostic_only':True}))
if __name__=='__main__':main()
