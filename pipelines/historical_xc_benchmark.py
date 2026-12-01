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
import tempfile
import uuid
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

class GuardCleanupError(RuntimeError):
 """No terminal report may claim containment while owned work is still active."""
 def __init__(self,receipt):
  super().__init__('Guard could not confirm descendant termination')
  self.guard_cleanup=receipt


def process_snapshot():
 text=subprocess.check_output(['ps','-axo','pid=,ppid=,pgid=,rss=,stat=,lstart='],text=True,timeout=5)
 rows={}
 for line in text.splitlines():
  fields=line.split(None,5)
  if len(fields)!=6:raise RuntimeError('Malformed process observation')
  pid,parent,group,rss=map(int,fields[:4]);rows[pid]={'pid':pid,'parent':parent,'group':group,'rss':rss*1024,'state':fields[4],'start':fields[5]}
 return rows


def observe_owned(pid,rows,known):
 # PID+start identity guards against signalling a later process reusing a PID.
 members={p for p,r in known.items() if p in rows and rows[p]['start']==r['start']}
 root_owned=(pid in known and(pid not in rows or rows[pid]['start']==known[pid]['start']))or(pid not in known and pid in rows and rows[pid]['parent']==os.getpid())
 groups={pid} if root_owned else set()
 changed=True
 while changed:
  before=(len(members),len(groups))
  for p,r in rows.items():
   if(p==pid and root_owned)or r['parent']in members or r['group']in groups:
    if p in (0,1,os.getpid()):continue
    if p==pid and p in known and r['start']!=known[p]['start']:continue
    members.add(p);known[p]=r
    if r['group']==p:groups.add(p)
  changed=(len(members),len(groups))!=before
 return known


def process_tree_rss(pid):
 rows=process_snapshot();owned=observe_owned(pid,rows,{})
 return sum(r['rss']for r in owned.values())


def guard_registry():
 # Cooperative nested guards register launches before their parent can exit.
 # This covers a new-session stage reparented before the outer poll sees it.
 rows=process_snapshot();me=rows[os.getpid()];inherited=os.environ.get('NN_GUARD_SCOPE')
 if inherited:
  path=Path(inherited)
  if path.is_dir()and not path.is_symlink()and not(path.stat().st_mode&0o077):
   owner=json.loads((path/'owner.json').read_text())
   records=[json.loads(p.read_text())for p in path.glob('child-*.json')if not p.is_symlink()]
   if owner=={'pid':me['pid'],'start':me['start']}or any(r['child']['pid']==me['pid']and r['child']['start']==me['start']for r in records):return path,False
  raise RuntimeError('Inherited guard scope lacks acknowledged ownership; refusing detached scope')
 path=Path(tempfile.mkdtemp(prefix='nn-process-guard-'));path.chmod(0o700)
 fd=os.open(path/'owner.json',os.O_WRONLY|os.O_CREAT|os.O_EXCL,0o600)
 with os.fdopen(fd,'wb')as f:f.write(canonical({'pid':me['pid'],'start':me['start']}))
 return path,True


def register_guard_child(scope,child):
 rows=process_snapshot();record=rows.get(child.pid)
 if record is None:raise RuntimeError('Bootstrap exited before ownership registration')
 if record['parent']!=os.getpid():raise RuntimeError('Guard child ownership mismatch')
 value={'parent':{'pid':os.getpid(),'start':rows[os.getpid()]['start']},'child':record}
 temp=scope/('pending-'+uuid.uuid4().hex);fd=os.open(temp,os.O_WRONLY|os.O_CREAT|os.O_EXCL,0o600)
 with os.fdopen(fd,'wb')as f:f.write(canonical(value))
 os.replace(temp,scope/('child-'+uuid.uuid4().hex+'.json'))


def registered_descendants(scope,root,known):
 records=[json.loads(p.read_text())for p in scope.glob('child-*.json')if not p.is_symlink()]
 changed=True
 while changed:
  before=len(known)
  for r in records:
   parent=r['parent'];c=r['child'];p=c['pid']
   if p==root or(parent['pid']in known and known[parent['pid']]['start']==parent['start']):
    if p not in (0,1,os.getpid())and c['parent']==parent['pid']:
     known.setdefault(p,c)
  changed=len(known)>before
 return known


def terminate_guard_tree(child,scope,known):
 """Quiesce creation, kill only identity-checked owned PIDs across sessions, verify.
 Direct children are waitpid-reaped here; other dead descendants are reaped by
 their parent/OS. Zombies cannot execute and are explicitly reported if pending.
 """
 deadline=time.monotonic()+5;stopped=set()
 try:
  # Stop root first, then repeat discovery until all observed descendants stop.
  while True:
   rows=process_snapshot();registered_descendants(scope,child.pid,known);observe_owned(child.pid,rows,known)
   live={p:r for p,r in known.items()if p in rows and rows[p]['start']==r['start']and not rows[p]['state'].startswith('Z')}
   new=set(live)-stopped
   for p in sorted(new,key=lambda x:x!=child.pid):
    current=process_snapshot().get(p)
    if current and current['start']==known[p]['start']:
     try:os.kill(p,signal.SIGSTOP)
     except ProcessLookupError:pass
    stopped.add(p)
   if not new:break
   if time.monotonic()>=deadline:raise GuardCleanupError({'termination_confirmed':False,'phase':'quiescence'})
  # Root is last; no stopped ancestor can create additional work during killing.
  for p in sorted(stopped,key=lambda x:x==child.pid):
   current=process_snapshot().get(p)
   if current and current['start']==known[p]['start']:
    try:os.kill(p,signal.SIGKILL)
    except ProcessLookupError:pass
  child.wait(timeout=max(.1,deadline-time.monotonic()))
  while True:
   rows=process_snapshot();registered_descendants(scope,child.pid,known);observe_owned(child.pid,rows,known)
   remaining=[p for p,r in known.items()if p in rows and rows[p]['start']==r['start']and not rows[p]['state'].startswith('Z')]
   if not remaining:break
   # Discover a previously unseen descendant only through owned parent/registry.
   for p in remaining:
    current=process_snapshot().get(p)
    if current and current['start']==known[p]['start']:
     try:os.kill(p,signal.SIGKILL)
     except ProcessLookupError:pass
   if time.monotonic()>=deadline:raise GuardCleanupError({'termination_confirmed':False,'remaining_active_pids':remaining})
   time.sleep(.01)
  zombies=[p for p,r in known.items()if p in rows and rows[p]['start']==r['start']and rows[p]['state'].startswith('Z')]
  return {'termination_confirmed':True,'direct_child_reaped':child.returncode is not None,'owned_processes_observed':len(known),'terminated_descendant_count':len(stopped-{child.pid}),'remaining_active_pids':[],'OS_reaper_pending_pids':zombies,'scope':'identity_checked_descendants_across_sessions'}
 except GuardCleanupError:raise
 except BaseException as exc:
  raise GuardCleanupError({'termination_confirmed':False,'phase':'cleanup_observation_or_wait','failure_type':type(exc).__name__})from exc



# The target is exec'd in the SAME registered PID only after exact ACK+EOF.
# No target/worker imports, forks or model code execute on the pending side.
GUARD_ACK=b'NN-GUARD-ACK-v1\n'
GUARD_BOOTSTRAP="""import os,sys,select,time
fd=int(sys.argv[1]);deadline=float(sys.argv[2]);token=b'NN-GUARD-ACK-v1\\n';data=b''
while len(data)<=len(token):
 remaining=deadline-time.monotonic()
 if remaining<=0 or not select.select([fd],[],[],remaining)[0]:sys.exit(125)
 part=os.read(fd,len(token)+1-len(data))
 if not part:break
 data+=part
os.close(fd)
if data!=token or time.monotonic()>=deadline:sys.exit(125)
os.execvpe(sys.argv[3],sys.argv[3:],os.environ)
"""


def acknowledge_guard_child(fd,deadline):
 if time.monotonic()>=deadline:raise TimeoutError('Launch registration exceeded wall budget; no ACK')
 if os.write(fd,GUARD_ACK)!=len(GUARD_ACK):raise RuntimeError('Incomplete launch acknowledgment')


def run_guarded(command,log,env=None,wall_seconds=1200,memory_bytes=4*1024**3):
 # Every nested guard shares private ownership records; sessions remain isolated.
 cpu=subprocess.run([sys.executable,'-c','import resource;resource.setrlimit(resource.RLIMIT_CPU,(1200,1200))'],stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL,timeout=5).returncode==0
 scope,owns_scope=guard_registry();child=None;known={};cleanup=None;ack_fd=None
 try:
  start=time.monotonic();deadline=start+wall_seconds
  read_fd,ack_fd=os.pipe()
  try:
   child=subprocess.Popen([sys.executable,'-I','-S','-c',GUARD_BOOTSTRAP,str(read_fd),str(deadline),*command],stdout=log,stderr=subprocess.STDOUT,env={**(os.environ if env is None else env),'NN_GUARD_SCOPE':str(scope)},start_new_session=True,preexec_fn=limit_cpu if cpu else None,pass_fds=(read_fd,))
  finally:os.close(read_fd)
  register_guard_child(scope,child)
  registered_descendants(scope,child.pid,known)
  observed=process_snapshot().get(child.pid);registered=known.get(child.pid)
  if observed is None or registered is None or observed['parent']!=os.getpid()or registered['parent']!=os.getpid()or observed['start']!=registered['start']:
   raise RuntimeError('Durable current-PID ownership registration missing/mismatched; no ACK')
  acknowledge_guard_child(ack_fd,deadline)
  os.close(ack_fd);ack_fd=None
  peak=0;reason=None
  try:
   while child.poll()is None:
    registered_descendants(scope,child.pid,known);observe_owned(child.pid,process_snapshot(),known)
    if time.monotonic()-start>wall_seconds:reason='parent_wall_timeout';break
    rss=process_tree_rss(child.pid);peak=max(peak,rss)
    if rss>=memory_bytes:reason='monitored_process_tree_RSS_exceeded';break
    time.sleep(.1)
   # Also contain known descendants when their direct parent exited normally.
   cleanup=terminate_guard_tree(child,scope,known)
   if reason is None and cleanup['terminated_descendant_count']:reason='descendants_active_after_child_exit'
  except BaseException as exc:
   if not isinstance(exc,GuardCleanupError):
    cleanup=terminate_guard_tree(child,scope,known)
    exc.guard_cleanup=cleanup
   raise
  return {'returncode':child.returncode,'termination_reason':reason,'peak_monitored_tree_RSS_bytes':peak,'memory_guard':'process_tree_RSS_monitor_NOT_address_space_hard_limit','memory_threshold_bytes':memory_bytes,'wall_timeout_seconds':wall_seconds,'cpu_limit_seconds':1200 if cpu else None,'poll_interval_seconds':.1,'cleanup':cleanup}
 except BaseException as exc:
  if ack_fd is not None:os.close(ack_fd);ack_fd=None  # EOF blocks target on parent failure
  if child is not None and cleanup is None and not isinstance(exc,GuardCleanupError):
   cleanup=terminate_guard_tree(child,scope,known);exc.guard_cleanup=cleanup
  raise
 finally:
  if ack_fd is not None:os.close(ack_fd)
  # Keep ownership evidence if containment could not be confirmed.
  if owns_scope and(child is None or cleanup and cleanup['termination_confirmed']):
   for p in scope.iterdir():p.unlink()
   scope.rmdir()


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


def study_hash(value):
 return hashlib.sha256(canonical(value)).hexdigest()


def study_parameter_policy_hash(proposal):
 return study_hash({k:proposal[k]for k in ['preparation_decay','distribution_candidates','selection_objective','arms','calibration','seed','point_target_policy']})


def preparation_row_evidence(rows,proposal):
 """Hash the exact learner input projection; export no actual training rows."""
 keys=['ID','Date','Distance','Technique','MS','points','_source_line'];normalized=[];seen=set();policy=proposal['preparation_decay']
 for row in rows:
  r={k:row[k]for k in keys}
  if type(r['_source_line'])is not int or r['_source_line']in seen or not isinstance(r['ID'],str)or not r['ID']:raise ValueError('Malformed/duplicate preparation row identity')
  if r['Date']>=policy['fit_before']:raise ValueError('Preparation setting sees selection/future labels')
  date.fromisoformat(r['Date'])
  if type(r['points'])not in (int,float)or not math.isfinite(r['points'])or not 0<=r['points']<=100:raise ValueError('Invalid preparation point target')
  r['points']=float(r['points']);normalized.append(r);seen.add(r['_source_line'])
 normalized.sort(key=lambda r:r['_source_line'])
 targets=[r for r in normalized if row_route(r)and r['Date']>=policy['loss_window_start']]
 if not targets:raise ValueError('No training point-loss observations')
 return {'training_rows_sha256':study_hash(normalized),'training_row_reference_sha256':study_hash([(r['_source_line'],r['ID'],r['Date'])for r in normalized]),'training_rows_count':len(normalized),'rows_scored':len(targets),'label_max_date':max(r['Date']for r in normalized),'label_cutoff_exclusive':policy['fit_before'],'loss_window_start':policy['loss_window_start'],'projection_policy':'strict_prefix_point_rows_v1'}


def bind_study_plan(metadata,proposal,preparation_evidence):
 """Content identity, not a signature, trusted timestamp or execution approval."""
 m=dict(metadata);m.pop('plan_sha256',None)
 m.update(schema_id='nordicnumbers.historical-no-fit-plan/v2',version=2,proposal_sha256=study_hash(proposal),plan_id='historical-pilot:'+study_hash(proposal),source_sha256=proposal['source_sha256'],history_sha256=proposal['history_sha256'],parameter_policy_sha256=study_parameter_policy_hash(proposal),seed=proposal['seed'],preparation_evidence=preparation_evidence)
 m['plan_sha256']=study_hash(m);return m


def validate_frozen_study_plan(metadata,proposal):
 if not isinstance(metadata,dict):raise ValueError('Frozen external plan required')
 identity={'schema_id':'nordicnumbers.historical-no-fit-plan/v2','version':2,'proposal_sha256':study_hash(proposal),'plan_id':'historical-pilot:'+study_hash(proposal),'source_sha256':proposal['source_sha256'],'history_sha256':proposal['history_sha256'],'parameter_policy_sha256':study_parameter_policy_hash(proposal),'seed':proposal['seed'],'fits_executed':0,'draws_executed':0,'settings_selection_executed':False,'approval_status':'pending_root_and_E'}
 if any(metadata.get(k)!=v for k,v in identity.items()):raise ValueError('Stale proposal/source/history/seed or plan identity')
 if metadata.get('plan_sha256')!=study_hash({k:v for k,v in metadata.items()if k!='plan_sha256'}):raise ValueError('Frozen plan digest mismatch')
 events={e['event_key']['Date']:e for e in metadata.get('events',[])}
 if len(events)!=len(proposal['events']):raise ValueError('Frozen event plan incomplete')
 for expected in proposal['events']:
  day=expected['event_key']['Date'];e=events.get(day,{})
  if any(e.get(k)!=v for k,v in expected.items()):raise ValueError('Frozen event identity/role mismatch')
  for key in ['cohort_sha256','recorded_labels_sha256','prior_row_reference_sha256']:
   if not re.fullmatch(r'[0-9a-f]{64}',e.get(key,'')):raise ValueError('Frozen cohort/labels/prefix hash missing')
  if e.get('fit_seed')!=study_seed(proposal,day,'fit')or e.get('simulation_seed')!=study_seed(proposal,day,'simulation')or e.get('prior_max_date','9999')>=day:raise ValueError('Frozen seed/cutoff mismatch')
 prep=metadata.get('preparation_evidence',{});keys={'training_rows_sha256','training_row_reference_sha256','training_rows_count','rows_scored','label_max_date','label_cutoff_exclusive','loss_window_start','projection_policy'}
 if set(prep)!=keys or prep['label_cutoff_exclusive']!=proposal['preparation_decay']['fit_before']or prep['loss_window_start']!=proposal['preparation_decay']['loss_window_start']or prep['label_max_date']>=prep['label_cutoff_exclusive']or prep['projection_policy']!='strict_prefix_point_rows_v1':raise ValueError('Frozen preparation training window/evidence mismatch')
 for key in ['training_rows_sha256','training_row_reference_sha256']:
  if not re.fullmatch(r'[0-9a-f]{64}',prep[key]):raise ValueError('Preparation rowset digest missing')
 if type(prep['rows_scored'])is not int or type(prep['training_rows_count'])is not int or not 0<prep['rows_scored']<=prep['training_rows_count']:raise ValueError('Preparation sample counts invalid')
 return events


def indexed_study_receipt(schema,payload):
 r={'schema_id':schema,'version':2,**payload};r['receipt_id']='sha256:'+study_hash(r);return r


def check_study_receipt(receipt,schema,keys):
 if not isinstance(receipt,dict)or set(receipt)!=(set(keys)|{'schema_id','version','receipt_id'})or receipt['schema_id']!=schema or type(receipt['version'])is not int or receipt['version']!=2:raise ValueError('Complete versioned receipt/evidence required')
 if receipt['receipt_id']!='sha256:'+study_hash({k:v for k,v in receipt.items()if k!='receipt_id'}):raise ValueError('Receipt content digest mismatch')


def study_receipt_context(proposal,metadata):
 return {'proposal_sha256':study_hash(proposal),'plan_id':metadata['plan_id'],'plan_sha256':metadata['plan_sha256'],'source_sha256':proposal['source_sha256'],'history_sha256':proposal['history_sha256'],'parameter_policy_sha256':study_parameter_policy_hash(proposal),'seed':proposal['seed']}


def learn_preparation_decay(rows,proposal,metadata=None):
 """Only synthetic calls are authorized now. Complete frozen plan required."""
 validate_frozen_study_plan(metadata,proposal);binding=preparation_row_evidence(rows,proposal)
 if binding!=metadata['preparation_evidence']:raise ValueError('Preparation learner input differs from frozen training rowset')
 policy=proposal['preparation_decay'];targets=[r for r in rows if row_route(r)and r['Date']>=policy['loss_window_start']];losses=[]
 for half in policy['half_life_days_grid']:
  lags=strict_lag(rows,math.log(2)/half);total=math.fsum((r['points']-lags[r['_source_line']])**2 for r in targets)
  losses.append({'half_life_days':half,'squared_error_sum':total,'rows_scored':len(targets),'training_point_MSE':total/len(targets)})
 best=min(losses,key=lambda x:(x['training_point_MSE'],x['half_life_days']))
 return indexed_study_receipt('nordicnumbers.training-preparation-setting/v2',{**study_receipt_context(proposal,metadata),**binding,'half_life_days':best['half_life_days'],'decay_lambda':math.log(2)/best['half_life_days'],'losses':losses,'loss_evidence_sha256':study_hash(losses),'objective':'training_point_MSE_not_probability_loss','execution_authority':False})


def validate_preparation_receipt(prep,proposal,metadata):
 validate_frozen_study_plan(metadata,proposal);context=study_receipt_context(proposal,metadata);binding=metadata['preparation_evidence']
 keys=set(context)|set(binding)|{'half_life_days','decay_lambda','losses','loss_evidence_sha256','objective','execution_authority'}
 check_study_receipt(prep,'nordicnumbers.training-preparation-setting/v2',keys)
 if any(prep[k]!=v for k,v in {**context,**binding}.items())or prep['execution_authority']is not False or prep['objective']!='training_point_MSE_not_probability_loss':raise ValueError('Preparation identity/window/objective contradiction')
 losses=prep['losses'];grid=proposal['preparation_decay']['half_life_days_grid']
 if not isinstance(losses,list)or len(losses)!=len(grid)or {x.get('half_life_days')for x in losses}!=set(grid)or prep['loss_evidence_sha256']!=study_hash(losses):raise ValueError('Complete preparation candidate loss evidence required')
 for x in losses:
  if set(x)!={'half_life_days','squared_error_sum','rows_scored','training_point_MSE'}or type(x['rows_scored'])is not int or x['rows_scored']!=binding['rows_scored']:raise ValueError('Preparation loss coverage/count contradiction')
  if any(type(x[k])not in (int,float)or not math.isfinite(x[k])or x[k]<0 for k in ['squared_error_sum','training_point_MSE']):raise ValueError('Preparation loss must be finite and nonnegative')
  if x['training_point_MSE']!=x['squared_error_sum']/x['rows_scored']:raise ValueError('Preparation MSE disagrees with retained sum/count')
 best=min(losses,key=lambda x:(x['training_point_MSE'],x['half_life_days']))
 if prep['half_life_days']!=best['half_life_days']or prep['decay_lambda']!=math.log(2)/best['half_life_days']:raise ValueError('Preparation setting is not deterministic winner')
 return prep


def study_event_receipt_context(proposal,metadata,prep,day):
 e=next(e for e in metadata['events']if e['event_key']['Date']==day)
 return {**study_receipt_context(proposal,metadata),'event_date':day,'event_key_sha256':study_hash(e['event_key']),'cohort_sha256':e['cohort_sha256'],'label_values_sha256':e['recorded_labels_sha256'],'prefix_row_reference_sha256':e['prior_row_reference_sha256'],'training_label_max_date':e['prior_max_date'],'preparation_receipt_sha256':study_hash(prep),'fit_seed':e['fit_seed'],'simulation_seed':e['simulation_seed']}


def validate_selection_evidence(evidence,proposal,metadata,prep):
 """Logical/hash bindings only; future executor must also verify retained files."""
 events=validate_frozen_study_plan(metadata,proposal);validate_preparation_receipt(prep,proposal,metadata);context=study_receipt_context(proposal,metadata)
 check_study_receipt(evidence,'nordicnumbers.study-selection-evidence/v2',set(context)|{'preparation_receipt_sha256','fit_receipts','forecast_receipts','execution_authority'})
 if any(evidence[k]!=v for k,v in context.items())or evidence['preparation_receipt_sha256']!=study_hash(prep)or evidence['execution_authority']is not False:raise ValueError('Selection evidence context/preparation mismatch')
 if not isinstance(evidence['fit_receipts'],list)or not isinstance(evidence['forecast_receipts'],list):raise ValueError('Complete fit/forecast evidence lists required')
 days={d for d,e in events.items()if e['role']=='settings_selection'};fits={};forecasts={};candidates={c['candidate_id']:c for c in study_candidates(proposal)}
 for f in evidence['fit_receipts']:
  day=f.get('event_date');expected=study_event_receipt_context(proposal,metadata,prep,day)if day in days else {}
  check_study_receipt(f,'nordicnumbers.study-fit-evidence/v2',set(expected)|{'model_sha256','prepared_history_sha256','automatic_fit_policy','fit_count','execution_authority'})
  if day not in days or day in fits or any(f[k]!=v for k,v in expected.items())or type(f['fit_count'])is not int or f['fit_count']!=1 or f['execution_authority']is not False :raise ValueError('Fit evidence identity/prefix/seed/policy mismatch')
  if f['automatic_fit_policy']!='production_automatic_BIC_positive_filter_REML_once_shared':raise ValueError('Wrong automatic fitting policy')
  for name in ['model_sha256','prepared_history_sha256']:
   if not re.fullmatch(r'[0-9a-f]{64}',f[name]):raise ValueError('Fit artifact hash missing')
  fits[day]=f
 if set(fits)!=days:raise ValueError('Complete six earlier fit receipts required')
 for f in evidence['forecast_receipts']:
  day=f.get('event_date');candidate=f.get('candidate_id');expected=study_event_receipt_context(proposal,metadata,prep,day)if day in days else {}
  check_study_receipt(f,'nordicnumbers.study-forecast-evidence/v2',set(expected)|{'candidate_id','candidate_settings_sha256','fit_receipt_sha256','output_artifact_sha256','arm','n_simulations','cell','execution_authority'})
  key=(day,candidate)
  if day not in days or candidate not in candidates or key in forecasts or any(f[k]!=v for k,v in expected.items())or f['candidate_settings_sha256']!=study_hash(candidates[candidate])or f['fit_receipt_sha256']!=study_hash(fits[day])or f['execution_authority']is not False:raise ValueError('Forecast evidence source/preparation/fit/seed mismatch')
  if not re.fullmatch(r'[0-9a-f]{64}',f['output_artifact_sha256']):raise ValueError('Forecast artifact hash missing')
  if f['arm']!='current_extra_mean'or type(f['n_simulations'])is not int or f['n_simulations']!=proposal['n_simulations']:raise ValueError('Selection baseline arm or simulation budget mismatch')
  forecasts[key]=f
 if set(forecasts)!={(d,c)for d in days for c in candidates}:raise ValueError('Complete24 forecast evidence receipts required')
 return fits,forecasts


def select_study_candidate(metrics,proposal,metadata,preparation_receipt=None,selection_evidence=None):
 candidates=study_candidates(proposal);ids={c['candidate_id']for c in candidates};fits,forecasts=validate_selection_evidence(selection_evidence,proposal,metadata,preparation_receipt)
 events={e['event_key']['Date']:e for e in proposal['events']if e['role']=='settings_selection'};seen=set();by_candidate={c:[]for c in ids}
 cell_keys={'event_date','candidate_id','role','training_label_max_date','n_entries','forecasted_entries','cohort_sha256','fit_sha256','podium_brier_entry_mean','win_brier_entry_mean'}
 for m in metrics:
  if not isinstance(m,dict)or set(m)!=(cell_keys|{'forecast_receipt_sha256'}):raise ValueError('Complete selection cell required')
  if type(m['n_entries'])is not int or type(m['forecasted_entries'])is not int:raise ValueError('Integer field counts required')
  key=(m['event_date'],m['candidate_id'])
  if key not in forecasts or key in seen or m['role']!='settings_selection':raise ValueError('Selection/evaluation role, grid or duplicate cell violation')
  f=forecasts[key];day=m['event_date'];cell={k:m[k]for k in cell_keys}
  if m['forecast_receipt_sha256']!=study_hash(f)or cell!=f['cell']:raise ValueError('Selection cell contradicts retained forecast evidence')
  if m['training_label_max_date']!=f['training_label_max_date']or m['event_date']>=proposal['selection_freeze_exclusive']:raise ValueError('Selection label cutoff violation')
  if m['n_entries']!=events[day]['expected_observed_entries']or m['forecasted_entries']!=m['n_entries']:raise ValueError('Selection field incomplete')
  if m['cohort_sha256']!=f['cohort_sha256']or m['fit_sha256']!=fits[day]['model_sha256']:raise ValueError('Changed frozen observed field or intended fit')
  for name in ['podium_brier_entry_mean','win_brier_entry_mean']:
   if type(m[name])not in (int,float)or not math.isfinite(m[name])or not 0<=m[name]<=1:raise ValueError('Invalid selection proper loss')
  seen.add(key);by_candidate[m['candidate_id']].append(m)
 if seen!=set(forecasts):raise ValueError('Incomplete selection attempt ledger')
 scores=[{'candidate_id':c,'podium':math.fsum(x['podium_brier_entry_mean']for x in by_candidate[c])/len(by_candidate[c]),'win':math.fsum(x['win_brier_entry_mean']for x in by_candidate[c])/len(by_candidate[c])}for c in sorted(ids)]
 best=min(scores,key=lambda x:(x['podium'],x['win'],x['candidate_id']))
 return indexed_study_receipt('nordicnumbers.training-only-distribution-setting/v2',{**study_receipt_context(proposal,metadata),'selected_candidate_id':best['candidate_id'],'settings':next(c for c in candidates if c['candidate_id']==best['candidate_id']),'selection_event_dates':sorted(events),'label_max_date':max(events),'label_cutoff_exclusive':proposal['selection_freeze_exclusive'],'selection_objective':'equal_event_podium_Brier_entry_mean_then_win_then_ID','scores':scores,'selection_cells':sorted(metrics,key=lambda m:(m['event_date'],m['candidate_id'])),'selection_evidence_sha256':study_hash(selection_evidence),'preparation_receipt_sha256':study_hash(preparation_receipt),'execution_authority':False})


def validate_study_settings_for_event(receipt,event_date,proposal,preparation_receipt,*,metadata=None,selection_evidence=None):
 events=validate_frozen_study_plan(metadata,proposal)
 if event_date not in events or events[event_date]['role']!='rolling_development'or proposal['selection_freeze_exclusive']>=event_date:raise ValueError('Registered later pilot event required')
 context=study_receipt_context(proposal,metadata);keys=set(context)|{'selected_candidate_id','settings','selection_event_dates','label_max_date','label_cutoff_exclusive','selection_objective','scores','selection_cells','selection_evidence_sha256','preparation_receipt_sha256','execution_authority'}
 check_study_receipt(receipt,'nordicnumbers.training-only-distribution-setting/v2',keys)
 expected=select_study_candidate(receipt['selection_cells'],proposal,metadata,preparation_receipt,selection_evidence)
 if receipt!=expected:raise ValueError('Learned distribution winner/evidence contradict deterministic selection')
 return {**expected['settings'],'preparation_decay_lambda':preparation_receipt['decay_lambda']}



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
 records=[];fields={e['event_key']['Date']:[]for e in events};unknown={d:0 for d in fields};inventory={};prep_rows=[];label_values={d:[]for d in fields}
 point_values=[float(x.strip())for x in re.search(r'wc_points\s*<-\s*c\(([^)]+)\)',SOURCE.read_text()).group(1).split(',')]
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
     fields[row['Date']].append((line,row['ID']));label_values[row['Date']].append({'athlete_id':row['ID'],'place':row['Place'],'status':'recorded_classified'if row['Place'].isdigit()and int(row['Place'])>0 else'unknown'})
   if row['Place']=='0'or row['Distance']=='0':continue
   records.append({'line':line,'ID':row['ID'],'Date':row['Date'],'Season':int(row['Season']),'route':row_route(row)})
   if row['Date']<proposal['preparation_decay']['fit_before']:
    place=number(row['Place']);points=point_values[int(place)-1]if place is not None and place>=1 and place==int(place)and place<=len(point_values)else 0.0
    prep_rows.append({'ID':row['ID'],'Date':row['Date'],'Distance':row['Distance'],'Technique':row['Technique'],'MS':row['MS'],'points':points,'_source_line':line})
 materialized=[]
 for e in events:
  day=e['event_key']['Date'];field=fields[day];ids=[x[1]for x in field]
  if len(field)!=e['expected_observed_entries']or len(set(ids))!=len(ids)or unknown[day]:raise ValueError('Observed field data quality mismatch')
  prior=[r for r in records if r['Date']<day];floor=max(r['Season']for r in prior)-10;window=[r for r in prior if r['Season']>=floor]
  materialized.append({**e,'event_id':'fis:CC:'+e['source_event_id']+':individual-overall','cohort_sha256':hashlib.sha256(canonical(ids)).hexdigest(),'recorded_labels_sha256':study_hash(label_values[day]),'source_row_identity_sha256':hashlib.sha256(canonical(field)).hexdigest(),'prior_max_date':max(r['Date']for r in prior),'retained_season_floor':floor,'prior_window_rows':len(window),'prior_target_route_rows':sum(r['route']for r in window),'prior_row_reference_sha256':hashlib.sha256(canonical([(r['line'],r['ID'],r['Date'])for r in window])).hexdigest(),'unknown_recorded_status_rows':unknown[day],'conditioning':'all_recorded_classified_field_not_participation','fit_seed':study_seed(proposal,day,'fit'),'simulation_seed':study_seed(proposal,day,'simulation'),'fill_seed_recipe':'SHA256(base|event_date|fill|source_athlete_ID) first32bits mod(2^31-1); reset perID, build once and share arms'})
 candidates=study_candidates(proposal)
 inventory_events=[];verified={tuple(e['event_key'][k]for k in EVENT_KEYS):e for e in events};excluded={e['Date']:e for e in proposal.get('known_excluded_candidates',[])}
 for key,entry in sorted(inventory.items()):
  event=dict(zip(EVENT_KEYS,key));week=date.fromisoformat(event['Date']).isocalendar();checked=verified.get(key)
  inventory_events.append({'event_key':event,'date':event['Date'],'venue':event['City'],'season':event['Season'],'distance_km':event['Distance'],'ISO_weekend_block':f'{week.year}-W{week.week:02}','recorded_rows':entry['rows'],'unique_recorded_ids':len(entry['ids']),'duplicate_event_identity_rows':entry['rows']-len(entry['ids']),'unknown_recorded_status_rows':entry['unknown_status'],'format_status':'official_interval_nonpursuit_verified'if checked else'official_pursuit_excluded'if event['Date']in excluded else'metadata_route_candidate_only_may_include_pursuit','official_source_url':checked['source_url']if checked else excluded[event['Date']]['official_source_url']if event['Date']in excluded else None,'performance_scores_computed':False})
 seasons=sorted({e['season']for e in inventory_events});inventory_receipt={'schema_id':'nordicnumbers.historical-route-inventory/v1','cutoff_exclusive':cutoff,'event_inclusion':'all_available_pre2026_men_WorldCup_F_MS0_nonsprint_route_rows_not_all_verified_nonpursuit','candidate_events':len(inventory_events),'verified_interval_events':len(verified),'verified_pursuit_exclusions':len(excluded),'season_summaries':[{'season':season,'route_candidate_events':sum(e['season']==season for e in inventory_events),'weekend_blocks':len({e['ISO_weekend_block']for e in inventory_events if e['season']==season})}for season in seasons],'events':inventory_events,'scores_computed':False,'fits':0,'draws':0,'limitation':'Unverified route counts can include pursuit/miscoded formats; no exhaustive official fetch, eligibility or power claim.'}
 plan={'schema_id':'nordicnumbers.historical-no-fit-plan/v1','phase':'development_pilot_only_not_accuracy_or_adoption_study','power_evaluated':False,'adoption_eligible':False,'proposal_sha256':hashlib.sha256(canonical(proposal)).hexdigest(),'approval_status':'pending_root_and_E','fits_executed':0,'draws_executed':0,'settings_selection_executed':False,'settings_source':'declared_train_only_recipe_no_current_tuned_parameter_values','events':materialized,'candidate_vectors':candidates,'preparation_decay_recipe':proposal['preparation_decay'],'selection_objective':proposal['selection_objective'],'budget':proposal['budget'],'reserved_later_window':proposal['reserved_later_window'],'actual_training_feature_path':'strict_lag + historical race normalizers + source automatic BIC/positive-filter/REML per prefix','existing_R_adapter_blockers':['215 execute path intentionally remains one-event DEVELOPMENT only','Study batch fit-cache and all-six-selection forecast receipt adapter not enabled in this proposal','Future execution must inject complete learned settings and training-only prep decay; never call current sport_params as fallback'],'learned_settings_available':False,'distance_shift':'selection15km/10km/20km; later development10km; no distance predictor or field-strength solution claimed','runtime_claim':'budget caps only; prior2.435s460MiB smoke is not an estimate for this study'}
 plan=bind_study_plan(plan,proposal,preparation_row_evidence(prep_rows,proposal));validate_frozen_study_plan(plan,proposal)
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
