"""Opt-in cache-only rank-geometry smoke. Import/help performs no data or model work."""
from __future__ import annotations
import argparse
import csv
import hashlib
import io
import json
import math
import os
from pathlib import Path
import signal
import stat
import subprocess
import sys
import time
from datetime import date

from pipelines.paired_rank_geometry import paired_rank_geometry

SCHEMA = 'nordicnumbers.rank-smoke-authority/v1'
RELEASE = 'nordicnumbers.rank-smoke-execution-release/v1'
LABEL = 'EXPOSED_RETROSPECTIVE_CONDITIONAL_CLASSIFIED_DEVELOPMENT_ONLY'
EVENT = {'Date':'2025-12-07','Season':'2026','Race':'6','City':'Trondheim','Country':'Norway',
         'Event':'World Cup','Sex':'M','Distance':'10','Technique':'F','MS':'0'}
PINNED = {
 'prepared_history':'153466765d2c91af84b9ba31a6091ddc76584152bdcac65263545405d71c12bf',
 'elevation':'06829cbd23f7e249f12fbab80b0eb5d7b653910a64c42f21f4e3121e05426bd8',
 'labels':'60ea0ba94803235cd2f294598b35f51ff51b444f158757f8f7b066619d073496',
 'production_source':'5c93ae0cac7b7951aec0407b537fadcb4adc4e9871e9d66635856065d9b5f284',
 'parameter_source':'92081cd33d1a63f10ae06b68b18c9fe555e80c6e9aba7b73a43ad3fb8b925408'}
PACKAGES = {'dplyr':'1.1.4','mgcv':'1.9.3','leaps':'3.2','jsonlite':'2.0.0'}
R_VERSION = 'R version 4.5.1 (2025-06-13)'
SOURCE_NAMES = ('paired_rank_one_event.py','paired_rank_one_event.R','paired_rank_geometry_r.R',
                'paired_rank_geometry.py','base_rank_R_4_5_1.txt')
WALL = 300
RSS = 1024**3
MAX_INPUT = 32*1024**2
MAX_OUTPUT = 128*1024**2


def require(test, message):
    if not test: raise ValueError(message)


def canonical(value):
    return json.dumps(value,sort_keys=True,separators=(',',':'),allow_nan=False).encode()


def sha(raw): return hashlib.sha256(raw).hexdigest()


def digest_string(value):
    return type(value) is str and len(value)==64 and all(c in '0123456789abcdef' for c in value)


def exact_fields(value, fields):
    require(type(value) is dict and set(value)==set(fields),'closed fieldset mismatch')


def file_bytes(path, expected, limit=MAX_INPUT, private=False):
    """One FD, no link, stable size/identity, SHA before copying/consuming."""
    require(digest_string(expected),'missing independent byte hash')
    fd=os.open(path,os.O_RDONLY|os.O_NOFOLLOW)
    with os.fdopen(fd,'rb') as stream:
        before=os.fstat(stream.fileno())
        require(stat.S_ISREG(before.st_mode) and before.st_nlink==1 and before.st_size<=limit,'invalid input file')
        if private:
            require(before.st_uid==os.getuid() and stat.S_IMODE(before.st_mode)==0o600,'private metadata must be owned0600')
        raw=stream.read(limit+1);after=os.fstat(stream.fileno())
    require(len(raw)<=limit and len(raw)==before.st_size and
            (before.st_dev,before.st_ino,before.st_size,before.st_mtime_ns)==
            (after.st_dev,after.st_ino,after.st_size,after.st_mtime_ns),'input changed during read')
    require(sha(raw)==expected,'input hash mismatch')
    return raw


def write_new(path, value):
    raw=canonical(value)
    require(len(raw)<=MAX_OUTPUT,'output bound exceeded')
    fd=os.open(path,os.O_CREAT|os.O_EXCL|os.O_WRONLY|os.O_NOFOLLOW,0o600)
    with os.fdopen(fd,'wb') as stream:stream.write(raw)


def validate_authority(a):
    exact_fields(a,('schema_id','role','event','inputs','source_hashes','ordered_field_sha256',
                    'r_executable','r_executable_sha256','r_version','packages','input_review_sha256'))
    require(a['schema_id']==SCHEMA and a['role']==LABEL and a['event']==EVENT,'one-event authority mismatch')
    exact_fields(a['inputs'],PINNED)
    for name,expected in PINNED.items():
        item=a['inputs'][name];exact_fields(item,('path','sha256','bytes'))
        require(item['sha256']==expected and type(item['path']) is str and Path(item['path']).is_absolute(), 'unapproved input')
        require(type(item['bytes']) is int and 0<item['bytes']<=MAX_INPUT,'input byte limit')
    require(sum(x['bytes'] for x in a['inputs'].values())<=64*1024**2,'total input byte limit')
    exact_fields(a['source_hashes'],SOURCE_NAMES)
    require(all(digest_string(v) for v in a['source_hashes'].values()),'source hash missing')
    require(digest_string(a['ordered_field_sha256']) and digest_string(a['input_review_sha256']),'field/input authority missing')
    require(a['r_version']==R_VERSION and a['packages']==PACKAGES,'runtime needs separate review')
    require(type(a['r_executable']) is str and Path(a['r_executable']).is_absolute() and digest_string(a['r_executable_sha256']),'R executable binding missing')


def validate_release(r, authority_sha, source_hashes):
    exact_fields(r,('schema_id','execution_authorized','authority_sha256','source_hashes','output_path','fit_count','retry'))
    require(r['schema_id']==RELEASE and r['execution_authorized'] is True and
            r['authority_sha256']==authority_sha and r['source_hashes']==source_hashes and
            type(r['fit_count']) is int and r['fit_count']==1 and r['retry'] is False,'execution release mismatch')
    require(type(r['output_path']) is str and Path(r['output_path']).is_absolute(),'private output required')


def validate_labels(labels, ordered_sha):
    require(type(labels) is list and len(labels)==111,'exact111 field required')
    ids=[]
    for row in labels:
        exact_fields(row,('athlete_id','place','status'))
        require(type(row['athlete_id']) is str and bool(row['athlete_id']) and
                type(row['place']) is int and row['place']>0 and row['status']=='recorded_classified','classified label mismatch')
        ids.append(row['athlete_id'])
    require(len(set(ids))==111 and sha(canonical(ids))==ordered_sha,'ordered field mismatch')
    require(sorted(row['place'] for row in labels if row['place']<=3)==[1,2,3],'winner/podium ties unsupported')
    return ids


def validate_cache(raw):
    reader=csv.DictReader(io.StringIO(raw.decode()))
    require(reader.fieldnames is not None and len(set(reader.fieldnames))==len(reader.fieldnames),'cache header mismatch')
    required={'ID','Date','Distance','Technique','MS','points','Place','prev_points_weighted','Period','AltitudeCategory'}
    require(required<=set(reader.fieldnames) and not {'Elo','Distance_Elo','status','event_place','event_points'}&set(reader.fieldnames),'forbidden/missing cache columns')
    count=0;route=0;latest=''
    for row in reader:
        day=row['Date']
        require(date.fromisoformat(day).isoformat()==day,'noncanonical input date')
        require(len(day)==10 and day[4]=='-' and day[7]=='-' and day<'2025-12-07','temporal prefix violation')
        count+=1;latest=max(latest,day)
        route+=row['Distance']!='Sprint' and row['Technique']=='F' and row['MS']=='0'
    require((count,route,latest)==(24015,4847,'2025-12-06'),'cache cohort/window mismatch')


def elevation_value(raw):
    matches=[r for r in csv.DictReader(io.StringIO(raw.decode())) if r['City']=='Trondheim' and r['Country']=='Norway']
    require(len(matches)==1 and float(matches[0]['Elevation'])==186.0,'exact event elevation missing')
    return 186.0


def source_paths():
    here=Path(__file__).resolve().parent
    return {name:here/name for name in SOURCE_NAMES[:-1]} | {
        SOURCE_NAMES[-1]:here.parent/'tests/fixtures'/SOURCE_NAMES[-1]}


def tree_resources(pid):
    text=subprocess.check_output(['ps','-axo','pid=,ppid=,pgid=,rss='],text=True,timeout=3)
    rows=[tuple(map(int,line.split())) for line in text.splitlines() if line.strip()]
    members={pid}
    while True:
        expanded=members|{p for p,parent,group,rss in rows if parent in members or group==pid}
        if expanded==members:break
        members=expanded
    return sum(rss*1024 for p,parent,group,rss in rows if p in members),{p for p,parent,group,rss in rows if p in members}


def tree_bytes(root):
    total=0
    for path in root.rglob('*'):
        st=path.lstat()
        require(not stat.S_ISLNK(st.st_mode) and (stat.S_ISREG(st.st_mode) or stat.S_ISDIR(st.st_mode)),'unexpected output member')
        if stat.S_ISREG(st.st_mode):total+=st.st_size
    return total


def guarded(command, log, output, env, *, wall=WALL, rss=RSS, output_limit=MAX_OUTPUT, cwd=None):
    """Supervise worker+R group through input parsing, fit, verification and scoring."""
    started=time.monotonic();peak=0;reason=None
    proc=subprocess.Popen(command,stdout=log,stderr=subprocess.STDOUT,env=env,start_new_session=True,cwd=cwd)
    try:
        while proc.poll() is None:
            current,_=tree_resources(proc.pid);peak=max(peak,current)
            if time.monotonic()-started>wall:reason='wall_timeout'
            elif current>=rss:reason='monitored_tree_rss_limit'
            elif tree_bytes(output)>output_limit:reason='private_output_limit'
            if reason:break
            time.sleep(.05)
        if reason:os.killpg(proc.pid,signal.SIGKILL)
        code=proc.wait(timeout=5)
        _,remaining=tree_resources(proc.pid)
        if remaining:reason=reason or 'remaining_descendant';code=code or 1
        if tree_bytes(output)>output_limit:reason=reason or 'private_output_limit';code=code or 1
        if time.monotonic()-started>wall:reason=reason or 'wall_timeout';code=code or 1
        return {'returncode':code,'termination_reason':reason,'wall_seconds':time.monotonic()-started,
                'descendant_ids_after_wait':sorted(remaining),'peak_monitored_tree_rss_bytes':peak,'rss_limit_bytes':rss,'wall_limit_seconds':wall,
                'rss_guard':'process-tree polling;notaddressspacehardcap;overshootpossible','poll_seconds':.05}
    finally:
        try:os.killpg(proc.pid,signal.SIGKILL)
        except ProcessLookupError:pass
        if proc.poll() is None:proc.wait(timeout=5)


def score_geometry(g, labels):
    ids=[r['athlete_id'] for r in labels]
    require(g['athlete_ids']==ids,'output field changed')
    require(type(g.get('position_thresholds')) is list and all(type(x) is int for x in g['position_thresholds']) and g['position_thresholds']==[1,3,5,10,30],'threshold output mismatch')
    for key in ['A0_ranks','B1_ranks','A0_counts','B1_counts']:
        require(type(g.get(key)) is list and all(type(row) is list and all(type(x) is int for x in row) for row in g[key]),'integer output required')
    result=paired_rank_geometry(athlete_ids=ids,latent_scores=g['latent_scores'],tie_priorities=g['tie_priorities'],
        clip_lower=0,clip_upper=100,position_thresholds=[1,3,5,10,30])
    require(result.n_simulations==1000,'simulation budget mismatch')
    metrics={}
    for name,arm in [('A0',result.clipped),('B1',result.latent)]:
        require([list(x) for x in arm.ranks]==g[name+'_ranks'] and [list(x) for x in arm.counts]==g[name+'_counts'],'rank/count kernel parity failed')
        require(g[name+'_probabilities']==[list(row) for row in arm.probabilities],'probability/count mismatch')
        for j,k in enumerate([1,3,5,10,30]):
            require(sum(row[j] for row in arm.counts)==1000*min(k,111),'count total failed')
        values={}
        for j,k,target in [(0,1,'win'),(1,3,'podium')]:
            probs=[row[j]/1000 for row in arm.counts];ys=[int(row['place']<=k) for row in labels]
            values[target+'_brier']=math.fsum((p-y)**2 for p,y in zip(probs,ys))/111
            values[target+'_ece']=math.fsum(abs(math.fsum(p-y for p,y in zip(probs,ys) if min(9,int(p*10))==b)) for b in range(10))/111
        p=arm.counts[next(i for i,r in enumerate(labels) if r['place']==1)][0]/1000
        values['winner_categorical_log_loss']={'value':-math.log(p) if p else None,'infinite':p==0,'epsilon_clipping':False}
        metrics[name]=values
    return metrics


def verify_latent_reconstruction(raw, source_a0, latent):
    n=len(source_a0)
    require(n>=2 and len(latent)==n and bool(latent[0]),'latent source dimensions')
    columns=len(latent[0])
    require(all(len(row)==columns for row in latent) and len(raw)==n*columns,'normal dimensions')
    for j in range(columns):
        for i in range(n):
            z=raw[j*n+i];sd=source_a0[i]['simulation_sd'];mu=source_a0[i]['mean_points']
            require(all(type(v) in (int,float) and math.isfinite(v) for v in (z,sd,mu)),'nonfinite normal/parameters')
            require(5<=sd<=100 and 0<=mu<=100,'source distribution bounds changed')
            require(z*sd+mu==latent[i][j],'column-major normal/SD/mean reconstruction failed')


def validate_draw_records(result):
    records=result['normal_draw_records'];g=result['geometry'];rng=result['rng']
    require(type(records) is list and bool(records),'normal records missing')
    require(records[-1]['phase']=='simulation' and all(r['phase']=='fill' for r in records[:-1]),'draw call order changed')
    require(records[-1]['n']==111000 and records[-1]['athlete_id'] is None and
            records[-1]['mean']==0 and records[-1]['sd']==1,'standard normal matrix changed')
    fill=records[:-1];previous=rng['fill_before']
    ids=g['athlete_ids'];seen=[]
    for r in fill:
        require(type(r['n']) is int and r['n']>0 and r['athlete_id'] in ids and r['athlete_id'] not in seen,'fill call field changed')
        require(r['rng_before']==previous,'fill RNG discontinuity')
        values=r['raw_normal_values'] if type(r['raw_normal_values']) is list else [r['raw_normal_values']]
        require(len(values)==r['n'] and all(type(v) in (int,float) and math.isfinite(v) for v in values),'fill values missing')
        seen.append(r['athlete_id']);previous=r['rng_after']
    require(previous==rng['fill_after'] and seen==[i for i in ids if i in seen],'fill sequence changed')
    simulation=records[-1]
    require(sum(r['n'] for r in fill)==result['normal_values']['fill'] and
            len(fill)==result['normal_calls']['fill'] and
            simulation['rng_before']==rng['simulation_before'] and simulation['rng_after']==g['rng_before'],
            'normal call/RNG boundary changed')
    raw=simulation['raw_normal_values'];a0=result['source_A0']
    require(type(raw) is list and len(raw)==111000 and len(a0)==111,'normal/source rows missing')
    require([row['athlete_id'] for row in a0]==ids,'source A0 order changed')
    verify_latent_reconstruction(raw,a0,g['latent_scores'])
    for i,row in enumerate(a0):
        for j,k in enumerate([1,3,5,10,30]):
            require(row['prob_top_'+str(k)]==g['A0_probabilities'][i][j],'source A0 probability changed')



def _worker(authority_path, authority_sha, release_path, release_sha, output):
    """Internal supervised entrypoint. Only independently hash-bound inputs, no preparation."""
    os.umask(0o077)
    output=Path(output)
    a=json.loads(file_bytes(authority_path,authority_sha,65536,private=True));validate_authority(a)
    release=json.loads(file_bytes(release_path,release_sha,65536,private=True));validate_release(release,authority_sha,a['source_hashes'])
    require(Path(release['output_path'])==output and os.getpgrp()==os.getpid(),'supervised released worker only')
    attempt=json.loads((output/'attempt.json').read_text())
    require(attempt['release_sha256']==release_sha and attempt['supervisor_pid']==os.getppid(),'supervisor/release mismatch')
    for name,path in source_paths().items():file_bytes(path,a['source_hashes'][name])
    runtime=output/'runtime';runtime.mkdir(mode=0o700)
    scoring=output/'scoring';scoring.mkdir(mode=0o700)
    consumed={};bodies={}
    for name,entry in a['inputs'].items():
        raw=file_bytes(entry['path'],entry['sha256']);require(len(raw)==entry['bytes'],'input length mismatch')
        target=(scoring if name=='labels' else runtime)/(name+('.csv' if name in {'prepared_history','elevation'} else '.json' if name=='labels' else '.R'))
        with target.open('xb') as stream:stream.write(raw)
        target.chmod(0o400);consumed[name]={'sha256':sha(raw),'bytes':len(raw)};bodies[name]=raw
    labels=json.loads(bodies['labels']);ids=validate_labels(labels,a['ordered_field_sha256'])
    validate_cache(bodies['prepared_history']);height=elevation_value(bodies['elevation'])
    # R receives ordered IDs only. Heldout places/status do not enter its request.
    request={'schema_id':'nordicnumbers.rank-smoke-r-request/v1','athlete_ids':ids,
       'history_csv':str(runtime/'prepared_history.csv'),'production_source':str(runtime/'production_source.R'),
       'parameter_source':str(runtime/'parameter_source.R'),'observer_source':str(source_paths()['paired_rank_geometry_r.R']),
       'rank_fixture':str(source_paths()['base_rank_R_4_5_1.txt']),'model_output':str(runtime/'fit.rds'),
       'r_version':a['r_version'],'packages':a['packages'],'event_date':'2025-12-07',
       'period':1,'elevation':height,'seed':20261201,'n_simulations':1000}
    write_new(runtime/'request.json',request)
    file_bytes(a['r_executable'],a['r_executable_sha256'],64*1024**2)
    temp=output/'tmp';temp.mkdir(mode=0o700);os.environ['TMPDIR']=str(temp)
    command=[a['r_executable'],'--vanilla',str(source_paths()['paired_rank_one_event.R']),str(runtime/'request.json'),str(runtime/'result.json')]
    completed=subprocess.run(command,cwd=runtime,check=False)
    require(completed.returncode==0,'R failed; no retry')
    raw=(runtime/'result.json').read_bytes();require(len(raw)<=MAX_INPUT,'R result size limit')
    result=json.loads(raw)
    require(result['schema_id']=='nordicnumbers.rank-smoke-private-result/v1' and result['fit_count']==1 and
            type(result['fit_count']) is int and type(result['fit_nobs']) is int and result['fit_nobs']==4847 and result['same_fit_features_fills_means_sd_X_U'] is True and
            type(result['candidate_additional_fit_or_draw']) is int and result['candidate_additional_fit_or_draw']==0,'fit/common-state invariant failed')
    g=result['geometry']
    require(all(type(g[k]) is int for k in ['rank_calls','uniform_variates','normal_draws']) and
            g['rng_kind']==['Mersenne-Twister','Inversion','Rejection'] and
            g['rank_calls']==1000 and g['uniform_variates']==111000 and g['normal_draws']==0 and
            g['rng_after']==result['rng']['simulation_after'] and result['normal_values']['simulation']==111000 and
            result['normal_calls']['simulation']==1 and result['normal_values']['fill']<=1998,'RNG/call invariant failed')
    validate_draw_records(result)
    metrics=score_geometry(g,labels)
    # Read-only runtime snapshots must remain bound after source functions finish.
    for name,entry in a['inputs'].items():
        location=(scoring if name=='labels' else runtime)/(name+('.csv' if name in {'prepared_history','elevation'} else '.json' if name=='labels' else '.R'))
        require(sha(location.read_bytes())==entry['sha256'],'consumed snapshot changed')
    summary={'schema_id':'nordicnumbers.rank-smoke-summary/v1','label':LABEL,'event':EVENT,
        'field_scope':'111recordedclassified_notfullstarters','event_count':1,'field_count':111,'n_simulations':1000,
        'fits':1,'candidate_specific_fits_or_draws':0,'metrics':metrics,'consumed_inputs':consumed,
        'ordered_field_sha256':a['ordered_field_sha256'],'source_hashes':a['source_hashes'],
        'fit_rds_sha256':sha((runtime/'fit.rds').read_bytes()),'private_result_sha256':sha(raw),
        'vintage_limitations':['postdated2026-03-20parameters','suppliedhistoricalratingsuncertified','retrospectivecache/elevation','observedclassifiedfield','oneexposedeventnotpower'],
        'adoption_eligible':False,'primary_causal_validation':False}
    write_new(output/'summary.json',summary)


def execute(authority_path, authority_sha, release_path, release_sha):
    require(Path(authority_path).is_absolute() and Path(release_path).is_absolute(),'absolute metadata paths required')
    a=json.loads(file_bytes(authority_path,authority_sha,65536,private=True));validate_authority(a)
    r=json.loads(file_bytes(release_path,release_sha,65536,private=True));validate_release(r,authority_sha,a['source_hashes'])
    for name,path in source_paths().items():file_bytes(path,a['source_hashes'][name])
    output=Path(r['output_path'])
    require(output.is_absolute() and not output.exists() and not output.is_symlink(),'new output path required')
    parent=output.parent;st=parent.stat()
    require(not parent.is_symlink() and st.st_uid==os.getuid() and stat.S_IMODE(st.st_mode)==0o700,'private parent required')
    require(not any((x/'.git').exists() for x in [parent,*parent.parents]),'model output cannot enter Git')
    free=os.statvfs(parent)
    require(free.f_bavail*free.f_frsize >= 2*1024**3+MAX_OUTPUT,'reserve2GiB plus artifact allowance before launch')
    # Release binds exact output path; this reservation prevents repeated use.
    write_new(parent/('rank-release-used-'+release_sha+'.json'),{'release_sha256':release_sha,'output_path':str(output)})
    output.mkdir(mode=0o700)
    write_new(output/'attempt.json',{'status':'started_no_retry','label':LABEL,'authority_sha256':authority_sha,
        'release_sha256':release_sha,'source_hashes':a['source_hashes'],'fits_authorized':1,'wall_seconds':WALL,'rss_bytes':RSS,'supervisor_pid':os.getpid()})
    env={k:os.environ[k] for k in ['PATH','HOME','TMPDIR','LANG','LC_ALL'] if k in os.environ}
    env.update({k:'1' for k in ['OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS','NUMEXPR_NUM_THREADS']})
    env['PYTHONDONTWRITEBYTECODE']='1'
    command=[sys.executable,'-B','-m','pipelines.paired_rank_one_event','_worker',str(authority_path),authority_sha,str(release_path),release_sha,str(output)]
    try:
        with (output/'private-worker.log').open('xb') as log:
            os.chmod(output/'private-worker.log',0o600)
            result=guarded(command,log,output,env,cwd=Path(__file__).resolve().parents[1])
        write_new(output/'resource.json',result)
        require(result['returncode']==0 and result['termination_reason'] is None and (output/'summary.json').is_file(),'supervised smoke failed')
        require(tree_bytes(output)<MAX_OUTPUT-65536,'final receipt storage allowance exceeded')
        write_new(output/'outcome.json',{'status':'completed_private','label':LABEL,'summary_sha256':sha((output/'summary.json').read_bytes()),'retry':False})
        return {'status':'completed_private','model_fits':1,'event_count':1,'adoption_eligible':False}
    except BaseException:
        write_new(output/'failure.json',{'status':'failed_no_retry','label':LABEL,'reason':'private_smoke_failed','no_raw_public_export':True})
        raise


def main():
    if len(sys.argv)>1 and sys.argv[1]=='_worker':
        require(len(sys.argv)==7,'internal worker arguments');_worker(sys.argv[2],sys.argv[3],sys.argv[4],sys.argv[5],sys.argv[6]);return
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--authority',type=Path,required=True);p.add_argument('--authority-sha256',required=True)
    p.add_argument('--release',type=Path,required=True);p.add_argument('--release-sha256',required=True)
    p.add_argument('--execute',action='store_true');args=p.parse_args()
    if not args.execute:p.error('No execution without explicit release/--execute')
    print(json.dumps(execute(args.authority,args.authority_sha256,args.release,args.release_sha256)))

if __name__=='__main__':main()
