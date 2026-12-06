"""Bounded artifact-only publication. No model execution or working-index mutation."""
import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

INDEX='static/data/models/run-evidence/index.json'

def git(root,*args,env=None,check=True,input=None):
    return subprocess.run(['git','-C',str(root),*args],env=env,input=input,capture_output=True,check=check)

def blob(root,revision,path):
    result=git(root,'ls-tree',revision,'--',path).stdout.decode().strip()
    if not result:return None
    mode,kind,sha,_=result.split(maxsplit=3)
    if mode!='100644' or kind!='blob':raise ValueError('Nonregular artifact '+path)
    return git(root,'cat-file','blob',sha).stdout

def merge_index(base,desired,current,run_id):
    def parse(raw):
        value=json.loads(raw or b'{"schema_id":"nordicnumbers.model-run-evidence-index/v1","entries":[]}')
        if set(value)!= {'schema_id','entries'} or value['schema_id']!='nordicnumbers.model-run-evidence-index/v1':raise ValueError('Invalid index schema')
        rows={}
        for row in value['entries']:
            key=row['run_id']
            if key in rows:raise ValueError('Duplicate index run')
            rows[key]=row
        return rows
    old,new,now=map(parse,(base,desired,current))
    if run_id not in new or any(new.get(k)!=v for k,v in old.items()) or set(new)-set(old)-{run_id}:raise ValueError('Artifact index changes outside selected run')
    if run_id in now and now[run_id]!=new[run_id]:raise ValueError('Conflicting run index entry')
    now[run_id]=new[run_id]
    return (json.dumps({'schema_id':'nordicnumbers.model-run-evidence-index/v1','entries':list(now.values())},indent=2)+'\n').encode()

def publish(root,artifact,paths,run_id,attempts=3):
    if not 1<=attempts<=3:raise ValueError('Invalid retry bound')
    parents=git(root,'rev-list','--parents','-n','1',artifact).stdout.decode().split()
    if len(parents)!=2:raise ValueError('Artifact must have one parent')
    changed=git(root,'diff','--name-only','-z',parents[1],artifact).stdout.decode().split('\0');changed={p for p in changed if p}
    if not changed or not changed<=set(paths):raise ValueError('Non-artifact change')
    desired={p:blob(root,artifact,p) for p in changed}
    if any(v is None for v in desired.values()):raise ValueError('Artifact deletion forbidden')
    for p,raw in desired.items():
        if p.endswith('.json'):json.loads(raw,parse_constant=lambda v: (_ for _ in ()).throw(ValueError('Nonfinite JSON')))
    with tempfile.TemporaryDirectory(prefix='artifact-index-') as temp:
        env=dict(os.environ,GIT_INDEX_FILE=str(Path(temp)/'index'))
        for attempt in range(1,attempts+1):
            git(root,'fetch','--no-tags','origin','main')
            base=git(root,'rev-parse','FETCH_HEAD').stdout.decode().strip()
            git(root,'read-tree',base,env=env)
            for path,raw in desired.items():
                before=blob(root,parents[1],path);current=blob(root,base,path)
                if path==INDEX:raw=merge_index(before,raw,current,run_id)
                elif current not in (before,raw):raise ValueError('Output content conflict: '+path)
                sha=git(root,'hash-object','-w','--stdin',input=raw).stdout.decode().strip()
                git(root,'update-index','--add','--cacheinfo','100644,'+sha+','+path,env=env)
            tree=git(root,'write-tree',env=env).stdout.decode().strip()
            if tree==git(root,'rev-parse',base+'^{tree}').stdout.decode().strip():return {'status':'unchanged','attempts':attempt,'head':base}
            head=git(root,'commit-tree',tree,'-p',base,'-m','Publish validated forecast artifacts').stdout.decode().strip()
            result=git(root,'push','origin',head+':refs/heads/main',check=False)
            if result.returncode==0:return {'status':'published','attempts':attempt,'head':head}
            remote=git(root,'ls-remote','origin','refs/heads/main').stdout.decode().split()[0]
            if remote==base:raise RuntimeError('Push failed without a concurrent main advance')
        raise RuntimeError('Concurrent publication retry bound exhausted')

def main():
    p=argparse.ArgumentParser();p.add_argument('--artifact',required=True);p.add_argument('--date-key',required=True);p.add_argument('--run-id',required=True);p.add_argument('--report',type=Path,required=True);a=p.parse_args()
    if not re.fullmatch('[0-9]{8}',a.date_key) or not re.fullmatch('[A-Za-z0-9:_-]+',a.run_id):raise ValueError('Invalid artifact scope')
    paths=[f'data/cross-country/drafts/race-picks/{a.date_key}/{g}_position_probabilities.json' for g in ('men','ladies')]+[f'race-picks/fragments/{a.date_key}/cross-country-individual.md',INDEX]+[f'static/data/models/run-evidence/{a.run_id}/{n}' for n in ('model-run-evidence.json','model_run_evidence.schema.json')]
    result=publish(Path.cwd(),a.artifact,paths,a.run_id)
    a.report.write_text(json.dumps(result,indent=2)+'\n')
if __name__=='__main__':main()
