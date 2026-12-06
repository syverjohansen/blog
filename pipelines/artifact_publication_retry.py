"""Bounded artifact-only publication. No model execution or working-index mutation."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

def strict_json(raw):
    return json.loads(raw,parse_constant=lambda value: (_ for _ in ()).throw(ValueError('Nonfinite JSON')))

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
        value=strict_json(raw or b'{"schema_id":"nordicnumbers.model-run-evidence-index/v1","entries":[]}')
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

def publish(root,artifact,paths,run_id,attempts=3,receipt=None,receipt_sha256=None):
    if not 1<=attempts<=3:raise ValueError('Invalid retry bound')
    if receipt is None or hashlib.sha256(receipt.read_bytes()).hexdigest()!=receipt_sha256:
        raise ValueError('Missing/changed original publication receipt')
    saved=strict_json(receipt.read_bytes())
    if saved.get('schema_id')!='nordicnumbers.validated-xc-artifacts/v1' or saved.get('run_id')!=run_id or set(saved.get('inventory',{}))!=set(paths):
        raise ValueError('Receipt scope mismatch')
    parents=git(root,'rev-list','--parents','-n','1',artifact).stdout.decode().split()
    if len(parents)!=2:raise ValueError('Artifact must have one parent')
    changed=git(root,'diff','--name-only','-z',parents[1],artifact).stdout.decode().split('\0');changed={p for p in changed if p}
    if not changed or not changed<=set(paths):raise ValueError('Non-artifact change')
    desired={p:blob(root,artifact,p) for p in paths}
    for path,raw in desired.items():
        expected=saved['inventory'][path]
        if (hashlib.sha256(raw).hexdigest() if raw is not None else None)!=expected:
            raise ValueError('Candidate differs from original validated bytes: '+path)
    verify_binding(desired,saved,run_id)
    if any(desired[p] is None for p in changed):raise ValueError('Artifact deletion forbidden')
    for p,raw in desired.items():
        if raw is not None and p.endswith('.json'):strict_json(raw)
    with tempfile.TemporaryDirectory(prefix='artifact-index-') as temp:
        env=dict(os.environ,GIT_INDEX_FILE=str(Path(temp)/'index'))
        for attempt in range(1,attempts+1):
            git(root,'fetch','--no-tags','origin','main')
            base=git(root,'rev-parse','FETCH_HEAD').stdout.decode().strip()
            git(root,'read-tree',base,env=env)
            for path,raw in desired.items():
                before=blob(root,parents[1],path);current=blob(root,base,path)
                if raw is None:
                    if current is not None:raise ValueError('Absent gender output appeared concurrently')
                    continue
                if path==INDEX:raw=merge_index(before,raw,current,run_id)
                elif current not in (before,raw):raise ValueError('Output content conflict: '+path)
                sha=git(root,'hash-object','-w','--stdin',input=raw).stdout.decode().strip()
                git(root,'update-index','--add','--cacheinfo','100644,'+sha+','+path,env=env)
            tree=git(root,'write-tree',env=env).stdout.decode().strip()
            if tree==git(root,'rev-parse',base+'^{tree}').stdout.decode().strip():return {'status':'unchanged','attempts':attempt,'head':base}
            head=git(root,'commit-tree',tree,'-p',base,'-m','Publish validated forecast artifacts').stdout.decode().strip()
            result=git(root,'push','origin',head+':refs/heads/main',check=False)
            if result.returncode==0:return {'status':'published','attempts':attempt,'head':head}
            reason=result.stderr.decode(errors='replace')
            if '[rejected]' not in reason or not any(x in reason for x in ('(fetch first)','(non-fast-forward)')):
                raise RuntimeError('Non-concurrency push failure')
            git(root,'fetch','--no-tags','origin','main')
            remote=git(root,'rev-parse','FETCH_HEAD').stdout.decode().strip()
            if remote==base or git(root,'merge-base','--is-ancestor',base,remote,check=False).returncode:
                raise RuntimeError('Remote did not advance as a descendant')
        raise RuntimeError('Concurrent publication retry bound exhausted')


def verify_binding(files,saved,run_id):
    publication=saved['publication_report']
    if publication.get('schema_version')!='nordicnumbers.xc-daily-field-publication/v1' or not re.fullmatch('[0-9a-f]{64}',publication.get('field_report_sha256','')) or not publication.get('source_bindings'):
        raise ValueError('Missing original field publication receipt')
    for row in publication['outputs']:
        matched=[raw for p,raw in files.items() if Path(p).name==row['file']]
        if len(matched)!=1 or matched[0] is None or hashlib.sha256(matched[0]).hexdigest()!=row['sha256']:
            raise ValueError('Original publication output digest mismatch')
    manifest_path=next(p for p in files if p.endswith('/model-run-evidence.json'))
    manifest=strict_json(files[manifest_path]);index=strict_json(files[INDEX])
    rows=[r for r in index['entries'] if r['run_id']==run_id]
    if (manifest['run_id']!=run_id or manifest['model_id']!='xc-individual'
            or manifest['schema_id']!='nordicnumbers.model-run-evidence/v1'
            or manifest['invocation']['logical_date']!=saved['logical_date']
            or manifest['invocation']['ski_revision']!=saved['ski_revision']
            or manifest['invocation']['blog_revision']!=saved['blog_revision']
            or len(rows)!=1 or rows[0]['manifest_sha256']!=hashlib.sha256(files[manifest_path]).hexdigest()):
        raise ValueError('Proof/source/date/index binding mismatch')

def seal(root,date_key,run_id,ski_revision,output,blog_revision,validated_receipt,rendered):
    from pipelines.model_run_evidence import validate_manifest,index_item
    from pipelines import model_run_evidence
    paths=[f'data/cross-country/drafts/race-picks/{date_key}/{g}_position_probabilities.json' for g in ('men','ladies')]+[f'race-picks/fragments/{date_key}/cross-country-individual.md',INDEX]+[f'static/data/models/run-evidence/{run_id}/{n}' for n in ('model-run-evidence.json','model_run_evidence.schema.json')]
    files={p:(root/p).read_bytes() if (root/p).is_file() else None for p in paths}
    if files[paths[-1]]!=Path(model_run_evidence.__file__).with_suffix('.schema.json').read_bytes():raise ValueError('Changed evidence schema')
    original=Path(os.environ['NORDIC_MODEL_EVIDENCE_ROOT'])/'model-run-evidence.json'
    if files[paths[-2]]!=original.read_bytes():raise ValueError('Changed producer proof')
    expected={row['file']:row['sha256'] for row in validated_receipt['outputs']}
    for gender in ('men','ladies'):
        path=f'data/cross-country/drafts/race-picks/{date_key}/{gender}_position_probabilities.json'
        wanted=expected.get(Path(path).name)
        if (hashlib.sha256(files[path]).hexdigest() if files[path] is not None else None)!=wanted:
            raise ValueError('Output changed after validation')
    if files[paths[2]]!=rendered.encode():raise ValueError('Fragment changed after validation')
    manifest=validate_manifest(strict_json(files[paths[-2]]),expected_run_id=run_id,evidence_root=original.parent)
    rows=[row for row in strict_json(files[INDEX])['entries'] if row['run_id']==run_id]
    if rows!=[index_item(manifest,original)]:raise ValueError('Index differs from original producer receipt')
    day=f'{date_key[:4]}-{date_key[4:6]}-{date_key[6:]}'
    saved={'schema_id':'nordicnumbers.validated-xc-artifacts/v1','run_id':run_id,'logical_date':day,
           'ski_revision':ski_revision,'blog_revision':blog_revision,
           'publication_report':validated_receipt,
           'inventory':{p:hashlib.sha256(b).hexdigest() if b is not None else None for p,b in files.items()}}
    verify_binding(files,saved,run_id)
    output.write_text(json.dumps(saved,sort_keys=True)+'\n')
    return hashlib.sha256(output.read_bytes()).hexdigest()

def main():
    p=argparse.ArgumentParser();p.add_argument('--receipt',type=Path,required=True);p.add_argument('--receipt-sha256',required=True);p.add_argument('--artifact',required=True);p.add_argument('--date-key',required=True);p.add_argument('--run-id',required=True);p.add_argument('--report',type=Path,required=True);a=p.parse_args()
    if not re.fullmatch('[0-9]{8}',a.date_key) or not re.fullmatch('[A-Za-z0-9:_-]+',a.run_id):raise ValueError('Invalid artifact scope')
    paths=[f'data/cross-country/drafts/race-picks/{a.date_key}/{g}_position_probabilities.json' for g in ('men','ladies')]+[f'race-picks/fragments/{a.date_key}/cross-country-individual.md',INDEX]+[f'static/data/models/run-evidence/{a.run_id}/{n}' for n in ('model-run-evidence.json','model_run_evidence.schema.json')]
    scope=strict_json(a.receipt.read_bytes())
    if scope['logical_date'].replace('-','')!=a.date_key:raise ValueError('Receipt/command date mismatch')
    result=publish(Path.cwd(),a.artifact,paths,a.run_id,receipt=a.receipt,receipt_sha256=a.receipt_sha256)
    a.report.write_text(json.dumps(result,indent=2)+'\n')
if __name__=='__main__':main()
