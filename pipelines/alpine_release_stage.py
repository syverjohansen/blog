"""Explicitly permitted release-byte staging only; no install or hosted activation."""
from __future__ import annotations
import argparse
import hashlib
import http.client
import json
from pathlib import Path
import shutil
import socket
import os
import sys
import tempfile
import time
from urllib import error, parse, request
from pipelines import alpine_hosted_inputs as h

WALL_SECONDS = 60
SOCKET_SECONDS = 5
MAX_REDIRECTS = 3
HOSTS = {'github.com', 'release-assets.githubusercontent.com', 'objects.githubusercontent.com'}

class NoRedirect(request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None

def opener():
    # Do not inherit proxy credentials, cookies, URL handlers or ambient netrc auth.
    return request.build_opener(request.ProxyHandler({}), NoRedirect())

def url(value):
    h.require(type(value) is str and len(value) <= 8192 and not any(c.isspace() or ord(c)<32 for c in value), 'invalid pinned URL')
    u = parse.urlsplit(value)
    h.require(u.scheme == 'https' and u.netloc in HOSTS and u.hostname in HOSTS and not u.fragment
              and u.username is None and u.password is None, 'unapproved HTTPS transport origin')
    return value

def descriptor(value):
    h.fields(value, ('schema_id','bundle_manifest_sha256','archive','receipt'))
    h.require(value['schema_id'] == h.PREFIX+'release-staging/v1', 'unsupported staging descriptor')
    h.digest(value['bundle_manifest_sha256'])
    for role,limit in [('archive',h.ARCHIVE_LIMIT),('receipt',h.JSON_LIMIT)]:
        obj = value[role]; h.fields(obj, ('urls','sha256','bytes'))
        h.digest(obj['sha256']);h.number(obj['bytes'],limit);h.require(obj['bytes']>0,'empty release artifact')
        chain = obj['urls']
        h.require(type(chain) is list and 1 <= len(chain) <= MAX_REDIRECTS+1 and len(chain)==len(set(chain)), 'invalid redirect chain')
        for item in chain: url(item)
        if role == 'archive':h.check_release_url(chain[0])
        else:
            initial=parse.urlsplit(chain[0]);archive=parse.urlsplit(value['archive']['urls'][0])
            h.require(initial.netloc=='github.com' and not initial.query
                      and initial.path.rsplit('/',1)[0] == archive.path.rsplit('/',1)[0]
                      and initial.path.endswith('/archive-receipt.json'), 'receipt must use the same exact versioned release')
    return value

def checkpoint(deadline):
    h.require(time.monotonic() < deadline, 'transport wall deadline exceeded')

def consume(obj, path, deadline, transport):
    """Hash exactly the final response bytes, EOF included; redirects are closed and pinned."""
    chain=obj['urls'];observed=[]
    for i,current in enumerate(chain):
        checkpoint(deadline)
        req=request.Request(current,headers={'Accept-Encoding':'identity','User-Agent':'NordicNumbers-input-stager/1'})
        try:
            response=transport.open(req,timeout=min(SOCKET_SECONDS,max(.001,deadline-time.monotonic())))
        except error.HTTPError as exc:
            response=exc
        except (error.URLError,OSError,http.client.HTTPException) as exc:
            raise h.InputError('release connection failed') from exc
        try:
            checkpoint(deadline)
            h.require(response.geturl()==current,'transport followed an unpinned redirect')
            status=response.getcode();observed.append({'url_sha256':h.sha(current.encode()),'status':status})
            if i+1 < len(chain):
                h.require(status in (301,302,303,307,308),'missing registered redirect')
                locations=response.headers.get_all('Location') or []
                h.require(len(locations)==1 and parse.urljoin(current,locations[0])==chain[i+1], 'redirect differs from exact pinned chain')
                continue
            h.require(status==200,'release response must be final HTTP200')
            enc=response.headers.get_all('Content-Encoding') or []
            h.require(not enc or enc==['identity'],'encoded response bytes rejected')
            lengths=response.headers.get_all('Content-Length') or []
            h.require(not lengths or len(lengths)==1 and lengths[0]==str(obj['bytes']), 'response length header mismatch')
            total=0;digest=hashlib.sha256()
            with path.open('xb') as out:
                while True:
                    checkpoint(deadline)
                    # One extra byte detects oversized streams even when Content-Length is absent.
                    raw=response.read(min(h.CHUNK,obj['bytes']-total+1))
                    checkpoint(deadline)
                    if not raw:break
                    total+=len(raw);h.require(total<=obj['bytes'],'release response size exceeded')
                    digest.update(raw);out.write(raw)
            h.require(total==obj['bytes'] and digest.hexdigest()==obj['sha256'],'consumed release bytes length/digest mismatch')
        except (OSError,http.client.HTTPException,socket.timeout) as exc:
            raise h.InputError('release byte consumption failed') from exc
        finally:response.close()
    return observed

def stage(descriptor_path, expected_sha, permit_path, permit_sha, output):
    value,actual=h.snapshot(descriptor_path,expected_sha);descriptor(value)
    auth=h.permit(permit_path,permit_sha,'fetch-inputs-only',actual,value['bundle_manifest_sha256'],output)
    output=Path(output).absolute();parent=h.private_parent(output.parent)
    h.require(not output.exists() and not output.is_symlink(),'staging target exists; last valid bytes never replaced')
    h.require(shutil.disk_usage(parent).free >= value['archive']['bytes']+value['receipt']['bytes']+512*1024**2, 'insufficient staging reserve')
    deadline=time.monotonic()+WALL_SECONDS
    with tempfile.TemporaryDirectory(prefix='.alpine-fetch-',dir=parent) as temp:
        scratch=Path(temp);transport=opener();responses={}
        # Receipt first: reject a contradictory detached receipt before archive consumption.
        responses['receipt']=consume(value['receipt'],scratch/'archive-receipt.json',deadline,transport)
        receipt,_=h.snapshot(scratch/'archive-receipt.json',value['receipt']['sha256']);h.archive_receipt(receipt)
        h.require(receipt['bundle_manifest_sha256']==value['bundle_manifest_sha256']
                  and receipt['archive_sha256']==value['archive']['sha256']
                  and receipt['archive_bytes']==value['archive']['bytes'],'detached receipt/staging subject mismatch')
        responses['archive']=consume(value['archive'],scratch/'inputs.tar.gz',deadline,transport)
        record={'schema_id':h.PREFIX+'release-staging-receipt/v1','descriptor_sha256':actual,
                'bundle_manifest_sha256':value['bundle_manifest_sha256'],'archive_sha256':value['archive']['sha256'],
                'archive_bytes':value['archive']['bytes'],'archive_receipt_sha256':value['receipt']['sha256'],
                'runtime_sha256':auth['runtime_sha256'],'permit_sha256':h.digest(permit_sha),'responses':responses,
                'installation':False,'activation':False,'actual_field_eligibility':False,'publication':False,
                'deadline_seconds':WALL_SECONDS,'socket_timeout_seconds':SOCKET_SECONDS}
        h.write_new(scratch/'staging-receipt.json',h.canonical(record))
        checkpoint(deadline);h.live(auth);h.require(h.runtime_sha256()==auth['runtime_sha256'],'runtime changed during fetch')
        h.promote(scratch,output)
    return record

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--worker',action='store_true',help=argparse.SUPPRESS)
    for name in ['descriptor','descriptor-sha256','permit','permit-sha256','output']:p.add_argument('--'+name,required=True)
    args=p.parse_args()
    if args.worker:
        from pipelines.historical_xc_benchmark import guard_registry
        h.require(bool(os.environ.get('NN_GUARD_SCOPE')),'worker requires acknowledged owned-process supervisor')
        _, created = guard_registry()
        h.require(not created,'worker may not detach into a new supervision scope')
        result=stage(args.descriptor,args.descriptor_sha256,args.permit,args.permit_sha256,args.output)
        print(json.dumps(result,sort_keys=True))
        return
    # Network reads can trickle without reaching an application checkpoint. The public
    # CLI therefore requires the reviewed cross-session owned-process wall/RSS guard.
    from pipelines.historical_xc_benchmark import run_guarded
    with tempfile.TemporaryFile(mode='w+b') as log:
        resource=run_guarded([sys.executable,'-B','-m','pipelines.alpine_release_stage','--worker',*sys.argv[1:]],log,
            env={**os.environ,'OMP_NUM_THREADS':'1','OPENBLAS_NUM_THREADS':'1','MKL_NUM_THREADS':'1'},
            wall_seconds=WALL_SECONDS,memory_bytes=1024**3)
        h.require(resource['returncode']==0 and resource['termination_reason'] is None
                  and resource['cleanup']['termination_confirmed'],'release staging failed/uncertain; reconcile new output before reuse')
        log.seek(0);raw=log.read(h.JSON_LIMIT+1);h.require(len(raw)<=h.JSON_LIMIT,'staging diagnostic budget')
        print(json.dumps({'worker_receipt':json.loads(raw),'resources':resource},sort_keys=True))

if __name__=='__main__':main()
