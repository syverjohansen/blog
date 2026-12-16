"""Explicit accepted Git source + shared resource authority; no ambient imports/fetch.

The normal caller supplies an accepted-source receipt. This verifies its exact
local commit, Git blobs, file SHA/size and single shared resource before+after use.
It proves source equality, not acceptance policy or identity admission.
"""
from contextlib import contextmanager
import hashlib
import importlib
import os
from pathlib import Path
import re
import subprocess
import sys

MODULES=('cross_country_prediction_sources','cross_country_athlete_registry','athlete_registry_tools')
DIRECTORY='elo/python/ski/polars'

def digest(data): return hashlib.sha256(data).hexdigest()

def verify(authority):
    if authority.get('schema_version')!='accepted-registry-display-source/v1': raise ValueError('accepted display source receipt required')
    rev=authority['accepted_revision'];root=Path(authority['source_root']).resolve()
    if not re.fullmatch('[0-9a-f]{40}',rev): raise ValueError('exact accepted revision required')
    env={**os.environ,'GIT_NO_LAZY_FETCH':'1','GIT_NO_REPLACE_OBJECTS':'1','GIT_ALLOW_PROTOCOL':'','GIT_TERMINAL_PROMPT':'0'}
    def git(*args):
        return subprocess.check_output(['git','--no-replace-objects','-C',str(root),'-c','protocol.allow=never',*args],env=env,stderr=subprocess.PIPE).decode().strip()
    if git('rev-parse',rev+'^{commit}')!=rev: raise ValueError('accepted revision unavailable')
    pins=authority['modules']
    if set(pins)!=set(MODULES): raise ValueError('complete shared dependency closure required')
    for name in MODULES:
        rel=DIRECTORY+'/'+name+'.py';path=root/rel;pin=pins[name]
        if path.is_symlink() or path.resolve()!=path or not path.is_file(): raise ValueError('unsafe shared source path')
        raw=path.read_bytes();blob=git('rev-parse',rev+':'+rel)
        if pin!={'git_blob':blob,'sha256':digest(raw),'bytes':len(raw)} or hashlib.sha1(('blob '+str(len(raw))+'\0').encode()+raw).hexdigest()!=blob:
            raise ValueError('shared source differs from accepted Git/pin')
    resource=root/DIRECTORY/'athlete_display_names.json';pin=authority['resource']
    if resource.is_symlink(): raise ValueError('unsafe shared resource')
    if pin is None:
        if resource.exists(): raise ValueError('unexpected shared resource; absent authority differs')
    else:
        if pin!={'sha256':digest(resource.read_bytes()),'bytes':resource.stat().st_size}: raise ValueError('shared resource differs from authority')
    return root,resource

@contextmanager
def accepted_display_api(authority):
    root,resource=verify(authority);directory=root/DIRECTORY
    previous={name:sys.modules.get(name) for name in MODULES};old_path=sys.path[:]
    try:
        for name in MODULES: sys.modules.pop(name,None)
        sys.path.insert(0,str(directory));importlib.invalidate_caches()
        shared=importlib.import_module('athlete_registry_tools')
        for name in MODULES:
            if Path(sys.modules[name].__file__).resolve()!=directory/(name+'.py'): raise ValueError('shared dependency origin differs')
        if shared.SCHEMA!='nordicnumbers.athlete-display-names/v1': raise ValueError('shared display version')
        yield shared
        verify(authority)
    finally:
        sys.path[:]=old_path
        for name in MODULES:
            sys.modules.pop(name,None)
            if previous[name] is not None: sys.modules[name]=previous[name]
        importlib.invalidate_caches()
