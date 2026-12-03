"""Bounded local Alpine v1/v2 input sealing/installation. Hosted activation stays disabled.

An expected digest is an external input, never permission derived from payloads.
No producer callbacks, rating arithmetic, fitting, prediction or publication.
"""
from __future__ import annotations
import argparse
import contextlib
import ctypes
import gzip
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import shutil
import stat
import sys
import tarfile
import tempfile
import time

PREFIX = 'nordicnumbers.alpine-'
JSON_LIMIT = 16 * 1024**2
ARCHIVE_LIMIT = 256 * 1024**2
EXPANDED_LIMIT = 256 * 1024**2
MEMBER_LIMIT = 64 * 1024**2
MEMBER_COUNT = 4096
CHUNK = 1024**2
WALL_SECONDS = 180
CATEGORIES = {'personal_metadata', 'derived_ratings', 'workstation_provenance', 'original_source_proof'}
REFERENCES = {'references/men_chrono.csv', 'references/ladies_chrono.csv',
              'references/all_men_scrape.csv', 'references/all_ladies_scrape.csv'}
BUNDLE_KEYS = {'K_receipt','archive_init_decisions','archive_init_evidence','archive_init_metadata',
 'archive_init_policy','archive_init_proposals','attempt','checkpoint','checkpoint_scope_policy',
 'checkpoint_selection_complete_scope_policy','checkpoint_selection_complete_stream_diagnostic',
 'checkpoint_selection_evidence_manifest','checkpoint_selection_personal_evidence_review',
 'checkpoint_selection_policy','checkpoint_selection_proof','checkpoint_selection_root_stream_policy',
 'checkpoint_selection_tie_evidence','classified_performance','event_registry','identity_map',
 'ladies_classified_history','latest_rating_state','men_classified_history','observations',
 'rating_transitions','state_coverage','stream_checkpoint_evidence','stream_checkpoint_metadata',
 'stream_checkpoint_policy','stream_checkpoint_proposal',
 *('identity_reconciliation_'+n for n in ('policy','root_decision','evidence_manifest',
 'personal_decisions','personal_review','root_personal_review','metadata'))}
RUNTIME = ('pipelines/alpine_hosted_inputs.py','pipelines/alpine_release_stage.py','pipelines/alpine_portable_inputs.py',
 'pipelines/resources/alpine_portable/role-definitions.json','pipelines/alpine_feature_state.py',
 'pipelines/alpine_archive_authority.py','pipelines/alpine_stream_authority.py',
 'pipelines/alpine_selection_authority.py','pipelines/alpine_reconciliation_authority.py',
 'pipelines/resources/alpine_reconciliation/witness-transport.json',
 'pipelines/resources/alpine_reconciliation/semantic-obligations.json',
 'pipelines/resources/alpine_reconciliation/authority-control-inventory.json',
 'content/post/shared/alpine_feature_state.R',
 'pipelines/alpine_shadow_runner.py','.github/workflows/alpine-production-shadow.yml',
 'pipelines/historical_xc_benchmark.py')

class InputError(ValueError):
    pass

def require(ok, message):
    if not ok: raise InputError(message)

def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(',', ':'), ensure_ascii=False, allow_nan=False).encode()

def sha(raw): return hashlib.sha256(raw).hexdigest()

def fields(value, names):
    require(type(value) is dict and set(value) == set(names), 'unknown/missing object fields')

def digest(value):
    require(type(value) is str and re.fullmatch('[0-9a-f]{64}', value) is not None, 'invalid digest type/value')
    return value

def number(value, maximum):
    require(type(value) is int and 0 <= value <= maximum, 'invalid integer size/budget')
    return value

def rel(value):
    require(type(value) is str and re.fullmatch(r'(bundle|references)/[A-Za-z0-9][A-Za-z0-9._-]*(/[A-Za-z0-9][A-Za-z0-9._-]*)*', value), 'unsafe/unregistered payload path')
    return value

@contextlib.contextmanager
def source(path):
    path = Path(path)
    require(not path.is_symlink(), 'symlink source rejected')
    fd = os.open(path, os.O_RDONLY | getattr(os, 'O_NOFOLLOW', 0) | getattr(os, 'O_NONBLOCK', 0))
    with os.fdopen(fd, 'rb') as handle:
        require(stat.S_ISREG(os.fstat(handle.fileno()).st_mode) and os.fstat(handle.fileno()).st_nlink<=1, 'nonregular/hardlinked source rejected')
        yield handle

def snapshot(path, expected=None):
    with source(path) as h: raw = h.read(JSON_LIMIT+1)
    require(len(raw) <= JSON_LIMIT, 'JSON snapshot budget exceeded')
    if expected is not None: require(sha(raw) == digest(expected), 'consumed JSON snapshot digest mismatch')
    def pairs(items):
        obj = {}
        for k,v in items:
            require(k not in obj, 'duplicate JSON key'); obj[k] = v
        return obj
    def finite(value):
        result=float(value);require(math.isfinite(result),'nonfinite JSON number');return result
    try: value = json.loads(raw.decode('utf-8'), object_pairs_hook=pairs, parse_float=finite, parse_constant=lambda x: (_ for _ in ()).throw(InputError('nonfinite JSON')))
    except (UnicodeError, json.JSONDecodeError) as exc: raise InputError('invalid JSON snapshot') from exc
    return value, sha(raw)

def write_new(path, raw):
    fd=os.open(path,os.O_WRONLY|os.O_CREAT|os.O_EXCL|getattr(os,'O_NOFOLLOW',0),0o600)
    with os.fdopen(fd,'wb') as handle:handle.write(raw)


def hash_file(path, limit=ARCHIVE_LIMIT):
    total = 0; h = hashlib.sha256()
    with source(path) as f:
        while raw := f.read(CHUNK):
            total += len(raw); require(total <= limit, 'file budget exceeded'); h.update(raw)
    return h.hexdigest(), total

def runtime_sha256():
    root = Path(__file__).resolve().parents[1]
    return sha(canonical({p:hash_file(root/p)[0] for p in RUNTIME}))

def bindings(value):
    fields(value, ('candidate_acceptance_sha256','selection_receipt_sha256','producer_source_sha256'))
    for v in value.values(): digest(v)

def permit(path, expected, action, subject, candidate, output):
    value, _ = snapshot(path, expected)
    fields(value, ('schema_id','issuer','action','subject_sha256','candidate_manifest_sha256','runtime_sha256',
                   'publication_authorized','production_activation_authorized','model_execution_authorized','output_root','expires_at'))
    require(value['schema_id'] == PREFIX+'local-input-permit/v1' and value['issuer'] == 'root' and value['action'] == action,
            'wrong external permit role/action')
    require(value['subject_sha256'] == digest(subject) and value['candidate_manifest_sha256'] == digest(candidate)
            and value['runtime_sha256'] == runtime_sha256(), 'stale/mismatched permit subject/runtime')
    require(all(value[k] is False for k in ('publication_authorized','production_activation_authorized','model_execution_authorized')),
            'local input permit must not authorize publication/activation/models')
    require(type(value['output_root']) is str and Path(value['output_root']).is_absolute()
            and value['output_root']==str(Path(output).absolute()),'permit output mismatch')
    live(value)
    return value

def live(value):
    from datetime import datetime,timezone
    require(type(value['expires_at']) is str,'invalid permit expiry')
    try:expiry=datetime.fromisoformat(value['expires_at'])
    except ValueError as exc:raise InputError('invalid permit expiry') from exc
    require(expiry.tzinfo is not None and expiry>datetime.now(timezone.utc),'expired/naive permit')


def payload_manifest(value):
    if type(value) is dict and value.get('schema_id') == PREFIX+'payload-manifest/v2':
        from pipelines import alpine_portable_inputs as portable
        return portable.payload_manifest(value)
    fields(value, ('schema_id','bundle_manifest_sha256','inventory_sha256','selection_acceptance_sha256','source_bindings','members'))
    require(value['schema_id'] == PREFIX+'payload-manifest/v1', 'unsupported payload manifest')
    digest(value['bundle_manifest_sha256']); digest(value['inventory_sha256']);digest(value['selection_acceptance_sha256']);bindings(value['source_bindings'])
    members = value['members']; require(type(members) is list and 0 < len(members) <= MEMBER_COUNT, 'payload count budget')
    lookup = {}; total = 0
    for m in members:
        fields(m, ('path','bytes','sha256','content_categories'))
        name = rel(m['path']); require(name not in lookup, 'duplicate payload path')
        number(m['bytes'], MEMBER_LIMIT); digest(m['sha256']); total += m['bytes']
        require(type(m['content_categories']) is list and bool(m['content_categories']) and all(type(x) is str for x in m['content_categories']) and len(set(m['content_categories'])) == len(m['content_categories'])
                and set(m['content_categories']) <= CATEGORIES, 'missing/unknown publication content inventory')
        lookup[name] = m
    require(not any('/'.join(name.split('/')[:i]) in lookup for name in lookup for i in range(1,len(name.split('/')))), 'colliding file/directory paths')
    require(total <= EXPANDED_LIMIT and REFERENCES <= lookup.keys() and 'bundle/manifest.json' in lookup, 'incomplete/oversize payload')
    return lookup

def bundle_paths(m):
    require(type(m) is dict,'invalid bundle manifest type')
    require(m.get('schema_version') == 'nordicnumbers.alpine-repair-bundle/v1' and type(m.get('files')) is dict,
            'unsupported candidate bundle')
    require(set(m['files']) <= BUNDLE_KEYS, 'unknown bundle logical member requires review')
    names = ['bundle/manifest.json']
    for item in m['files'].values():
        require(type(item) is dict and type(item.get('path')) is str, 'invalid bundle member')
        name = rel('bundle/'+item['path']); names.append(name)
    require(len(names) == len(set(names)), 'duplicate bundle member paths')
    return set(names) | REFERENCES

def selection_dependency(value, receipt_sha, candidate_sha):
    fields(value,('receipt_path','acceptance_path','acceptance_sha256'))
    for k in ('receipt_path','acceptance_path'):require(type(value[k]) is str and Path(value[k]).is_absolute(),'explicit selection dependency path required')
    receipt,_=snapshot(value['receipt_path'],digest(receipt_sha))
    acceptance,pin=snapshot(value['acceptance_path'],digest(value['acceptance_sha256']))
    fields(acceptance,('issuer','phase','controller_returncode','manifest_sha256','selection_receipt_sha256','index_sha256'))
    require(acceptance['issuer']=='root' and acceptance['phase']=='isolated_selection_receipt_accepted'
            and type(acceptance['controller_returncode']) is int and acceptance['controller_returncode']==0,
            'selection needs independent successful root acceptance, not receipt-only success')
    require(acceptance['manifest_sha256']==candidate_sha and acceptance['selection_receipt_sha256']==receipt_sha,
            'selection acceptance subject mismatch')
    require(type(receipt) is dict and receipt.get('candidate_manifest_sha256')==candidate_sha and receipt.get('outcome')=='selected_observed_quiescent'
            and receipt.get('preservation_verified') is True and receipt.get('production_selection') is False
            and receipt.get('installation_or_activation') is False and receipt.get('failure') is None,'selection not accepted/quiescent')
    guard=receipt.get('guard');require(type(guard) is dict and type(guard.get('returncode')) is int and guard['returncode']==0
            and guard.get('termination_reason') is None,'selection guard failed')
    cleanup=guard.get('cleanup');require(type(cleanup) is dict and cleanup.get('termination_confirmed') is True
            and cleanup.get('remaining_active_pids')==[],'selection containment uncertain')
    index=receipt.get('index_after');require(type(index) is dict and index.get('state')=='file'
            and digest(acceptance['index_sha256'])==index.get('sha256') and type(index.get('bytes_hex')) is str,'selected index binding mismatch')
    try:raw=bytes.fromhex(index['bytes_hex'])
    except ValueError as exc:raise InputError('invalid selected index bytes') from exc
    require(sha(raw)==index['sha256'],'selected index consumed bytes mismatch')
    return pin


def inventory(path, expected):
    value, actual = snapshot(path, expected)
    if type(value) is dict and value.get('schema_id') == PREFIX+'publication-inventory/v2':
        from pipelines import alpine_portable_inputs as portable
        return portable.inventory(value,actual)
    fields(value, ('schema_id','bundle_manifest_sha256','source_bindings','members','selection_dependency'))
    require(value['schema_id'] == PREFIX+'publication-inventory/v1', 'publication inventory not ready/unsupported')
    bindings(value['source_bindings'])
    accepted_selection=selection_dependency(value['selection_dependency'],value['source_bindings']['selection_receipt_sha256'],digest(value['bundle_manifest_sha256']))
    members = value['members']; require(type(members) is list, 'invalid inventory members')
    public = []; sources = {}
    for m in members:
        fields(m, ('path','source_path','bytes','sha256','content_categories'))
        require(type(m['source_path']) is str and Path(m['source_path']).is_absolute(), 'explicit absolute source required')
        rel(m['path']); require(m['path'] not in sources, 'duplicate inventory source')
        sources[m['path']] = Path(m['source_path']); public.append({k:v for k,v in m.items() if k != 'source_path'})
    pm = dict(schema_id=PREFIX+'payload-manifest/v1', bundle_manifest_sha256=value['bundle_manifest_sha256'],
              inventory_sha256=actual, selection_acceptance_sha256=accepted_selection, source_bindings=value['source_bindings'], members=public)
    lookup = payload_manifest(pm)
    candidate, _ = snapshot(sources['bundle/manifest.json'], value['bundle_manifest_sha256'])
    require(not any(k.startswith('identity_reconciliation_') for k in candidate['files']),
            'reconciliation bundles require portable v2; no ambient-proof v1 fallback')
    require(set(lookup) == bundle_paths(candidate), 'inventory differs from exact bundle + four proof files')
    require(pm['source_bindings']['producer_source_sha256']==digest(candidate.get('source_code_sha256')), 'candidate producer source binding mismatch')
    base = sources['bundle/manifest.json'].parent.resolve()
    for name,p in sources.items():
        if name.startswith('bundle/'):
            require(p.resolve() == (base / name.removeprefix('bundle/')).resolve() and not p.is_symlink(), 'bundle source relocation/escape')
    for item in candidate['files'].values():
        require(lookup['bundle/'+item['path']]['sha256'] == item['sha256'], 'inventory/candidate hash disagreement')
    return pm, sources

def private_parent(path):
    path = Path(path)
    # Walk ancestors before mkdir: never traverse a supplied symlink.
    require(not any(p.is_symlink() for p in (path, *path.parents)), 'symlink installation/output ancestor')
    path.mkdir(parents=True, exist_ok=True, mode=0o700)
    st = path.stat()
    require(st.st_uid == os.geteuid() and st.st_mode & 0o022 == 0, 'output parent must be owned and nonshared')
    return path

def promote(stage, target):
    """Same-filesystem atomic no-replace directory promotion, or fail closed."""
    libc=ctypes.CDLL(None,use_errno=True)
    if sys.platform=='darwin':
        fn=libc.renamex_np;fn.argtypes=[ctypes.c_char_p,ctypes.c_char_p,ctypes.c_uint]
        result=fn(os.fsencode(stage),os.fsencode(target),4) # RENAME_EXCL
    elif sys.platform.startswith('linux') and hasattr(libc,'renameat2'):
        fn=libc.renameat2;fn.argtypes=[ctypes.c_int,ctypes.c_char_p,ctypes.c_int,ctypes.c_char_p,ctypes.c_uint]
        result=fn(-100,os.fsencode(stage),-100,os.fsencode(target),1) # RENAME_NOREPLACE
    else:raise InputError('atomic no-replace promotion unsupported on this platform')
    if result!=0:raise InputError('atomic no-replace promotion failed: '+os.strerror(ctypes.get_errno()))


class HashedReader:
    def __init__(self, handle, deadline): self.handle=handle; self.h=hashlib.sha256(); self.count=0; self.deadline=deadline
    def read(self, n):
        require(time.monotonic()<self.deadline, 'package wall deadline exceeded')
        data=self.handle.read(n); self.h.update(data); self.count+=len(data)
        require(time.monotonic()<self.deadline, 'package wall deadline exceeded');return data

def package(inventory_path, inventory_sha, permit_path, permit_sha, output):
    deadline=time.monotonic()+WALL_SECONDS
    pm, sources = inventory(inventory_path, inventory_sha)
    auth=permit(permit_path, permit_sha, 'package-inputs-only', inventory_sha, pm['bundle_manifest_sha256'],output)
    output = Path(output).absolute(); parent = private_parent(output.parent)
    require(not output.exists() and not output.is_symlink(), 'output exists; no overwrite')
    require(all(not output.resolve().is_relative_to(p.parent.resolve()) for p in sources.values()), 'output inside source inputs')
    require(shutil.disk_usage(parent).free >= ARCHIVE_LIMIT+512*1024**2,'insufficient storage reserve for packaging')
    with tempfile.TemporaryDirectory(prefix='.alpine-package-', dir=parent) as temp:
        stage = Path(temp); archive = stage/'inputs.tar.gz'; pmbytes = canonical(pm)
        require(len(pmbytes) <= JSON_LIMIT, 'payload manifest JSON budget')
        with archive.open('wb') as raw, gzip.GzipFile(fileobj=raw, mode='wb', filename='', mtime=0) as gz:
            with tarfile.open(fileobj=gz, mode='w', format=tarfile.USTAR_FORMAT) as tar:
                def add(name, n, reader):
                    header=tarfile.TarInfo(name);header.size=n;header.mode=0o444;header.mtime=0
                    tar.addfile(header, reader)
                add('payload-manifest.json',len(pmbytes),io.BytesIO(pmbytes))
                for m in sorted(pm['members'],key=lambda x:x['path']):
                    with source(sources[m['path']]) as handle:
                        reader=HashedReader(handle,deadline);add(m['path'],m['bytes'],reader)
                        require(not reader.read(1) and reader.count==m['bytes'] and reader.h.hexdigest()==m['sha256'], 'source changed/incorrect consumed payload bytes')
                    require(raw.tell() <= ARCHIVE_LIMIT, 'compressed archive budget')
        ah,n=hash_file(archive)
        v2=pm['schema_id']==PREFIX+'payload-manifest/v2'
        receipt={'schema_id':PREFIX+'detached-archive-receipt/'+('v2' if v2 else 'v1'),'archive_sha256':ah,'archive_bytes':n,
                 'payload_manifest_sha256':sha(pmbytes),'bundle_manifest_sha256':pm['bundle_manifest_sha256'],
                 'inventory_sha256':pm['inventory_sha256'],'selection_acceptance_sha256':pm['selection_acceptance_sha256'],'source_bindings':pm['source_bindings'],
                 'root_packaging_permit_sha256':digest(permit_sha),'packaging_runtime_sha256':auth['runtime_sha256']}
        if v2: receipt['portable_map_sha256']=pm['portable_map_sha256']
        (stage/'archive-receipt.json').write_bytes(canonical(receipt))
        require(not output.exists(), 'concurrent output; no overwrite')
        require(time.monotonic()<deadline, 'package wall deadline exceeded')
        live(auth);require(runtime_sha256()==auth['runtime_sha256'],'runtime changed during packaging')
        promote(stage,output)

    return receipt

def archive_receipt(value):
    if type(value) is dict and value.get('schema_id') == PREFIX+'detached-archive-receipt/v2':
        from pipelines import alpine_portable_inputs as portable
        return portable.archive_receipt(value)
    fields(value, ('schema_id','archive_sha256','archive_bytes','payload_manifest_sha256',
                   'bundle_manifest_sha256','inventory_sha256','selection_acceptance_sha256','source_bindings','root_packaging_permit_sha256','packaging_runtime_sha256'))
    require(value['schema_id']==PREFIX+'detached-archive-receipt/v1', 'unsupported detached receipt')
    for k in ('archive_sha256','payload_manifest_sha256','bundle_manifest_sha256','inventory_sha256','selection_acceptance_sha256','root_packaging_permit_sha256','packaging_runtime_sha256'):digest(value[k])
    number(value['archive_bytes'],ARCHIVE_LIMIT);bindings(value['source_bindings'])

def _extract(handle, stage, receipt, deadline):
    # Restricted USTAR parser: tarfile must not consume PAX/GNU sparse metadata before a guard.
    used=0
    def read(n):
        nonlocal used
        require(time.monotonic()<deadline, 'install wall deadline exceeded')
        require(used+n<=EXPANDED_LIMIT+JSON_LIMIT+MEMBER_COUNT*1024+10240, 'decompression budget exceeded')
        raw=handle.read(n);used+=len(raw);require(len(raw)==n,'truncated tar stream');return raw
    def header():
        raw=read(512)
        if raw==b'\0'*512:return None
        try:h=tarfile.TarInfo.frombuf(raw,'utf-8','strict')
        except (tarfile.TarError,ValueError,UnicodeError) as exc:raise InputError('invalid tar header') from exc
        require(raw[257:263]==b'ustar\0' and raw[263:265]==b'00' and h.type in (tarfile.REGTYPE,tarfile.AREGTYPE)
                and not h.linkname and h.sparse is None, 'unsupported/link/special tar member')
        return h
    first=header();require(first is not None and first.name=='payload-manifest.json', 'internal manifest must be first')
    number(first.size,JSON_LIMIT);pmraw=read(first.size)
    require(sha(pmraw)==receipt['payload_manifest_sha256'],'payload manifest digest mismatch')
    # Parse the exact hashed bytes using the same duplicate/nonfinite policy.
    internal=stage/'payload-manifest.json';internal.write_bytes(pmraw)
    pm,_=snapshot(internal,receipt['payload_manifest_sha256']);require(pmraw==canonical(pm),'noncanonical internal payload manifest');lookup=payload_manifest(pm)
    v2=receipt['schema_id']==PREFIX+'detached-archive-receipt/v2'
    require(pm['schema_id']==PREFIX+'payload-manifest/'+('v2' if v2 else 'v1'),'transport version mismatch')
    if v2: require(pm['portable_map_sha256']==receipt['portable_map_sha256'],'detached/internal map mismatch')
    require(pm['bundle_manifest_sha256']==receipt['bundle_manifest_sha256'] and pm['inventory_sha256']==receipt['inventory_sha256']
            and pm['source_bindings']==receipt['source_bindings'] and pm['selection_acceptance_sha256']==receipt['selection_acceptance_sha256'], 'detached/internal binding mismatch')
    require(read((-first.size)%512)==b'\0'*((-first.size)%512),'nonzero tar padding')
    seen=set()
    while (h:=header()) is not None:
        if v2:
            from pipelines.alpine_portable_inputs import rel as payload_rel
        else: payload_rel=rel
        name=payload_rel(h.name);require(name in lookup and name not in seen,'unregistered/duplicate extracted member');seen.add(name)
        expected=lookup[name];require(type(h.size) is int and h.size==expected['bytes'],'member size mismatch')
        target=stage/name;target.parent.mkdir(parents=True,exist_ok=True,mode=0o700);hasher=hashlib.sha256();remaining=h.size
        with target.open('xb') as out:
            while remaining:
                raw=read(min(CHUNK,remaining));out.write(raw);hasher.update(raw);remaining-=len(raw)
        require(hasher.hexdigest()==expected['sha256'],'extracted member digest mismatch')
        require(read((-h.size)%512)==b'\0'*((-h.size)%512),'nonzero member padding')
    require(read(512)==b'\0'*512 and seen==set(lookup),'incomplete archive/end markers')
    tail=handle.read(10241);require(len(tail)<=10240 and not tail.strip(b'\0'),'extra/nonzero tar tail')
    candidate,_=snapshot(stage/'bundle/manifest.json',receipt['bundle_manifest_sha256'])
    if v2:
        from pipelines import alpine_portable_inputs as portable
        proof,_=snapshot(stage/portable.MAP_NAME,receipt['portable_map_sha256'])
        require(set(lookup)==portable.expected_paths(candidate,portable.parse_map(proof,receipt['bundle_manifest_sha256'])),
                'installed payload differs from exact portable closure')
    else:
        require(not any(k.startswith('identity_reconciliation_') for k in candidate['files']), 'portable v2 required; no v1 downgrade')
        require(set(lookup)==bundle_paths(candidate),'installed payload differs from registered bundle')
    return pm

def validate_installed(stage, candidate_sha, portable_map_sha=None):
    from pipelines import alpine_feature_state as f
    if portable_map_sha is not None:
        from pipelines import alpine_portable_inputs as portable
        resolved=portable.resolve_proof_inputs(stage,candidate_sha,portable_map_sha,runtime_sha256())
        with portable.source_environment(resolved):
            m,_,cp,tr,cl=f.read_bundle(stage/'bundle/manifest.json',resolved['archive_references'],resolved['stream_histories'],candidate_sha)
        return {'checkpoints':len(cp),'transitions':sum(map(len,tr.values())),'classified':len(cl),
                'causal_prefix_certified':m['causal_prefix_certified'],'portable_proofs':resolved['validation_receipt']}
    candidate,_=snapshot(stage/'bundle/manifest.json',candidate_sha)
    require(not any(k.startswith('identity_reconciliation_') for k in candidate['files']), 'portable map required for reconciliation bundle')
    histories={'M':stage/'references/men_chrono.csv','L':stage/'references/ladies_chrono.csv'}
    archives={'M':stage/'references/all_men_scrape.csv','L':stage/'references/all_ladies_scrape.csv'}
    m,_,cp,tr,cl=f.read_bundle(stage/'bundle/manifest.json',archives,histories,candidate_sha)
    return {'checkpoints':len(cp),'transitions':sum(map(len,tr.values())),'classified':len(cl),
            'causal_prefix_certified':m['causal_prefix_certified']}

def verify_tree(stage, pm, manifest_sha):
    lookup=payload_manifest(pm);expected=set(lookup)|{'payload-manifest.json'};actual=set()
    for p in stage.rglob('*'):
        require(not p.is_symlink() and (p.is_file() or p.is_dir()),'unsafe installed filesystem entry')
        if p.is_file():
            name=p.relative_to(stage).as_posix();actual.add(name)
            want={'sha256':manifest_sha,'bytes':len(canonical(pm))} if name=='payload-manifest.json' else lookup.get(name)
            require(want is not None and hash_file(p,MEMBER_LIMIT)==(want['sha256'],want['bytes']),'installed payload changed during validation')
    require(actual==expected,'unregistered/incomplete installed tree')


def guarded_validate(stage, candidate_sha, portable_map_sha=None):
    from pipelines.historical_xc_benchmark import run_guarded
    output=stage/'validation-result.json';log_path=stage/'validation.log'
    with log_path.open('wb') as log:
        command=[sys.executable,'-B','-m','pipelines.alpine_hosted_inputs','validate-local',
            '--root',str(stage),'--bundle-sha256',candidate_sha,'--report',str(output)]
        if portable_map_sha is not None: command+=['--portable-map-sha256',portable_map_sha]
        env={k:v for k,v in os.environ.items() if k not in ('NORDIC_ALPINE_RECONCILIATION_CONTROLS','NORDIC_ALPINE_RECONCILIATION_WITNESSES')}
        resource=run_guarded(command,log,
            env={**env,'OMP_NUM_THREADS':'1','OPENBLAS_NUM_THREADS':'1','MKL_NUM_THREADS':'1'},
            wall_seconds=120,memory_bytes=1024**3)
    require(resource['returncode']==0 and resource['termination_reason'] is None and resource['cleanup']['termination_confirmed'],
            'bounded no-fit consumer validation failed')
    result,_=snapshot(output)
    output.unlink();log_path.unlink()
    return {'consumer':result,'resources':resource}


def install(archive, receipt_path, receipt_sha, permit_path, permit_sha, install_root):
    deadline=time.monotonic()+WALL_SECONDS
    receipt,actual=snapshot(receipt_path,receipt_sha);archive_receipt(receipt)
    auth=permit(permit_path,permit_sha,'install-inputs-only',actual,receipt['bundle_manifest_sha256'],install_root)
    root=private_parent(Path(install_root).absolute());target=root/receipt['bundle_manifest_sha256']
    require(not target.exists() and not target.is_symlink(),'installed target exists; no overwrite/reuse without review')
    require(shutil.disk_usage(root).free >= EXPANDED_LIMIT+JSON_LIMIT+512*1024**2,'insufficient storage reserve for installation')
    # Hash the same descriptor later consumed, retaining ownership against replacement.
    with source(archive) as stream:
        h=hashlib.sha256();n=0
        while raw:=stream.read(CHUNK):n+=len(raw);require(n<=ARCHIVE_LIMIT,'archive budget');h.update(raw)
        require(n==receipt['archive_bytes'] and h.hexdigest()==receipt['archive_sha256'],'archive bytes mismatch')
        stream.seek(0)
        with tempfile.TemporaryDirectory(prefix='.alpine-install-',dir=root) as temp:
            stage=Path(temp)
            with gzip.GzipFile(fileobj=stream,mode='rb') as gz:pm=_extract(gz,stage,receipt,deadline)
            # Detect in-place source writes as well as pathname replacement.
            stream.seek(0);again=hashlib.sha256();n2=0
            while raw:=stream.read(CHUNK):n2+=len(raw);require(n2<=ARCHIVE_LIMIT,'archive recheck budget');again.update(raw)
            require(again.hexdigest()==receipt['archive_sha256'] and n2==n,'archive changed during consumption')
            v2=receipt['schema_id']==PREFIX+'detached-archive-receipt/v2'
            result=(guarded_validate(stage,receipt['bundle_manifest_sha256'],receipt['portable_map_sha256'])
                    if v2 else guarded_validate(stage,receipt['bundle_manifest_sha256']))
            require(type(result) is dict,'missing structural validation receipt')
            verify_tree(stage,pm,receipt['payload_manifest_sha256'])
            record={'schema_id':PREFIX+'local-installation-receipt/'+('v2' if v2 else 'v1'),'archive_receipt_sha256':actual,
                    'archive_sha256':receipt['archive_sha256'],'bundle_manifest_sha256':receipt['bundle_manifest_sha256'],
                    'runtime_sha256':auth['runtime_sha256'],'root_installation_permit_sha256':digest(permit_sha),
                    'packaging_runtime_sha256':receipt['packaging_runtime_sha256'],'validation':result,'activation':False,'publication':False}
            if v2: record['portable_map_sha256']=receipt['portable_map_sha256']
            (stage/'installation-receipt.json').write_bytes(canonical(record))
            require(time.monotonic()<deadline, 'install wall deadline exceeded')
            live(auth);require(runtime_sha256()==auth['runtime_sha256'],'runtime changed during installation')
            promote(stage,target)

    return target,record

def check_release_url(value):
    require(type(value) is str and re.fullmatch(r'https://github\.com/syverjohansen/ski/releases/download/[A-Za-z0-9][A-Za-z0-9._-]*/[A-Za-z0-9][A-Za-z0-9._-]*\.tar\.gz',value)
            and '/latest/' not in value, 'only exact versioned existing-Ski release asset URLs supported')
    return value

def validate_control(control_path,control_sha,authority_path,authority_sha,locator_path,locator_sha):
    """Structural external authority binding only; NOT actual field eligibility."""
    c,ch=snapshot(control_path,control_sha);a,ah=snapshot(authority_path,authority_sha);l,_=snapshot(locator_path,locator_sha)
    fields(c,('schema_id','mode','archive_url','archive_sha256','archive_receipt_sha256','payload_manifest_sha256',
              'bundle_manifest_sha256','runtime_files_sha256','target_events','valid_logical_dates','freshness_receipt_sha256'))
    fields(a,('schema_id','issuer','control_body_sha256','archive_receipt_sha256','bundle_manifest_sha256'))
    fields(l,('schema_id','control_body_sha256','root_authority_sha256','previous_locator_sha256'))
    require(c['schema_id']==PREFIX+'daily-control-body/v1' and c['mode']=='state-v1' and
            a['schema_id']==PREFIX+'root-daily-authority/v1' and a['issuer']=='root' and
            l['schema_id']==PREFIX+'deployment-locator/v1','wrong control/authority/locator role')
    for obj,keys in ((c,('archive_sha256','archive_receipt_sha256','payload_manifest_sha256','bundle_manifest_sha256','freshness_receipt_sha256')),
                     (a,('control_body_sha256','archive_receipt_sha256','bundle_manifest_sha256')),
                     (l,('control_body_sha256','root_authority_sha256'))):
        for k in keys:digest(obj[k])
    require(l['previous_locator_sha256'] is None or type(l['previous_locator_sha256']) is str,'invalid rollback predecessor')
    if l['previous_locator_sha256'] is not None:digest(l['previous_locator_sha256'])
    require(a['control_body_sha256']==ch==l['control_body_sha256'] and l['root_authority_sha256']==ah and
            a['archive_receipt_sha256']==c['archive_receipt_sha256'] and a['bundle_manifest_sha256']==c['bundle_manifest_sha256'],
            'external authority/control cross-hash mismatch')
    check_release_url(c['archive_url'])
    root=Path(__file__).resolve().parents[1]
    require(type(c['runtime_files_sha256']) is dict and set(c['runtime_files_sha256'])==set(RUNTIME),'incomplete runtime allowlist')
    for name,h in c['runtime_files_sha256'].items():require(digest(h)==hash_file(root/name)[0],'stale runtime file')
    for k in ('target_events','valid_logical_dates'):
        require(type(c[k]) is list and bool(c[k]) and all(type(v) is str and v for v in c[k]) and len(set(c[k]))==len(c[k]),'empty/invalid target envelope')
    require(all(re.fullmatch(r'FIS:AL:race:[0-9]+:final:[ML]',v) for v in c['target_events']),'invalid event identity')
    from datetime import date
    try:
        for v in c['valid_logical_dates']:require(date.fromisoformat(v).isoformat()==v,'invalid logical date')
    except ValueError as exc:raise InputError('invalid logical date') from exc
    return {'control_sha256':ch,'authority_sha256':ah,'structural_binding_only':True,'actual_field_eligibility':False,'hosted_activation':False}


def resolve_hosted(config_path, logical_date):
    value,pin=snapshot(config_path)
    fields(value,('schema_id','mode','terminal_state_coverage','state_control'))
    require(value['schema_id']==PREFIX+'hosted-input-deployment/v1','unsupported hosted deployment')
    # No real-field/freshness/acquisition adapter is approved. A config-only flip cannot activate.
    require(value['mode']=='legacy-classified' and value['terminal_state_coverage'] is False and value['state_control'] is None,
            'state activation disabled: actual field/freshness/acquisition authority requires separate source review')
    require(type(logical_date) is str and re.fullmatch(r'\d{4}-\d{2}-\d{2}',logical_date),'invalid logical date')
    from datetime import date
    try:require(date.fromisoformat(logical_date).isoformat()==logical_date,'invalid logical date')
    except ValueError as exc:raise InputError('invalid logical date') from exc
    return {'schema_id':PREFIX+'hosted-input-resolution/v1','mode':'legacy-classified',
            'terminal_state_coverage':False,'deployment_config_sha256':pin,'logical_date':logical_date,
            'runtime_sha256':runtime_sha256(),'activation':False}

def main():
    parser=argparse.ArgumentParser(description=__doc__);sub=parser.add_subparsers(dest='command',required=True)
    for name in ('package','install'):
        p=sub.add_parser(name);p.add_argument('--permit',required=True);p.add_argument('--permit-sha256',required=True)
        if name=='package':p.add_argument('--inventory',required=True);p.add_argument('--inventory-sha256',required=True);p.add_argument('--output',required=True)
        else:p.add_argument('--archive',required=True);p.add_argument('--receipt',required=True);p.add_argument('--receipt-sha256',required=True);p.add_argument('--output',required=True)
    p=sub.add_parser('validate-local');p.add_argument('--root',required=True);p.add_argument('--bundle-sha256',required=True);p.add_argument('--portable-map-sha256');p.add_argument('--report',required=True)
    p=sub.add_parser('resolve-hosted');p.add_argument('--config',required=True);p.add_argument('--logical-date',required=True);p.add_argument('--report',required=True)
    args=parser.parse_args()
    if args.command=='package':result=package(args.inventory,args.inventory_sha256,args.permit,args.permit_sha256,args.output)
    elif args.command=='install':
        _,result=install(args.archive,args.receipt,args.receipt_sha256,args.permit,args.permit_sha256,args.output)
    elif args.command=='validate-local':
        result=validate_installed(Path(args.root),digest(args.bundle_sha256),digest(args.portable_map_sha256) if args.portable_map_sha256 else None);report=Path(args.report);require(not report.exists(),'validation receipt exists');write_new(report,canonical(result))
    else:
        result=resolve_hosted(args.config,args.logical_date)
        report=Path(args.report);report.parent.mkdir(parents=True,exist_ok=True);require(not report.exists(),'resolution receipt already exists');write_new(report,canonical(result))
    print(json.dumps(result,sort_keys=True))

if __name__=='__main__':main()
