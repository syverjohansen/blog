"""Finite v2 proof transport. No authority generation, producer calls or activation."""
from __future__ import annotations
import codecs
from contextlib import contextmanager
import hashlib
import json
import os
from pathlib import Path
import re
import time
import zlib
from pipelines import alpine_hosted_inputs as h

RESOURCES=Path(__file__).parent/'resources/alpine_portable'
DEFINITIONS_SHA='1a04990c3feafead5e6942b5edfabbde06148f6982c51e2f12bc7f2290032180'
CANDIDATE_SHA='eea8808b808f9d1bb3f333c56034e07287d734017b1b88156f84f4405c18f9fd'
EXACT_BUNDLE_KEYS=frozenset(h.BUNDLE_KEYS)
INDEX_PATH='/Users/syverjohansen/.t3/projects/ski/candidate/alpine-current2027-existing-primary-v4-20261202/candidate-index.json'
INDEX_SHA='835c59c6117edecb73877665898e61fb186e175bd86889f0df0fdfd53803ca69'
REFERENCE_SHA={
 'references/men_chrono.csv':'3574cb4f12ff19fd16a5493ba43a433d7b76d851079a26b686f4165a3f625558',
 'references/ladies_chrono.csv':'bd77f212566c16d38fd4f15149a744c24cb1a212585315fc243a7a1e170c0657',
 'references/all_men_scrape.csv':'a005e87f15dbd4773a7f561d5f4237b607ac229d0c2aab514f0d6d31808505a9',
 'references/all_ladies_scrape.csv':'14fc851d7bb39ea4e5f08c577fa3da20fd9fe2a75b42577245ed8355761ac9b3'}
MAP_NAME='portable-proof-map.json'
EXECUTION_KEYS=('action_authority_sha256','context_sha256','controller_sha256','helper_sha256','review_receipt_sha256','index_sha256')
SELECTION_RECEIPT_KEYS=('schema_id','action','outcome','authority','context','controller_sha256','helper_sha256',
 'candidate_manifest_sha256','review_receipt_sha256','index_path','index_before','index_after','preservation_verified',
 'guard','failure','owned_work_started','release_consumed','retry_permitted','production_selection','installation_or_activation',
 'retained_ownership_paths','seal_contract')
MAP_KEYS=('schema_id','candidate_manifest_sha256','witness_transport_sha256','control_inventory_sha256','roles')
RECEIPT_KEYS=('schema_id','archive_sha256','archive_bytes','payload_manifest_sha256','portable_map_sha256',
 'bundle_manifest_sha256','inventory_sha256','selection_acceptance_sha256','source_bindings',
 'root_packaging_permit_sha256','packaging_runtime_sha256')

def rel(name):
 if name==MAP_NAME:return name
 if type(name) is str and re.fullmatch('proofs/sha256/[0-9a-f]{64}',name):return name
 return h.rel(name)

def execution(value):
 h.fields(value,EXECUTION_KEYS)
 for v in value.values():h.digest(v)

def definitions():
 from pipelines import alpine_reconciliation_authority as r
 value,_=h.snapshot(RESOURCES/'role-definitions.json',DEFINITIONS_SHA)
 h.require(value.get('role_count')==65 and value.get('witness_count')==24 and value.get('control_count')==41
           and value.get('embedded_count')==1,'wrong fixed role definition closure')
 defs=value['definitions'];lookup={(d['kind'],d['role']):d for d in defs}
 w=r.a.parse(r.resource('witness-transport.json',r.W_SHA));i=r.a.parse(r.resource('authority-control-inventory.json',r.RESOURCE_SHA['authority-control-inventory.json']))
 h.require(len(lookup)==len(defs)==65 and set(lookup)=={('witness',x) for x in w['exact_roles']}|{('control',x) for x in i['exact_roles']},'fixed role table mismatch')
 h.require(w['semantic_obligations_sha256']==r.D_SHA,'semantic/index control mismatch')
 r.resource('semantic-obligations.json',r.D_SHA)
 for key,d in lookup.items():
  want=next(x for x in w['witnesses'] if x['role']==key[1]) if key[0]=='witness' else i['controls'][key[1]]
  for field in ('sha256','bytes','media_type','encoding'):
   h.require(h.canonical(d[field])==h.canonical(want[field]),'fixed role metadata changed')
  if key[0]=='witness':
   for field in ('codec','decoded_bytes','decoded_sha256','compressed_limit','decoded_limit','media_type_applies_to'):
    h.require(h.canonical(d[field])==h.canonical(want[field]),'fixed witness bounds/media changed')
  else:h.require(d['max_bytes']==want['max_bytes'] and d['codec']=='identity' and d['decoded_bytes']==d['bytes'] and d['decoded_sha256']==d['sha256'],'control codec mismatch')
 return lookup

def parse_map(value,candidate_sha):
 from pipelines import alpine_reconciliation_authority as r
 h.fields(value,MAP_KEYS)
 h.require(value['schema_id']==h.PREFIX+'portable-proof-map/v1' and candidate_sha==CANDIDATE_SHA
           and value['candidate_manifest_sha256']==candidate_sha and value['witness_transport_sha256']==r.W_SHA
           and value['control_inventory_sha256']==r.RESOURCE_SHA['authority-control-inventory.json'],'unbound portable proof subjects')
 expected=definitions();rows=value['roles'];h.require(type(rows) is list and len(rows)==65,'incomplete role map')
 mapped={}
 for row in rows:
  h.fields(row,('kind','role','location'));key=(row['kind'],row['role'])
  h.require(key in expected and key not in mapped,'unknown/duplicate proof role')
  d=expected[key];loc=row['location'];h.fields(loc,('kind','path'))
  h.require(loc['kind']==d['resolution'] and type(loc['path']) is str and loc['path'] in d['allowed_paths'],'unregistered role alias')
  if d['embedded']:
   h.require(key==('control','embedded_semantic_control') and loc=={'kind':'runtime_resource','path':'pipelines/resources/alpine_reconciliation/semantic-obligations.json'},'embedded control cannot be overridden')
  else:rel(loc['path'])
  mapped[key]=(d,loc)
 h.require(set(mapped)==set(expected),'missing proof role')
 return mapped

def payload_manifest(value):
 h.fields(value,('schema_id','bundle_manifest_sha256','portable_map_sha256','inventory_sha256',
 'selection_acceptance_sha256','source_bindings','selection_execution','members'))
 h.require(value['schema_id']==h.PREFIX+'payload-manifest/v2' and value['bundle_manifest_sha256']==CANDIDATE_SHA,'unsupported v2 payload')
 for k in ('portable_map_sha256','inventory_sha256','selection_acceptance_sha256'):h.digest(value[k])
 h.bindings(value['source_bindings']);execution(value['selection_execution'])
 rows=value['members'];h.require(type(rows) is list and 0<len(rows)<=h.MEMBER_COUNT,'payload member count')
 lookup={};total=0
 for row in rows:
  h.fields(row,('path','bytes','sha256','content_categories'));name=rel(row['path']);h.require(name not in lookup,'duplicate payload name')
  h.number(row['bytes'],h.MEMBER_LIMIT);h.digest(row['sha256']);total+=row['bytes']
  cats=row['content_categories'];h.require(type(cats) is list and cats and all(type(c) is str for c in cats) and len(cats)==len(set(cats)) and set(cats)<=h.CATEGORIES,'invalid publication category')
  lookup[name]=row
 h.require(not any('/'.join(n.split('/')[:j]) in lookup for n in lookup for j in range(1,len(n.split('/')))),'colliding payload paths')
 h.require(total<=h.EXPANDED_LIMIT and h.REFERENCES<=lookup.keys() and {'bundle/manifest.json',MAP_NAME}<=lookup.keys(),'incomplete/oversize portable payload')
 h.require(lookup[MAP_NAME]['sha256']==value['portable_map_sha256'],'map/internal manifest binding mismatch')
 return lookup

def expected_paths(candidate,mapped):
 h.require(type(candidate.get('files')) is dict and set(candidate['files'])==EXACT_BUNDLE_KEYS,'missing/extra v2 candidate logical member')
 paths=h.bundle_paths(candidate)|{MAP_NAME}
 paths|={loc['path'] for d,loc in mapped.values() if not d['embedded']}
 return paths

def selection(value):
 h.fields(value,('schema_id','bundle_manifest_sha256','portable_map_sha256','source_bindings','members','selection_dependency','selection_execution'))
 execution(value['selection_execution']);expected=value['selection_execution']
 acceptance=h.selection_dependency(value['selection_dependency'],value['source_bindings']['selection_receipt_sha256'],value['bundle_manifest_sha256'])
 receipt,_=h.snapshot(value['selection_dependency']['receipt_path'],value['source_bindings']['selection_receipt_sha256'])
 h.fields(receipt,SELECTION_RECEIPT_KEYS)
 for key in ('authority','context'):
  h.fields(receipt[key],('path','sha256'));h.require(type(receipt[key]['path']) is str and bool(receipt[key]['path']),'missing selection provenance path')
 h.require(type(receipt['retained_ownership_paths']) is list and all(type(v) is str for v in receipt['retained_ownership_paths'])
           and type(receipt['seal_contract']) is str,'malformed selection provenance')
 h.require(receipt.get('schema_id')=='nordicnumbers.isolated-index-action-receipt/v1' and receipt.get('action')=='select'
           and receipt.get('owned_work_started') is True and receipt.get('release_consumed') is True and receipt.get('retry_permitted') is False,'incomplete selection action receipt')
 for field in ('controller_sha256','helper_sha256','review_receipt_sha256'):
  h.require(receipt.get(field)==expected[field],'selection execution source mismatch')
 for role,key in [('authority','action_authority_sha256'),('context','context_sha256')]:
  h.require(type(receipt.get(role)) is dict and receipt[role].get('sha256')==expected[key],'selection authority/context mismatch')
 h.require(receipt['index_after']['sha256']==expected['index_sha256']==INDEX_SHA and receipt.get('index_path')==INDEX_PATH
           and receipt.get('index_before',{}).get('state')=='absent','selection index/predecessor mismatch')
 return acceptance

def inventory(value,actual):
 h.require(value['schema_id']==h.PREFIX+'publication-inventory/v2' and value['bundle_manifest_sha256']==CANDIDATE_SHA,'unregistered v2 inventory subject')
 h.bindings(value['source_bindings']);acceptance=selection(value)
 sources={};public=[]
 for row in value['members']:
  h.fields(row,('path','source_path','bytes','sha256','content_categories'));name=rel(row['path'])
  h.require(name not in sources and type(row['source_path']) is str and Path(row['source_path']).is_absolute(),'invalid inventory source')
  sources[name]=Path(row['source_path']);public.append({k:v for k,v in row.items() if k!='source_path'})
 pm={k:value[k] for k in ('bundle_manifest_sha256','portable_map_sha256','source_bindings','selection_execution')}
 pm.update(schema_id=h.PREFIX+'payload-manifest/v2',inventory_sha256=actual,selection_acceptance_sha256=acceptance,members=public)
 lookup=payload_manifest(pm)
 candidate,_=h.snapshot(sources['bundle/manifest.json'],value['bundle_manifest_sha256'])
 proof,_=h.snapshot(sources[MAP_NAME],value['portable_map_sha256']);mapped=parse_map(proof,value['bundle_manifest_sha256'])
 h.require(set(lookup)==expected_paths(candidate,mapped),'inventory is not exact portable payload closure')
 h.require(value['source_bindings']['producer_source_sha256']==candidate.get('source_code_sha256'),'producer source mismatch')
 base=sources['bundle/manifest.json'].parent.resolve()
 for name,p in sources.items():
  if name.startswith('bundle/'):h.require(p.resolve()==(base/name.removeprefix('bundle/')).resolve() and not p.is_symlink(),'bundle source relocation')
 for row in candidate['files'].values():h.require(lookup['bundle/'+row['path']]['sha256']==row['sha256'],'candidate member hash mismatch')
 for name,pin in REFERENCE_SHA.items():h.require(lookup[name]['sha256']==pin,'original reference changed')
 for d,loc in mapped.values():
  if not d['embedded']:h.require(lookup[loc['path']]['sha256']==d['sha256'] and lookup[loc['path']]['bytes']==d['bytes'],'role/payload hash or length mismatch')
 return pm,sources

def archive_receipt(value):
 h.fields(value,RECEIPT_KEYS);h.require(value['schema_id']==h.PREFIX+'detached-archive-receipt/v2' and value['bundle_manifest_sha256']==CANDIDATE_SHA,'unsupported v2 receipt')
 for k in RECEIPT_KEYS:
  if k.endswith('_sha256'):h.digest(value[k])
 h.number(value['archive_bytes'],h.ARCHIVE_LIMIT);h.bindings(value['source_bindings'])

def _path(root,name):
 if name!='payload-manifest.json':rel(name)
 path=root/name
 h.require(not any(p.is_symlink() for p in (path,*path.parents)) and path.resolve().is_relative_to(root.resolve()),'unsafe proof filesystem path')
 return path

def _verify_role(path,d,deadline):
 stored=hashlib.sha256();decoded=hashlib.sha256();n=dn=0
 cap=d['decoded_limit'] if d['kind']=='witness' else d['max_bytes']
 parser=zlib.decompressobj(31) if d['codec']=='gzip' else None
 decoder=codecs.getincrementaldecoder(d['encoding'])(errors='strict')
 def accept(raw):
  nonlocal dn
  dn+=len(raw);h.require(dn<=cap and dn<=d['decoded_bytes'],'decoded proof limit');decoded.update(raw);decoder.decode(raw,final=False)
 try:
  with h.source(path) as stream:
   while raw:=stream.read(65536):
    h.require(time.monotonic()<deadline,'proof verification deadline');n+=len(raw)
    h.require(n<=d['bytes'] and (d['kind']!='witness' or n<=d['compressed_limit']),'stored proof limit');stored.update(raw)
    if parser:
     h.require(not parser.eof,'concatenated/trailing gzip proof')
     block=parser.decompress(raw,min(cap,d['decoded_bytes'])-dn+1);accept(block)
     h.require(not parser.unconsumed_tail and not parser.unused_data,'gzip expansion/tail rejected')
    else:accept(raw)
   if parser:h.require(parser.eof and not parser.unused_data and not parser.unconsumed_tail,'truncated gzip proof')
   decoder.decode(b'',final=True)
 except (UnicodeError,zlib.error,LookupError) as exc:raise h.InputError('invalid proof encoding/gzip') from exc
 h.require(n==d['bytes'] and dn==d['decoded_bytes'] and stored.hexdigest()==d['sha256'] and decoded.hexdigest()==d['decoded_sha256'],'consumed proof bytes mismatch')
 return {'sha256':stored.hexdigest(),'bytes':n,'decoded_sha256':decoded.hexdigest(),'decoded_bytes':dn,'media_type':d['media_type']}

def resolve_proof_inputs(root,expected_candidate_sha256,expected_portable_map_sha256,expected_runtime_sha256):
 from pipelines import alpine_reconciliation_authority as r
 root=Path(root).absolute();h.require(h.runtime_sha256()==expected_runtime_sha256,'resolver runtime mismatch')
 candidate,_=h.snapshot(_path(root,'bundle/manifest.json'),expected_candidate_sha256)
 proof,_=h.snapshot(_path(root,MAP_NAME),expected_portable_map_sha256);mapped=parse_map(proof,expected_candidate_sha256)
 pm,_=h.snapshot(_path(root,'payload-manifest.json'));lookup=payload_manifest(pm)
 h.require(pm['portable_map_sha256']==expected_portable_map_sha256 and pm['bundle_manifest_sha256']==expected_candidate_sha256
           and set(lookup)==expected_paths(candidate,mapped),'portable root/map/payload mismatch')
 total=decoded_total=controls=0;witnesses={};source_controls={};receipts={};deadline=time.monotonic()+120
 for key,(d,loc) in mapped.items():
  if key[0]=='witness':
   total+=d['bytes'];decoded_total+=d['decoded_bytes'];h.require(total<=67108864 and decoded_total<=75497472,'witness aggregate limits')
  else:controls+=d['bytes'];h.require(controls<=33554432,'control aggregate limits')
  if d['embedded']:
   from pipelines import alpine_reconciliation_authority as r
   raw=r.resource('semantic-obligations.json',r.D_SHA);h.require(h.sha(raw)==d['sha256'],'embedded semantic mismatch');receipts[key[0]+':'+key[1]]={'sha256':d['sha256'],'bytes':len(raw),'embedded':True};continue
  path=_path(root,loc['path']);item=lookup[loc['path']]
  h.require(item['sha256']==d['sha256'] and item['bytes']==d['bytes'],'role/internal manifest mismatch')
  receipts[key[0]+':'+key[1]]={**_verify_role(path,d,deadline),'path':loc['path']}
  if key[0]=='control':
   from pipelines import alpine_reconciliation_authority as r
   auto=r.MEMBER_CONTROL.get(key[1])
   if auto in candidate['files']:
    auto_name='bundle/'+candidate['files'][auto]['path'];auto_path=_path(root,auto_name)
    h.require(lookup[auto_name]['sha256']==d['sha256'] and lookup[auto_name]['bytes']==d['bytes']
              and h.hash_file(auto_path,h.MEMBER_LIMIT)==(d['sha256'],d['bytes']),'auto member/explicit alias conflict')
    path=auto_path;receipts[key[0]+':'+key[1]]['consumer_path']=auto_name
  spec={'kind':'FILE','path':str(path)}
  (witnesses if key[0]=='witness' else source_controls)[key[1]]=spec
 for name,pin in REFERENCE_SHA.items():h.require(h.hash_file(_path(root,name),h.MEMBER_LIMIT)[0]==pin,'original reference byte mismatch')
 return {'archive_references':{s:_path(root,'references/all_'+g+'_scrape.csv') for s,g in [('M','men'),('L','ladies')]},
         'stream_histories':{s:_path(root,'references/'+g+'_chrono.csv') for s,g in [('M','men'),('L','ladies')]},
         'reconciliation_witnesses':witnesses,'reconciliation_controls':source_controls,
         'validation_receipt':{'portable_map_sha256':expected_portable_map_sha256,'candidate_manifest_sha256':expected_candidate_sha256,'runtime_sha256':expected_runtime_sha256,
          'role_definitions_sha256':DEFINITIONS_SHA,'witness_transport_sha256':r.W_SHA,
          'control_inventory_sha256':r.RESOURCE_SHA['authority-control-inventory.json'],'semantic_control_sha256':r.D_SHA,
          'policy_sha256':{'R':r.R_SHA,'S':r.S_SHA,'C':r.C_SHA,'T':r.T_SHA,'M':r.M_SHA},'roles':receipts,'stored_witness_role_sum':total,'decoded_witness_role_sum':decoded_total,'control_role_sum':controls,
          'actual_field_eligibility':False,'activation':False}}

@contextmanager
def source_environment(resolved):
 names=('NORDIC_ALPINE_RECONCILIATION_CONTROLS','NORDIC_ALPINE_RECONCILIATION_WITNESSES');old={n:os.environ.get(n) for n in names}
 try:
  for n in names:os.environ.pop(n,None)
  os.environ[names[0]]=json.dumps(resolved['reconciliation_controls']);os.environ[names[1]]=json.dumps(resolved['reconciliation_witnesses'])
  yield
 finally:
  for n,v in old.items():
   if v is None:os.environ.pop(n,None)
   else:os.environ[n]=v
