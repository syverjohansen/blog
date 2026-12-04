"""Tiny retained fictional writer/proof corpus only. No real package or model calls."""
import base64,contextlib,copy,hashlib,json,os,shutil,tempfile,time,unittest,sys,importlib.abc
from pathlib import Path
from unittest.mock import patch
from pipelines import alpine_hosted_inputs as h,alpine_portable_inputs as p
from pipelines import alpine_reconciliation_authority as r,alpine_stream_authority as s

FIX=Path(__file__).parent/'fixtures/alpine_portable_v2'
ORIGINAL=Path('/Users/syverjohansen/.t3/projects/ski/implementation-evidence/ALPINE-NIK-RECONCILIATION-01/fictional-interop-02')
class PortableTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name).resolve();self.input=self.root/'inputs';self.input.mkdir()
  provenance=json.loads((FIX/'PROVENANCE.json').read_text())
  for name,want in provenance['files'].items():self.assertEqual((want['sha256'],want['bytes']),h.hash_file(FIX/name))
  receipt=json.loads((FIX/'generation-receipt.json').read_text());cfg=json.loads((FIX/'fixture-constants.json').read_text());ops=json.loads((FIX/'fixture-reconciliation-inputs.json').read_text())
  def local(path):return FIX/Path(path).relative_to(ORIGINAL)
  original_bundle=local(receipt['result']['bundle']);self.bundle=self.input/'bundle';shutil.copytree(original_bundle,self.bundle)
  self.m=json.loads((self.bundle/'manifest.json').read_text());self.candidate=h.hash_file(self.bundle/'manifest.json')[0]
  plan=json.loads(local(receipt['plan_path']).read_text());refs=self.input/'references';refs.mkdir()
  sources={'bundle/manifest.json':self.bundle/'manifest.json',**{'bundle/'+v['path']:self.bundle/v['path'] for v in self.m['files'].values()}}
  for sex,gender in [('M','men'),('L','ladies')]:
   dest=refs/(gender+'_chrono.csv');shutil.copyfile(local(plan['histories'][sex]['path']),dest);sources['references/'+dest.name]=dest
   dest=refs/('all_'+gender+'_scrape.csv')
   if sex=='L':shutil.copyfile(local(ops['witnesses']['existing_ladies_archive']['path']),dest)
   else:dest.write_bytes(b'ID,Skier\n')
   sources['references/'+dest.name]=dest
  self.resources=self.input/'resources';self.resources.mkdir()
  for name,key in [('semantic-obligations.json','semantic'),('authority-control-inventory.json','controls')]: (self.resources/name).write_bytes(base64.b64decode(cfg['blobs_base64'][key]))
  (self.resources/'witness-transport.json').write_bytes((self.bundle/self.m['files']['identity_reconciliation_evidence_manifest']['path']).read_bytes())
  c=json.loads(base64.b64decode(cfg['blobs_base64']['contract']));pol=json.loads((self.bundle/self.m['files']['stream_checkpoint_policy']['path']).read_text())
  patches={'RESOURCES':self.resources,'R_SHA':c['identity_implementation_policy']['sha256'],'S_SHA':c['expanded_stream_policy']['sha256'],'C_SHA':c['complete_scope_policy']['sha256'],'T_SHA':c['checkpoint_selection_policy']['sha256'],'M_SHA':c['reconciliation_metadata']['sha256'],'W_SHA':h.hash_file(self.resources/'witness-transport.json')[0],'D_SHA':cfg['expected']['semantic']}
  self.stack=contextlib.ExitStack();self.addCleanup(self.stack.close)
  for k,v in patches.items():self.stack.enter_context(patch.object(r,k,v))
  self.stack.enter_context(patch.dict(r.RESOURCE_SHA,{'authority-control-inventory.json':cfg['expected']['controls']}))
  self.stack.enter_context(patch.object(s,'POLICY_SHA256',pol['base_authority_spec']['policy']['sha256']))
  self.stack.enter_context(patch.dict(s.HISTORY_SHA256,{sex:v['sha256'] for sex,v in plan['histories'].items()}))
  w=json.loads((self.resources/'witness-transport.json').read_text());i=json.loads((self.resources/'authority-control-inventory.json').read_text());definitions=[];entries=[]
  for kind,records in [('witness',w['witnesses']),('control',[dict(v,role=k) for k,v in i['controls'].items()])]:
   for item in records:
    role=item['role'];embedded=kind=='control' and role=='embedded_semantic_control'
    if embedded:aliases=['pipelines/resources/alpine_reconciliation/semantic-obligations.json']
    else:
     aliases=sorted(n for n,path in sources.items() if h.hash_file(path)[0]==item['sha256'])
     if not aliases:
      aliases=['proofs/sha256/'+item['sha256']];dest=self.input/aliases[0];dest.parent.mkdir(parents=True,exist_ok=True)
      shutil.copyfile(local(ops['witnesses' if kind=='witness' else 'controls'][role]['path']),dest);sources[aliases[0]]=dest
    d={'kind':kind,'role':role,**{k:item[k] for k in ['sha256','bytes','media_type','encoding']},'codec':item.get('codec','identity'),
     'decoded_bytes':item.get('decoded_bytes',item['bytes']),'decoded_sha256':item.get('decoded_sha256',item['sha256']),
     'resolution':'runtime_resource' if embedded else 'payload','allowed_paths':aliases,'embedded':embedded}
    if kind=='witness':
     for key in ['compressed_limit','decoded_limit','media_type_applies_to']:d[key]=item[key]
    else:d['max_bytes']=item['bytes']
    definitions.append(d);chosen=aliases[0]
    auto=r.MEMBER_CONTROL.get(role)
    if auto in self.m['files']:
     auto_path='bundle/'+self.m['files'][auto]['path']
     if auto_path in aliases:chosen=auto_path
    entries.append({'kind':kind,'role':role,'location':{'kind':d['resolution'],'path':chosen}})
  defs={'role_count':65,'witness_count':24,'control_count':41,'embedded_count':1,'definitions':definitions}
  (self.resources/'role-definitions.json').write_bytes(h.canonical(defs))
  self.stack.enter_context(patch.object(p,'RESOURCES',self.resources));self.stack.enter_context(patch.object(p,'DEFINITIONS_SHA',h.hash_file(self.resources/'role-definitions.json')[0]));self.stack.enter_context(patch.object(p,'CANDIDATE_SHA',self.candidate));self.stack.enter_context(patch.object(p,'EXACT_BUNDLE_KEYS',frozenset(self.m['files'])))
  self.stack.enter_context(patch.dict(p.REFERENCE_SHA,{n:h.hash_file(path)[0] for n,path in sources.items() if n.startswith('references/')}))
  self.map={'schema_id':h.PREFIX+'portable-proof-map/v1','candidate_manifest_sha256':self.candidate,'witness_transport_sha256':r.W_SHA,'control_inventory_sha256':r.RESOURCE_SHA['authority-control-inventory.json'],'roles':entries}
  self.map_path=self.input/p.MAP_NAME;self.map_path.write_bytes(h.canonical(self.map));sources[p.MAP_NAME]=self.map_path
  # Only include locations actually selected by the map; equal-byte unused aliases are not extra files.
  needed=h.bundle_paths(self.m)|{p.MAP_NAME}|{v['location']['path'] for v in entries if v['location']['kind']=='payload'}
  sources={n:path for n,path in sources.items() if n in needed}
  self.execution={k:str(j+1)*64 for j,k in enumerate(p.EXECUTION_KEYS)}
  index=b'fictional reviewed isolated index'
  self.execution['index_sha256']=h.sha(index)
  self.stack.enter_context(patch.object(p,'INDEX_PATH','fictional-review-index'));self.stack.enter_context(patch.object(p,'INDEX_SHA',h.sha(index)))
  selected={'schema_id':'nordicnumbers.isolated-index-action-receipt/v1','action':'select','candidate_manifest_sha256':self.candidate,'outcome':'selected_observed_quiescent',
   'authority':{'path':'fictional-action.json','sha256':self.execution['action_authority_sha256']},'context':{'path':'fictional-context.json','sha256':self.execution['context_sha256']},
   **{k:self.execution[k] for k in ['controller_sha256','helper_sha256','review_receipt_sha256']},'preservation_verified':True,'production_selection':False,'installation_or_activation':False,'failure':None,
   'retained_ownership_paths':[],'seal_contract':'independent successful root return required','index_path':'fictional-review-index','owned_work_started':True,'release_consumed':True,'retry_permitted':False,'index_before':{'state':'absent'},
   'guard':{'returncode':0,'termination_reason':None,'cleanup':{'termination_confirmed':True,'remaining_active_pids':[]}},'index_after':{'state':'file','sha256':h.sha(index),'bytes_hex':index.hex()}}
  self.selection_path=self.write('selected.json',selected);self.acceptance={'issuer':'root','phase':'isolated_selection_receipt_accepted','controller_returncode':0,'manifest_sha256':self.candidate,'selection_receipt_sha256':h.hash_file(self.selection_path)[0],'index_sha256':h.sha(index)}
  self.acceptance_path=self.write('accepted.json',self.acceptance)
  self.iv={'schema_id':h.PREFIX+'publication-inventory/v2','bundle_manifest_sha256':self.candidate,'portable_map_sha256':h.hash_file(self.map_path)[0],
   'source_bindings':{'candidate_acceptance_sha256':'a'*64,'selection_receipt_sha256':h.hash_file(self.selection_path)[0],'producer_source_sha256':self.m['source_code_sha256']},
   'members':[{'path':n,'source_path':str(path),'bytes':path.stat().st_size,'sha256':h.hash_file(path)[0],'content_categories':['personal_metadata','derived_ratings','workstation_provenance','original_source_proof']} for n,path in sources.items()],
   'selection_dependency':{'receipt_path':str(self.selection_path),'acceptance_path':str(self.acceptance_path),'acceptance_sha256':h.hash_file(self.acceptance_path)[0]},'selection_execution':self.execution}
  self.ip=self.write('inventory.json',self.iv)
 def write(self,n,obj):
  path=self.root/n;path.write_bytes(h.canonical(obj));return path
 def permit(self,action,subject,output):
  return self.write(action+'.json',{'schema_id':h.PREFIX+'local-input-permit/v1','issuer':'root','action':action,'subject_sha256':h.hash_file(subject)[0],
   'candidate_manifest_sha256':self.candidate,'runtime_sha256':h.runtime_sha256(),'output_root':str(output),'expires_at':'2099-01-01T00:00:00+00:00',
   'publication_authorized':False,'production_activation_authorized':False,'model_execution_authorized':False})
 def pack(self):
  output=self.root/'packed';permit=self.permit('package-inputs-only',self.ip,output);h.package(self.ip,h.hash_file(self.ip)[0],permit,h.hash_file(permit)[0],output);return output
 def prepared_tree(self):
  # Fictional private extraction staging, not model feature preparation.
  pm,sources=h.inventory(self.ip,h.hash_file(self.ip)[0]);stage=self.root/'extracted';stage.mkdir()
  for name,source in sources.items():
   dest=stage/name;dest.parent.mkdir(parents=True,exist_ok=True);shutil.copyfile(source,dest)
  (stage/'payload-manifest.json').write_bytes(h.canonical(pm));return stage
 def test_full_fictional_transport_roundtrip_actual_independent_consumer(self):
  packed=self.pack();output=self.root/'installed';rp=packed/'archive-receipt.json';permit=self.permit('install-inputs-only',rp,output)
  called=[]
  def local_validation(stage,candidate,map_sha):
   called.append(True);return {'consumer':h.validate_installed(stage,candidate,map_sha),'resources':{'test_local_trust_only':True}}
  hostile={'NORDIC_ALPINE_RECONCILIATION_CONTROLS':'{"untrusted":{}}','NORDIC_ALPINE_RECONCILIATION_WITNESSES':'{"untrusted":{}}'}
  forbidden=[]
  class NoProducer(importlib.abc.MetaPathFinder):
   def find_spec(self,fullname,path=None,target=None):
    if any(n in fullname for n in ['alpine_persisted_repair','alpine_stream_checkpoint','alpine_checkpoint_selection','alpine_results_elo_replay','alpine_archive_init','alpine_repair_identity']):
     forbidden.append(fullname);raise AssertionError('PRODUCER_SENTINEL')
  with patch.object(sys,'meta_path',[NoProducer(),*sys.meta_path]),patch.dict(os.environ,hostile),patch.object(h,'guarded_validate',side_effect=local_validation):
   target,record=h.install(packed/'inputs.tar.gz',rp,h.hash_file(rp)[0],permit,h.hash_file(permit)[0],output)
   self.assertEqual(hostile,{k:os.environ[k] for k in hostile})
  self.assertFalse(forbidden)
  self.assertEqual([True],called);consumer=record['validation']['consumer'];self.assertEqual((8,8,6),(consumer['checkpoints'],consumer['transitions'],consumer['classified']))
  self.assertEqual(65,len(consumer['portable_proofs']['roles']));self.assertFalse(consumer['portable_proofs']['actual_field_eligibility']);self.assertFalse(record['activation'])
  self.assertEqual(h.PREFIX+'local-installation-receipt/v2',record['schema_id']);self.assertEqual(self.iv['portable_map_sha256'],record['portable_map_sha256'])
  for member in self.iv['members']:self.assertEqual(member['sha256'],h.hash_file(target/member['path'])[0])
 def test_map_completeness_alias_traversal_embedded_and_metadata_override(self):
  cases=[lambda m:m['roles'].pop(),lambda m:m['roles'].__setitem__(1,copy.deepcopy(m['roles'][0])),
   lambda m:m['roles'][0].__setitem__('role','unknown'),lambda m:m['roles'][0]['location'].__setitem__('path','proofs/../key'),
   lambda m:m['roles'][0]['location'].__setitem__('path','/tmp/source'),lambda m:m['roles'][0].__setitem__('codec','gzip'),
   lambda m:next(x for x in m['roles'] if x['role']=='embedded_semantic_control')['location'].__setitem__('kind','payload'),
   lambda m:m.__setitem__('candidate_manifest_sha256','0'*64)]
  for mutate in cases:
   value=copy.deepcopy(self.map);mutate(value)
   with self.subTest(mutate=mutate),self.assertRaises(h.InputError):p.parse_map(value,self.candidate)
 def test_incomplete_or_retagged_selection_and_root_return_reject_before_package(self):
  for key,value in [('schema_id','wrong'),('action','rollback'),('owned_work_started',False),('helper_sha256','0'*64),('index_path','unreviewed-index'),('context',{'sha256':'0'*64}),('index_before',{'state':'file'})]:
   v=json.loads(self.selection_path.read_text());v[key]=value;sp=self.write('badselected.json',v);iv=copy.deepcopy(self.iv);iv['source_bindings']['selection_receipt_sha256']=h.hash_file(sp)[0];iv['selection_dependency']['receipt_path']=str(sp)
   accept=copy.deepcopy(self.acceptance);accept['selection_receipt_sha256']=h.hash_file(sp)[0];ap=self.write('badaccept.json',accept);iv['selection_dependency'].update(acceptance_path=str(ap),acceptance_sha256=h.hash_file(ap)[0]);ip=self.write('badiv.json',iv)
   with self.subTest(key=key),self.assertRaises(h.InputError):h.inventory(ip,h.hash_file(ip)[0])
  for key,value in [('controller_returncode',True),('phase','candidate_bounded_acceptance')]:
   v=copy.deepcopy(self.acceptance);v[key]=value;ap=self.write('badaccept.json',v);iv=copy.deepcopy(self.iv);iv['selection_dependency'].update(acceptance_path=str(ap),acceptance_sha256=h.hash_file(ap)[0]);ip=self.write('badiv.json',iv)
   with self.subTest(key=key),self.assertRaises(h.InputError):h.inventory(ip,h.hash_file(ip)[0])
 def test_corrupt_proof_or_reference_cannot_become_valid_via_rehashed_map(self):
  stage=self.prepared_tree();role=next(x for x in self.map['roles'] if x['location']['path'].startswith('proofs/'))
  path=stage/role['location']['path'];path.write_bytes(path.read_bytes()+b'corrupt')
  with self.assertRaises(h.InputError):h.validate_installed(stage,self.candidate,self.iv['portable_map_sha256'])
 def test_proof_gzip_media_encoding_and_budgets(self):
  stage=self.prepared_tree();mapped=p.parse_map(self.map,self.candidate);d,loc=next(v for v in mapped.values() if v[0]['codec']=='gzip');path=stage/loc['path'];raw=path.read_bytes()
  for data in [raw[:-1],raw+raw,raw+b'x']:
   bad=self.root/'bad.gz';bad.write_bytes(data)
   with self.assertRaises(h.InputError):p._verify_role(bad,d,time.monotonic()+5)
  for mutate in [lambda x:x.__setitem__('decoded_limit',1),lambda x:x.__setitem__('decoded_bytes',1),lambda x:x.__setitem__('bytes',1)]:
   wrong=copy.deepcopy(d);mutate(wrong)
   with self.assertRaises(h.InputError):p._verify_role(path,wrong,time.monotonic()+5)
  bad=self.root/'bad.txt';bad.write_bytes(b'\xff');dd={'kind':'control','max_bytes':1,'codec':'identity','encoding':'utf-8','bytes':1,'sha256':h.sha(b'\xff'),'decoded_bytes':1,'decoded_sha256':h.sha(b'\xff'),'media_type':'text/plain'}
  with self.assertRaises(h.InputError):p._verify_role(bad,dd,time.monotonic()+5)
 def test_no_v1_or_ambient_fallback_and_no_unreviewed_cli_trust(self):
  stage=self.prepared_tree()
  with self.assertRaises(h.InputError):h.validate_installed(stage,self.candidate)
  self.assertEqual('legacy-classified',h.resolve_hosted(Path(h.__file__).parent/'config/alpine-daily-inputs.json','2026-12-03')['mode'])
  # Actual supervisor/child has production pins, not in-process test trust; it must reject.
  packed=self.pack();rp=packed/'archive-receipt.json';output=self.root/'must-not-install';permit=self.permit('install-inputs-only',rp,output)
  with self.assertRaises(h.InputError):h.install(packed/'inputs.tar.gz',rp,h.hash_file(rp)[0],permit,h.hash_file(permit)[0],output)
  self.assertEqual([],list(output.glob('*')))
 def test_map_snapshot_replacement_cannot_seal_changed_bytes(self):
  original=h.source;done=[]
  @contextlib.contextmanager
  def swapping(path):
   with original(path) as handle:
    if Path(path)==self.map_path and not done:
     done.append(True);other=self.map_path.with_suffix('.replacement');other.write_bytes(b'{"roles":[]}');os.replace(other,self.map_path)
    yield handle
  with patch.object(h,'source',side_effect=swapping),self.assertRaises((h.InputError,OSError)):self.pack()
  self.assertEqual([True],done);self.assertFalse((self.root/'packed').exists());self.assertEqual([],list(self.root.glob('.alpine-package-*')))
 def test_proof_snapshot_replacement_rejected_by_actual_consumer_before_exposure(self):
  stage=self.prepared_tree();mapped=p.parse_map(self.map,self.candidate)
  d,loc=next(v for k,v in mapped.items() if k[0]=='control' and v[1]['path'].startswith('proofs/'))
  target=stage/loc['path'];original=h.source;done=[]
  @contextlib.contextmanager
  def swapping(path):
   with original(path) as handle:
    if Path(path)==target and not done:
     done.append(True);other=target.with_suffix('.replacement');other.write_bytes(b'changed after opened descriptor');os.replace(other,target)
    yield handle
  with patch.object(h,'source',side_effect=swapping),self.assertRaises(ValueError):h.validate_installed(stage,self.candidate,self.iv['portable_map_sha256'])
  self.assertTrue(done)
 def test_fixed_table_corrupt_media_and_caps_reject_even_with_test_bound_resource(self):
  file=self.resources/'role-definitions.json';base=json.loads(file.read_text())
  for field,value in [('media_type','application/unknown'),('encoding','utf-16'),('decoded_limit',999999999)]:
   v=copy.deepcopy(base);row=next(x for x in v['definitions'] if x['kind']=='witness');row[field]=value;file.write_bytes(h.canonical(v))
   with patch.object(p,'DEFINITIONS_SHA',h.hash_file(file)[0]),self.subTest(field=field),self.assertRaises(h.InputError):p.parse_map(self.map,self.candidate)
  file.write_bytes(h.canonical(base))
 def test_alias_collision_unknown_CAS_and_missing_selector_reject(self):
  for mutate in [lambda m:m['roles'][0]['location'].__setitem__('path','proofs/sha256/'+'0'*64),
                 lambda m:m['roles'][0].__setitem__('location',copy.deepcopy(m['roles'][1]['location'])),
                 lambda m:next(x for x in m['roles'] if x['role']=='checkpoint_selection_policy').__setitem__('role','legacy_weak_mode')]:
   v=copy.deepcopy(self.map);mutate(v)
   with self.assertRaises(h.InputError):p.parse_map(v,self.candidate)
 def test_symlink_hardlink_and_unknown_payload_before_install_exposure(self):
  stage=self.prepared_tree();row=next(x for x in self.map['roles'] if x['location']['path'].startswith('proofs/'));target=stage/row['location']['path'];raw=target.read_bytes();outside=self.root/'outside';outside.write_bytes(raw)
  target.unlink();target.symlink_to(outside)
  with self.assertRaises(h.InputError):h.validate_installed(stage,self.candidate,self.iv['portable_map_sha256'])
  target.unlink();os.link(outside,target)
  with self.assertRaises(h.InputError):h.validate_installed(stage,self.candidate,self.iv['portable_map_sha256'])
  target.unlink();target.write_bytes(raw)
  pm=json.loads((stage/'payload-manifest.json').read_text());extra=copy.deepcopy(pm['members'][0]);extra['path']='proofs/sha256/'+'f'*64;pm['members'].append(extra);(stage/'payload-manifest.json').write_bytes(h.canonical(pm))
  with self.assertRaises(h.InputError):h.validate_installed(stage,self.candidate,self.iv['portable_map_sha256'])
 def test_immutable_candidate_member_and_reference_are_not_repairable_via_inventory_rehash(self):
  for which in ['reference','map_binding']:
   v=copy.deepcopy(self.iv)
   if which=='reference':next(x for x in v['members'] if x['path']=='references/all_men_scrape.csv')['sha256']='0'*64
   else:v['portable_map_sha256']='0'*64
   ip=self.write('retagged.json',v)
   with self.subTest(which=which),self.assertRaises(h.InputError):h.inventory(ip,h.hash_file(ip)[0])

 def test_bool_sizes_duplicate_payloads_and_deadline_reject(self):
  pm,_=h.inventory(self.ip,h.hash_file(self.ip)[0])
  for mutate in [lambda v:v['members'][0].__setitem__('bytes',True),lambda v:v['members'].append(copy.deepcopy(v['members'][0])),
                 lambda v:v.__setitem__('approved',True),lambda v:v['members'][0].__setitem__('path','proofs/sha256/'+'a'*64+'/nested')]:
   v=copy.deepcopy(pm);mutate(v)
   with self.assertRaises(h.InputError):h.payload_manifest(v)
  stage=self.prepared_tree()
  with patch.object(p.time,'monotonic',return_value=1000),self.assertRaises(h.InputError):
   d,loc=next(v for v in p.parse_map(self.map,self.candidate).values() if not v[0]['embedded'])
   p._verify_role(stage/loc['path'],d,999)

 def test_aggregate_role_budgets_count_roles_and_gzip_retag_does_not_accept_extra_member(self):
  stage=self.prepared_tree();base=p.parse_map(self.map,self.candidate)
  for kind,size in [('witness',67108865),('control',33554433)]:
   mapped=copy.deepcopy(base);d,loc=next(v for k,v in mapped.items() if k[0]==kind);d['bytes']=size
   with patch.object(p,'parse_map',return_value=mapped),self.subTest(kind=kind),self.assertRaises(h.InputError):p.resolve_proof_inputs(stage,self.candidate,self.iv['portable_map_sha256'],h.runtime_sha256())
  d,loc=next(v for v in base.values() if v[0]['codec']=='gzip');raw=(stage/loc['path']).read_bytes();bad=self.root/'concatenated.gz';bad.write_bytes(raw+raw);changed=copy.deepcopy(d);changed['bytes']=len(raw+raw);changed['sha256']=h.sha(raw+raw)
  with self.assertRaisesRegex(h.InputError,'gzip'):p._verify_role(bad,changed,time.monotonic()+5)
