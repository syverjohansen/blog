"""Fictional retained producer fixture only. No real archive, fit or forecast."""
import copy,gzip,hashlib,io,json,os,shutil,tarfile,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import alpine_hosted_inputs as h,alpine_feature_state as f,alpine_stream_authority as s,alpine_selection_authority as q
FIXTURE=Path(__file__).parent/'fixtures/alpine_selection_state'
class HostedInputTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name).resolve()
  self.fixture=self.root/'fixture';shutil.copytree(FIXTURE,self.fixture);self.bundle=self.fixture/'bundle';self.m=json.loads((self.bundle/'manifest.json').read_text())
  cfg=json.loads((self.fixture/'fixture.json').read_text())
  for p in (patch.object(q,'AUTHORITY_SHA256',cfg['selection_policy_sha256']),patch.object(s,'POLICY_SHA256',cfg['stream_policy_sha256']),patch.object(s,'SELECTION_REQUIRED_POLICIES',frozenset({cfg['stream_policy_sha256']})),patch.object(s,'SCOPE_SHA256',cfg['scope_policy_sha256']),patch.dict(s.HISTORY_SHA256,cfg['history_sha256'])):
   p.start();self.addCleanup(p.stop)
  members=[]
  paths={'bundle/manifest.json':self.bundle/'manifest.json',**{'bundle/'+x['path']:self.bundle/x['path'] for x in self.m['files'].values()}}
  for sex,gender in [('M','men'),('L','ladies')]:
   paths['references/'+gender+'_chrono.csv']=self.fixture/(sex+'-history.csv')
   p=self.fixture/('all_'+gender+'_scrape.csv');p.write_text('ID,Skier\n');paths['references/all_'+gender+'_scrape.csv']=p
  for name,p in paths.items():members.append(dict(path=name,source_path=str(p),bytes=p.stat().st_size,sha256=h.hash_file(p)[0],content_categories=['personal_metadata','derived_ratings','workstation_provenance']))
  self.iv={'schema_id':h.PREFIX+'publication-inventory/v1','bundle_manifest_sha256':h.hash_file(self.bundle/'manifest.json')[0],
           'source_bindings':{'candidate_acceptance_sha256':'1'*64,'selection_receipt_sha256':'2'*64,'producer_source_sha256':self.m['source_code_sha256']},'members':members}
  index=b'fictional isolated index bytes'
  receipt={'candidate_manifest_sha256':self.iv['bundle_manifest_sha256'],'outcome':'selected_observed_quiescent','preservation_verified':True,'production_selection':False,'installation_or_activation':False,'failure':None,'guard':{'returncode':0,'termination_reason':None,'cleanup':{'termination_confirmed':True,'remaining_active_pids':[]}},'index_after':{'state':'file','sha256':h.sha(index),'bytes_hex':index.hex()}}
  rp=self.write('fictional-selection.json',receipt);self.iv['source_bindings']['selection_receipt_sha256']=h.hash_file(rp)[0]
  acceptance={'issuer':'root','phase':'isolated_selection_receipt_accepted','controller_returncode':0,'manifest_sha256':self.iv['bundle_manifest_sha256'],'selection_receipt_sha256':h.hash_file(rp)[0],'index_sha256':h.sha(index)}
  ap=self.write('fictional-selection-acceptance.json',acceptance)
  self.iv['selection_dependency']={'receipt_path':str(rp),'acceptance_path':str(ap),'acceptance_sha256':h.hash_file(ap)[0]}
  self.ip=self.write('inventory.json',self.iv)
 def write(self,name,value):
  p=self.root/name;p.write_bytes(h.canonical(value));return p
 def permit(self,action,subject,output):
  return self.write(action+'.json',{'schema_id':h.PREFIX+'local-input-permit/v1','issuer':'root','action':action,'subject_sha256':h.hash_file(subject)[0],
   'candidate_manifest_sha256':self.iv['bundle_manifest_sha256'],'runtime_sha256':h.runtime_sha256(),'output_root':str(output),
   'expires_at':'2099-01-01T00:00:00+00:00','publication_authorized':False,'production_activation_authorized':False,'model_execution_authorized':False})
 def pack(self,name='packed'):
  out=self.root/name;p=self.permit('package-inputs-only',self.ip,out)
  return out,h.package(self.ip,h.hash_file(self.ip)[0],p,h.hash_file(p)[0],out)
 def install(self,pack,root='installed',validator=h.validate_installed):
  out=self.root/root;receipt=pack/'archive-receipt.json';p=self.permit('install-inputs-only',receipt,out)
  if validator is None:return h.install(pack/'inputs.tar.gz',receipt,h.hash_file(receipt)[0],p,h.hash_file(p)[0],out)
  with patch.object(h,'guarded_validate',validator):return h.install(pack/'inputs.tar.gz',receipt,h.hash_file(receipt)[0],p,h.hash_file(p)[0],out)
 def mutate_archive(self,pack,mutator):
  with tarfile.open(pack/'inputs.tar.gz','r:gz') as tar:entries=[(x,tar.extractfile(x).read()) for x in tar]
  entries=mutator(entries)
  with (pack/'inputs.tar.gz').open('wb') as raw,gzip.GzipFile(fileobj=raw,mode='wb',mtime=0,filename='') as gz:
   with tarfile.open(fileobj=gz,mode='w',format=tarfile.USTAR_FORMAT) as tar:
    for header,data in entries:tar.addfile(header,io.BytesIO(data))
  receipt=json.loads((pack/'archive-receipt.json').read_text());receipt['archive_sha256'],receipt['archive_bytes']=h.hash_file(pack/'inputs.tar.gz');(pack/'archive-receipt.json').write_bytes(h.canonical(receipt))
 def test_deterministic_roundtrip_actual_retained_consumer_and_exact_bytes(self):
  p,_=self.pack();p2,_=self.pack('packed2');self.assertEqual(h.hash_file(p/'inputs.tar.gz'),h.hash_file(p2/'inputs.tar.gz'))
  target,r=self.install(p);self.assertEqual({'checkpoints':8,'transitions':8,'classified':6,'causal_prefix_certified':False},r['validation'])
  for member in self.iv['members']:self.assertEqual(h.hash_file(target/member['path'])[0],member['sha256'])
  self.assertFalse(r['activation']);self.assertFalse(r['publication']);self.assertEqual([],list(target.parent.glob('.alpine-install-*')))
 def test_internal_manifest_has_no_cycle_or_absolute_source_paths(self):
  p,r=self.pack()
  with tarfile.open(p/'inputs.tar.gz','r:gz') as tar:
   names=tar.getnames();pm=json.load(tar.extractfile('payload-manifest.json'))
  self.assertNotIn('archive-receipt.json',names);self.assertNotIn('archive_sha256',pm)
  self.assertTrue(all('source_path' not in x for x in pm['members']));self.assertNotIn('payload-manifest.json',[x['path'] for x in pm['members']])
  self.assertEqual(h.hash_file(p/'inputs.tar.gz')[0],r['archive_sha256'])
 def test_unaccepted_selection_or_failed_controller_not_a_package_dependency(self):
  ap=Path(self.iv['selection_dependency']['acceptance_path']);a=json.loads(ap.read_text())
  for k,v in [('phase','candidate_bounded_acceptance'),('controller_returncode',False),('controller_returncode',1),('manifest_sha256','0'*64)]:
   x=copy.deepcopy(a);x[k]=v;ap.write_bytes(h.canonical(x));iv=copy.deepcopy(self.iv);iv['selection_dependency']['acceptance_sha256']=h.hash_file(ap)[0];ip=self.write('unaccepted-selection-inventory.json',iv)
   with self.subTest(k=k),self.assertRaises(h.InputError):h.inventory(ip,h.hash_file(ip)[0])
 def test_source_mutation_fails_before_any_package_exposure(self):
  path=Path(self.iv['members'][-1]['source_path']);path.write_bytes(path.read_bytes()+b'x')
  with self.assertRaises(h.InputError):self.pack()
  self.assertFalse((self.root/'packed').exists());self.assertEqual([],list(self.root.glob('.alpine-package-*')))
 def test_unset_selection_and_unreviewed_inventory_reject(self):
  for value in (None,True,''):
   with self.subTest(value=value):
    iv=copy.deepcopy(self.iv);iv['source_bindings']['selection_receipt_sha256']=value;p=self.write('bad-inventory.json',iv)
    with self.assertRaises(h.InputError):h.inventory(p,h.hash_file(p)[0])
 def test_inventory_unknown_private_member_and_escape_reject(self):
  for name in ('bundle/../private-key','bundle/key','references/extra.csv','payload-manifest.json'):
   with self.subTest(name=name):
    iv=copy.deepcopy(self.iv);row=dict(iv['members'][0]);row['path']=name;iv['members'].append(row);p=self.write('bad-inventory.json',iv)
    with self.assertRaises(h.InputError):h.inventory(p,h.hash_file(p)[0])
 def test_manifest_path_escape_rejects_before_source_access(self):
  iv=copy.deepcopy(self.iv);iv['members'][1]['path']='bundle/../../key';p=self.write('bad-inventory.json',iv)
  with self.assertRaises(h.InputError):h.inventory(p,h.hash_file(p)[0])
 def test_strict_integer_bool_and_unknown_publication_categories(self):
  for key,value in [('bytes',True),('bytes',1.0),('bytes',-1),('content_categories',[]),('content_categories',['private_key'])]:
   iv=copy.deepcopy(self.iv);iv['members'][0][key]=value;p=self.write('bad-inventory.json',iv)
   with self.subTest(key=key,value=value),self.assertRaises(h.InputError):h.inventory(p,h.hash_file(p)[0])
 def test_json_snapshot_one_owned_descriptor_and_exact_consumed_bytes(self):
  old={'value':'approved'};p=self.write('snapshot.json',old);pin=h.hash_file(p)[0];original=os.open;calls=[]
  def replacing(path,*a,**kw):
   fd=original(path,*a,**kw)
   if Path(path)==p:
    calls.append(1);other=self.write('changed.json',{'value':'unreviewed'});os.replace(other,p)
   return fd
  with patch.object(os,'open',replacing):value,actual=h.snapshot(p,pin)
  self.assertEqual(old,value);self.assertEqual(pin,actual);self.assertEqual(1,len(calls))
 def test_nonregular_fifo_rejects_without_waiting_for_a_writer(self):
  path=self.root/'fifo';os.mkfifo(path)
  with self.assertRaises(h.InputError):h.snapshot(path)
 def test_json_duplicates_and_nonfinite_rejected(self):
  for raw in (b'{"a":1,"a":2}',b'{"a":NaN}',b'{"a":1e999}'):
   p=self.root/'bad.json';p.write_bytes(raw)
   with self.assertRaises(h.InputError):h.snapshot(p)
 def test_permit_wrong_role_output_expiry_runtime_flags_reject(self):
  out=self.root/'packed';p=self.permit('package-inputs-only',self.ip,out);orig=json.loads(p.read_text())
  for k,v in [('action','activation'),('output_root',str(self.root/'elsewhere')),('expires_at','2000-01-01T00:00:00+00:00'),('expires_at','2099-01-01'),('runtime_sha256','0'*64),('model_execution_authorized',0),('publication_authorized',True)]:
   x=copy.deepcopy(orig);x[k]=v;p.write_bytes(h.canonical(x))
   with self.subTest(k=k),self.assertRaises(h.InputError):h.package(self.ip,h.hash_file(self.ip)[0],p,h.hash_file(p)[0],out)
  self.assertFalse(out.exists())
 def test_package_no_overwrite_and_concurrent_empty_target(self):
  self.pack()
  with self.assertRaises(h.InputError):self.pack()
  real=h.promote
  def racing(stage,target):target.mkdir();(target/'unrelated').write_text('keep');real(stage,target)
  with patch.object(h,'promote',racing),self.assertRaises(h.InputError):self.pack('race')
  self.assertEqual('keep',(self.root/'race/unrelated').read_text())
 def test_symlink_source_output_ancestor_reject(self):
  p=Path(self.iv['members'][-1]['source_path']);real=p.with_suffix('.real');p.rename(real);p.symlink_to(real)
  with self.assertRaises(h.InputError):self.pack()
  link=self.root/'link';link.symlink_to(self.root,target_is_directory=True)
  with self.assertRaises(h.InputError):h.private_parent(link/'out')
 def test_corrupt_or_truncated_archive_has_no_exposed_install(self):
  p,_=self.pack();archive=p/'inputs.tar.gz';raw=archive.read_bytes()
  for data in (raw[:-5],raw+b'x'):
   archive.write_bytes(data)
   with self.assertRaises((h.InputError,EOFError,OSError)):self.install(p)
   self.assertFalse((self.root/'installed'/self.iv['bundle_manifest_sha256']).exists())
 def test_rehashed_tar_unsafe_types_paths_duplicate_members_reject(self):
  p,_=self.pack();original=(p/'inputs.tar.gz').read_bytes();receipt=(p/'archive-receipt.json').read_bytes()
  def duplicate(entries):return entries+[entries[1]]
  def change(name=None,kind=None):
   def f(entries):
    header=copy.copy(entries[1][0]);data=entries[1][1]
    if name is not None:header.name=name
    if kind is not None:header.type=kind;header.linkname='unrelated'
    return [entries[0],(header,data),*entries[2:]]
   return f
  for fn in (duplicate,change('../escape'),change('/absolute'),change('bundle/unregistered'),change(kind=tarfile.SYMTYPE),change(kind=tarfile.LNKTYPE),change(kind=tarfile.FIFOTYPE),change(kind=tarfile.XHDTYPE),change(kind=tarfile.GNUTYPE_SPARSE),change(kind=tarfile.GNUTYPE_LONGNAME)):
   (p/'inputs.tar.gz').write_bytes(original);(p/'archive-receipt.json').write_bytes(receipt);self.mutate_archive(p,fn)
   with self.subTest(fn=fn),self.assertRaises((h.InputError,tarfile.TarError)):self.install(p)
   self.assertFalse((self.root/'installed'/self.iv['bundle_manifest_sha256']).exists())
 def test_member_size_and_decompression_caps_before_exposure(self):
  p,_=self.pack()
  with patch.object(h,'MEMBER_LIMIT',1),self.assertRaises(h.InputError):self.install(p)
  with patch.object(h,'EXPANDED_LIMIT',1),self.assertRaises(h.InputError):self.install(p)
 def test_consumer_failure_or_interrupt_no_partial_target(self):
  p,_=self.pack()
  for error in (h.InputError('fixture validation failure'),KeyboardInterrupt()):
   def reject(*a):raise error
   with self.assertRaises(type(error)):self.install(p,validator=reject)
   self.assertFalse((self.root/'installed'/self.iv['bundle_manifest_sha256']).exists())
   self.assertEqual([],list((self.root/'installed').glob('.alpine-install-*')))
 def test_install_no_overwrite_and_race_preserves_existing_target(self):
  p,_=self.pack();target,_=self.install(p)
  with self.assertRaises(h.InputError):self.install(p)
  marker=target/'marker';marker.write_text('keep');real=h.promote
  def racing(stage,out):out.mkdir();(out/'marker').write_text('other');real(stage,out)
  with patch.object(h,'promote',racing),self.assertRaises(h.InputError):self.install(p,'race-installed')
  self.assertEqual('other',(self.root/'race-installed'/target.name/'marker').read_text());self.assertEqual('keep',marker.read_text())
 def test_actual_owned_validation_child_rejects_fictional_policy_without_test_trust(self):
  pack,_=self.pack()
  # Production child gets no patched fictional trust constants. It must fail,
  # terminate/reap, and expose no installed input rather than accept fixture trust.
  with self.assertRaisesRegex(h.InputError,'bounded no-fit consumer validation failed'):
   self.install(pack,validator=None)
  self.assertFalse((self.root/'installed'/self.iv['bundle_manifest_sha256']).exists())
  self.assertEqual([],list((self.root/'installed').glob('.alpine-install-*')))
 def test_bounded_validation_requires_quiescence_and_rc_zero(self):
  def fake(command,log,**kwargs):
   stage=Path(command[command.index('--root')+1]);(stage/'validation-result.json').write_text('{}');return {'returncode':0,'termination_reason':None,'cleanup':{'termination_confirmed':False}}
  p,_=self.pack()
  with patch('pipelines.historical_xc_benchmark.run_guarded',fake),self.assertRaises(h.InputError):self.install(p,validator=h.guarded_validate)
 def test_payload_tampering_or_extra_file_during_consumer_validation_rejects(self):
  pack,_=self.pack()
  for kind in ('tamper','extra'):
   def bad(stage,pin):
    if kind=='tamper':p=next((stage/'bundle').glob('*.csv'));p.write_bytes(p.read_bytes()+b'x')
    else:(stage/'unregistered').write_text('not allowed')
    return {}
   with self.subTest(kind=kind),self.assertRaises(h.InputError):self.install(pack,validator=bad)
   self.assertFalse((self.root/'installed'/self.iv['bundle_manifest_sha256']).exists())
 def test_checkpoint_application_deadline_and_hardlink_sources(self):
  with patch.object(h,'WALL_SECONDS',0),self.assertRaises(h.InputError):self.pack()
  p=Path(self.iv['members'][-1]['source_path']);os.link(p,self.fixture/'hardlink')
  with self.assertRaises(h.InputError):self.pack()
 def test_compressed_and_json_budget_guards_before_promotion(self):
  with patch.object(h,'JSON_LIMIT',8),self.assertRaises(h.InputError):self.pack()
  with patch.object(h,'ARCHIVE_LIMIT',1),self.assertRaises(h.InputError):self.pack()
  self.assertFalse((self.root/'packed').exists())
 def test_versioned_release_urls_and_latest_redirect_shapes(self):
  h.check_release_url('https://github.com/syverjohansen/ski/releases/download/input-v1/inputs-0123.tar.gz')
  for url in ['https://github.com/syverjohansen/ski/releases/latest/inputs.tar.gz','http://github.com/syverjohansen/ski/releases/download/v1/a.tar.gz','https://evil.test/a.tar.gz','https://github.com/syverjohansen/ski/releases/download/v1/a.tar.gz?token=x']:
   with self.subTest(url=url),self.assertRaises(h.InputError):h.check_release_url(url)
 def controls(self):
  root=Path(__file__).resolve().parents[1]
  c={'schema_id':h.PREFIX+'daily-control-body/v1','mode':'state-v1','archive_url':'https://github.com/syverjohansen/ski/releases/download/v1/inputs.tar.gz',
     'archive_sha256':'1'*64,'archive_receipt_sha256':'2'*64,'payload_manifest_sha256':'3'*64,'bundle_manifest_sha256':'4'*64,
     'runtime_files_sha256':{p:h.hash_file(root/p)[0] for p in h.RUNTIME},'target_events':['FIS:AL:race:999:final:M'],'valid_logical_dates':['2099-01-01'],'freshness_receipt_sha256':'5'*64}
  cp=self.write('control.json',c)
  a={'schema_id':h.PREFIX+'root-daily-authority/v1','issuer':'root','control_body_sha256':h.hash_file(cp)[0],'archive_receipt_sha256':c['archive_receipt_sha256'],'bundle_manifest_sha256':c['bundle_manifest_sha256']}
  ap=self.write('authority.json',a)
  l={'schema_id':h.PREFIX+'deployment-locator/v1','control_body_sha256':h.hash_file(cp)[0],'root_authority_sha256':h.hash_file(ap)[0],'previous_locator_sha256':None}
  lp=self.write('locator.json',l)
  return cp,ap,lp
 def test_acyclic_control_external_pins_and_no_eligibility_claim(self):
  cp,ap,lp=self.controls();r=h.validate_control(cp,h.hash_file(cp)[0],ap,h.hash_file(ap)[0],lp,h.hash_file(lp)[0])
  self.assertTrue(r['structural_binding_only']);self.assertFalse(r['actual_field_eligibility']);self.assertFalse(r['hosted_activation'])
  with self.assertRaises(h.InputError):h.validate_control(cp,'0'*64,ap,h.hash_file(ap)[0],lp,h.hash_file(lp)[0])
 def test_control_mutations_cycles_and_missing_runtime_do_not_self_authorize(self):
  for key,value in [('root_activation_receipt_sha256','6'*64),('installation_receipt_sha256','7'*64),('target_events',[]),('target_events',[True]),('valid_logical_dates',['2099-02-31']),('runtime_files_sha256',{}),('freshness_receipt_sha256',False),('archive_url','https://github.com/syverjohansen/ski/releases/latest/inputs.tar.gz')]:
   cp,ap,lp=self.controls();c=json.loads(cp.read_text());c[key]=value;cp.write_bytes(h.canonical(c))
   # Retag both authority and locator to isolate semantic/type/role enforcement.
   a=json.loads(ap.read_text());a['control_body_sha256']=h.hash_file(cp)[0];ap.write_bytes(h.canonical(a));l=json.loads(lp.read_text());l['control_body_sha256']=h.hash_file(cp)[0];l['root_authority_sha256']=h.hash_file(ap)[0];lp.write_bytes(h.canonical(l))
   with self.subTest(key=key),self.assertRaises(h.InputError):h.validate_control(cp,h.hash_file(cp)[0],ap,h.hash_file(ap)[0],lp,h.hash_file(lp)[0])
 def test_control_changed_targets_without_external_authority_reject(self):
  cp,ap,lp=self.controls();c=json.loads(cp.read_text());c['target_events']=['FIS:AL:race:1000:final:M'];cp.write_bytes(h.canonical(c))
  with self.assertRaises(h.InputError):h.validate_control(cp,h.hash_file(cp)[0],ap,h.hash_file(ap)[0],lp,h.hash_file(lp)[0])
 def test_actual_bounded_hosted_checkout_contains_every_runtime_fingerprint_input(self):
  root=Path(__file__).resolve().parents[1];text=(root/'.github/workflows/alpine-production-shadow.yml').read_text()
  block=text.split('sparse-checkout: |',1)[1].split('      - name:',1)[0]
  paths=[line.strip().lstrip('/') for line in block.splitlines() if line.strip().startswith('/')]
  for path in h.RUNTIME:self.assertTrue(any(path==p or path.startswith(p.rstrip('/')+'/') for p in paths),path)
 def test_hosted_default_and_config_flip_cannot_enable_state(self):
  root=Path(__file__).resolve().parents[1];config=root/'pipelines/config/alpine-daily-inputs.json';r=h.resolve_hosted(config,'2026-12-03');self.assertFalse(r['terminal_state_coverage'])
  x=json.loads(config.read_text());x['mode']='state-v1';p=self.write('deployment.json',x)
  with self.assertRaises(h.InputError):h.resolve_hosted(p,'2026-12-03')
if __name__=='__main__':unittest.main()
