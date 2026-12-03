"""Fictional pinned HTTP streams only; never network/package/install/model calls."""
import copy,io,json,tempfile,time,unittest
from email.message import Message
from pathlib import Path
from unittest.mock import patch
from pipelines import alpine_hosted_inputs as h,alpine_release_stage as s

class Response(io.BytesIO):
 def __init__(self,url,raw=b'',status=200,headers=None):
  super().__init__(raw);self.url=url;self.status=status;self.headers=Message()
  for k,v in (headers or {}).items():self.headers[k]=v
 def geturl(self):return self.url
 def getcode(self):return self.status

class Transport:
 def __init__(self,responses):self.responses=responses;self.requests=[]
 def open(self,req,timeout):
  self.requests.append((req.full_url,timeout,dict(req.header_items())))
  return self.responses[req.full_url]

class ReleaseStageTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name).resolve()
  self.archive=b'fictional compressed bytes: no actual tar or candidate'
  self.url='https://github.com/syverjohansen/ski/releases/download/fixture-v1/inputs.tar.gz'
  self.redirect='https://release-assets.githubusercontent.com/github-production-release-asset/fixture?signature=fictional'
  self.ru=self.url.rsplit('/',1)[0]+'/archive-receipt.json'
  receipt={'schema_id':h.PREFIX+'detached-archive-receipt/v1','archive_sha256':h.sha(self.archive),'archive_bytes':len(self.archive),
   'payload_manifest_sha256':'1'*64,'bundle_manifest_sha256':'2'*64,'inventory_sha256':'3'*64,'selection_acceptance_sha256':'4'*64,
   'source_bindings':{'candidate_acceptance_sha256':'5'*64,'selection_receipt_sha256':'6'*64,'producer_source_sha256':'7'*64},'root_packaging_permit_sha256':'8'*64,'packaging_runtime_sha256':h.runtime_sha256()}
  self.raw=h.canonical(receipt)
  self.d={'schema_id':h.PREFIX+'release-staging/v1','bundle_manifest_sha256':'2'*64,
   'archive':{'urls':[self.url,self.redirect],'sha256':h.sha(self.archive),'bytes':len(self.archive)},
   'receipt':{'urls':[self.ru],'sha256':h.sha(self.raw),'bytes':len(self.raw)}}
  self.dp=self.write('descriptor.json',self.d);self.output=self.root/'staged'
  self.permit={'schema_id':h.PREFIX+'local-input-permit/v1','issuer':'root','action':'fetch-inputs-only','subject_sha256':h.hash_file(self.dp)[0],
   'candidate_manifest_sha256':'2'*64,'runtime_sha256':h.runtime_sha256(),'output_root':str(self.output),'expires_at':'2099-01-01T00:00:00+00:00',
   'publication_authorized':False,'production_activation_authorized':False,'model_execution_authorized':False}
  self.pp=self.write('permit.json',self.permit)
 def write(self,name,obj):
  p=self.root/name;p.write_bytes(h.canonical(obj));return p
 def transport(self,archive=None,location=None,receipt=None,headers=None):
  return Transport({self.ru:Response(self.ru,self.raw if receipt is None else receipt),
   self.url:Response(self.url,status=302,headers={'Location':self.redirect if location is None else location}),
   self.redirect:Response(self.redirect,self.archive if archive is None else archive,headers=headers)})
 def runstage(self,t):
  with patch.object(s,'opener',return_value=t):return s.stage(self.dp,h.hash_file(self.dp)[0],self.pp,h.hash_file(self.pp)[0],self.output)
 def test_consumed_pinned_redirect_bytes_staged_atomic_and_inactive(self):
  t=self.transport();r=self.runstage(t)
  self.assertEqual(self.archive,(self.output/'inputs.tar.gz').read_bytes());self.assertEqual(self.raw,(self.output/'archive-receipt.json').read_bytes())
  self.assertFalse(r['installation']);self.assertFalse(r['activation']);self.assertFalse(r['actual_field_eligibility'])
  self.assertEqual([self.ru,self.url,self.redirect],[x[0] for x in t.requests]);self.assertTrue(all(0<x[1]<=5 for x in t.requests))
  self.assertEqual(2,len(r['responses']['archive']));self.assertNotIn('signature=',json.dumps(r))
  self.assertEqual([],list(self.root.glob('.alpine-fetch-*')))
 def test_truncation_digest_oversize_encoding_length_redirect_fail_without_output(self):
  factories=[lambda:self.transport(archive=self.archive[:-1]),lambda:self.transport(archive=b'x'*len(self.archive)),
   lambda:self.transport(archive=self.archive+b'x'),lambda:self.transport(headers={'Content-Encoding':'gzip'}),
   lambda:self.transport(headers={'Content-Length':'999'}),lambda:self.transport(location='http://example.org/unpinned')]
  for factory in factories:
   with self.subTest(factory=factory),self.assertRaises(h.InputError):self.runstage(factory())
   self.assertFalse(self.output.exists());self.assertEqual([],list(self.root.glob('.alpine-fetch-*')))
 def test_detached_receipt_conflict_stops_before_archive_request(self):
  d=json.loads(self.raw);d['bundle_manifest_sha256']='0'*64;raw=h.canonical(d)
  self.d['receipt'].update(bytes=len(raw),sha256=h.sha(raw));self.dp=self.write('descriptor.json',self.d)
  self.permit['subject_sha256']=h.hash_file(self.dp)[0];self.pp=self.write('permit.json',self.permit)
  t=self.transport(receipt=raw)
  with self.assertRaises(h.InputError):self.runstage(t)
  self.assertEqual(1,len(t.requests));self.assertFalse(self.output.exists())
 def test_unknown_urls_paths_protocols_and_stale_descriptor_reject_before_network(self):
  for url in ['http://github.com/a','https://github.com.evil.test/a','https://user:pass@github.com/a',
              'https://github.com:443/a','https://github.com/a#fragment','https://github.com/a\nX:y','file:///tmp/a']:
   with self.subTest(url=url),self.assertRaises(h.InputError):s.url(url)
  for mutate in [lambda d:d['archive'].__setitem__('bytes',True),lambda d:d['archive'].__setitem__('urls',[self.url]*5),
    lambda d:d.__setitem__('activation',True),lambda d:d['archive'].__setitem__('urls',[self.url.replace('/fixture-v1/','/latest/')])]:
   d=copy.deepcopy(self.d);mutate(d)
   with self.assertRaises(h.InputError):s.descriptor(d)
  self.dp.write_bytes(b'{}')
  with self.assertRaises(h.InputError):s.stage(self.dp,'f'*64,self.pp,h.hash_file(self.pp)[0],self.output)
 def test_last_valid_target_not_replaced_and_failed_permit_makes_no_request(self):
  self.output.mkdir();(self.output/'last-valid').write_text('keep')
  with self.assertRaises(h.InputError):self.runstage(self.transport())
  self.assertEqual('keep',(self.output/'last-valid').read_text())
  self.output.rename(self.root/'previous')
  for key,value in [('expires_at','2000-01-01T00:00:00+00:00'),('runtime_sha256','0'*64),('action','install-inputs-only'),('production_activation_authorized',True)]:
   p=copy.deepcopy(self.permit);p[key]=value;self.pp=self.write('permit.json',p);t=self.transport()
   with self.assertRaises(h.InputError):self.runstage(t)
   self.assertFalse(t.requests);self.assertFalse(self.output.exists())
 def test_deadline_storage_interruption_and_promotion_race_preserve_previous(self):
  with patch.object(s,'checkpoint',side_effect=h.InputError('timeout')),self.assertRaises(h.InputError):self.runstage(self.transport())
  self.assertFalse(self.output.exists())
  with patch.object(s.shutil,'disk_usage',return_value=type('Usage',(),{'free':1})()),self.assertRaises(h.InputError):self.runstage(self.transport())
  t=self.transport();t.responses[self.redirect].read=lambda n:(_ for _ in ()).throw(KeyboardInterrupt())
  with self.assertRaises(KeyboardInterrupt):self.runstage(t)
  self.assertFalse(self.output.exists());self.assertEqual([],list(self.root.glob('.alpine-fetch-*')))
  promote=h.promote
  def race(stage,target):
   target.mkdir();(target/'other-valid').write_text('keep');promote(stage,target)
  with patch.object(h,'promote',side_effect=race),self.assertRaises(h.InputError):self.runstage(self.transport())
  self.assertEqual('keep',(self.output/'other-valid').read_text())
 def test_no_ambient_proxy_no_autoredirect_and_legacy_still_disabled(self):
  transport=s.opener();self.assertTrue(any(isinstance(x,s.NoRedirect) for x in transport.handlers))
  self.assertIsNone(s.NoRedirect().redirect_request(None,None,302,'x',{},self.redirect))
  cfg=Path(h.__file__).parent/'config/alpine-daily-inputs.json'
  self.assertEqual('legacy-classified',h.resolve_hosted(cfg,'2026-12-03')['mode'])
 def test_default_cli_uses_owned_guard_and_closes_on_uncertain_cleanup(self):
  # No worker or network execution here: verify public CLI guard dispatch and failure sealing.
  from pipelines import historical_xc_benchmark as guard
  argv=['stage','--descriptor',str(self.dp),'--descriptor-sha256',h.hash_file(self.dp)[0],
        '--permit',str(self.pp),'--permit-sha256',h.hash_file(self.pp)[0],'--output',str(self.output)]
  resource={'returncode':1,'termination_reason':'wall_timeout','cleanup':{'termination_confirmed':True}}
  with patch.object(s.sys,'argv',argv),patch.object(guard,'run_guarded',return_value=resource) as run,self.assertRaises(h.InputError):s.main()
  self.assertEqual(60,run.call_args.kwargs['wall_seconds']);self.assertEqual(1024**3,run.call_args.kwargs['memory_bytes'])
  self.assertIn('--worker',run.call_args.args[0]);self.assertFalse(self.output.exists())
 def test_unknown_auto_redirect_and_duplicate_headers_reject_close_streams(self):
  for mutate in [lambda r:setattr(r,'url','https://github.com/unregistered'),
                 lambda r:r.headers.__setitem__('Content-Length','1'),
                 lambda r:r.headers.__setitem__('Content-Encoding','br')]:
   t=self.transport();r=t.responses[self.redirect];mutate(r)
   with self.assertRaises(h.InputError):self.runstage(t)
   self.assertTrue(r.closed);self.assertFalse(self.output.exists())
  t=self.transport();r=t.responses[self.url];r.headers['Location']=self.redirect
  with self.assertRaises(h.InputError):self.runstage(t)
  self.assertTrue(r.closed);self.assertFalse(self.output.exists())
 def test_slow_read_checkpoint_and_connection_error_fail_closed(self):
  t=self.transport();r=t.responses[self.redirect];real=r.read
  def expired(n):
   data=real(n)
   # Exercise checkpoint after returning bytes, not merely before opening.
   s.checkpoint(-1)
   return data
  r.read=expired
  with self.assertRaises(h.InputError):self.runstage(t)
  self.assertTrue(r.closed);self.assertFalse(self.output.exists())
  t=self.transport()
  def failed(*args,**kwargs):raise s.error.URLError('fictional connection unavailable')
  t.open=failed
  with self.assertRaises(h.InputError):self.runstage(t)
  self.assertFalse(self.output.exists())

 def test_private_worker_rejects_absent_supervisor_before_work(self):
  argv=['stage','--worker','--descriptor',str(self.dp),'--descriptor-sha256',h.hash_file(self.dp)[0],
        '--permit',str(self.pp),'--permit-sha256',h.hash_file(self.pp)[0],'--output',str(self.output)]
  with patch.object(s.sys,'argv',argv),patch.dict(s.os.environ,{},clear=True),patch.object(s,'stage') as worker,self.assertRaises(h.InputError):s.main()
  worker.assert_not_called()
 def test_actual_cli_guard_rejects_expired_permit_before_any_download(self):
  import subprocess,sys,os
  expired=copy.deepcopy(self.permit);expired['expires_at']='2000-01-01T00:00:00+00:00';p=self.write('expired.json',expired)
  env=dict(os.environ);env.pop('NN_GUARD_SCOPE',None)
  r=subprocess.run([sys.executable,'-B','-m','pipelines.alpine_release_stage',
    '--descriptor',str(self.dp),'--descriptor-sha256',h.hash_file(self.dp)[0],
    '--permit',str(p),'--permit-sha256',h.hash_file(p)[0],'--output',str(self.output)],
    stdout=subprocess.PIPE,stderr=subprocess.PIPE,env=env,timeout=15)
  self.assertNotEqual(0,r.returncode);self.assertIn(b'release staging failed/uncertain',r.stderr)
  self.assertFalse(self.output.exists());self.assertEqual([],list(self.root.glob('.alpine-fetch-*')))
