"""Actual normal join -> accepted source loader -> pool; no ambient modules/data."""
import copy
from datetime import date,datetime,timezone
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import types
import unittest
from unittest.mock import patch
from pipelines import cross_country_fantasy_prices as prices
from pipelines.registry_display_source import accepted_display_api,MODULES,DIRECTORY

def sha(p):return hashlib.sha256(Path(p).read_bytes()).hexdigest()
class IntegrationTests(unittest.TestCase):
 def setUp(self):
  self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
  shared=self.root/DIRECTORY;shared.mkdir(parents=True)
  fixture=Path(__file__).with_name('fixtures')/'registry_display_api'
  for name in MODULES:shutil.copyfile(fixture/(name+'.py'),shared/(name+'.py'))
  def git(*args):return subprocess.check_output(['git','-C',str(self.root),*args],stderr=subprocess.DEVNULL).decode().strip()
  git('init','-q');git('add','.');git('-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','fictional accepted source fixture')
  rev=git('rev-parse','HEAD')
  self.authority=dict(schema_version='accepted-registry-display-source/v1',source_root=str(self.root),accepted_revision=rev,modules={},resource=None)
  for name in MODULES:
   p=shared/(name+'.py');self.authority['modules'][name]=dict(git_blob=git('rev-parse',rev+':'+DIRECTORY+'/'+name+'.py'),sha256=sha(p),bytes=p.stat().st_size)
  resource=shared/'athlete_display_names.json'
  resource.write_text(json.dumps(dict(schema_version='nordicnumbers.athlete-display-names/v1',overrides=[dict(sector='CC',sex='M',local_id='42',source_role='canonical_local',display_name='Shared Name',active=True,source_names=['Model M0'],previous_display_names=[],reason='Fictional') ])))
  self.resource=resource;self.repin_resource()
  self.pred=[];self.catalog=[]
  for sex,gender,offset in [('M','m',300000),('L','f',400000)]:
   for i in range(8):
    local='42' if sex=='M' and i==0 else ('-110925' if sex=='L' and i==0 else str(offset+i))
    self.pred.append(dict(canonical_athlete_id=local,fis_code=str(offset+i),canonical_name=f'Model {sex}{i}',canonical_nation='NOR',sex=sex,total_points=10,total_safe=8,total_upside=12,sprint_points=5,distance_points=5,sprint_races_count=1,distance_races_count=1))
    self.catalog.append(dict(id=offset+100+i,athlete_id=str(offset+i),name=f'Model {sex}{i}',price=4000,country='NOR',gender=gender,active=True,is_team=False))
  self.catalog.append(dict(id=42,athlete_id='990001',name='Game Only',price=2000,country='NOR',gender='m',active=True,is_team=False))
  self.book=self.root/'normal.xlsx';self.book.write_bytes(b'supplied workbook boundary')
 def repin_resource(self):self.authority['resource']=dict(sha256=sha(self.resource),bytes=self.resource.stat().st_size)
 def capture(self,name,enabled=True,**kw):
  out=self.root/name;kwargs=dict(builder_game_id_field='id',builder_display_authority=self.authority) if enabled else {};kwargs.update(kw)
  with patch.object(prices,'_prediction_rows',return_value=(copy.deepcopy(self.pred),'1'*64)),patch.object(prices,'fetch_price_payload',return_value=json.dumps(self.catalog).encode()):
   r=prices.capture_and_enrich_prices(workbook_path=self.book,logical_date=date(2031,1,4),random_seed=20261127,n_simulations=1000,output_dir=out,report_path=out/'report.json',now=lambda:datetime(2031,1,3,12,tzinfo=timezone.utc),**kwargs)
  return out,r
 def test_complete_normal_game_admission_shared_display_and_unknown_catalogue(self):
  original=copy.deepcopy(self.pred);out,r=self.capture('pool');self.assertEqual(r['status'],'candidate');self.assertEqual(self.pred,original)
  p=json.loads((out/'fantasy_builder_pool.json').read_text());self.assertEqual(len(p['athletes']),17)
  actor=next(a for a in p['athletes'] if a['local_id']=='42');self.assertEqual(actor['label'],'Shared Name');self.assertEqual(actor['source_label'],'Model M0')
  game=next(a for a in p['athletes'] if a['game_id']=='42');self.assertEqual(game['label'],'Game Only');self.assertIsNone(game['legacy_weekend_summary'])
  self.assertIn('-110925',[a['local_id'] for a in p['athletes']]);self.assertFalse(p['ui_dataset_ready'])
 def test_default_byte_parity_and_optional_failure_independent(self):
  a,ra=self.capture('a',False);b,rb=self.capture('b',False);self.assertEqual(ra,rb)
  for f in ['report.json','fantasy_priced_inputs.json']:self.assertEqual((a/f).read_bytes(),(b/f).read_bytes())
  c,rc=self.capture('c');self.assertEqual((a/'fantasy_priced_inputs.json').read_bytes(),(c/'fantasy_priced_inputs.json').read_bytes())
  self.authority['accepted_revision']='f'*40
  d,rd=self.capture('d');self.assertEqual(rd['status'],'candidate');self.assertEqual(rd['builder_pool']['status'],'failed_nonblocking')
 def test_no_ambient_module_or_path_leak_even_adjacent_sentinel(self):
  previous={n:sys.modules.get(n) for n in MODULES};sentinels={n:types.ModuleType(n) for n in MODULES};path=sys.path[:]
  try:
   sys.modules.update(sentinels);out,r=self.capture('isolated');self.assertEqual(r['builder_pool']['status'],'exported_pool_only')
   self.assertEqual(sys.path,path)
   for n in MODULES:self.assertIs(sys.modules[n],sentinels[n])
  finally:
   for n in MODULES:
    sys.modules.pop(n,None)
    if previous[n] is not None:sys.modules[n]=previous[n]
 def test_dependency_resource_and_coherent_rehash_cannot_change_git_source(self):
  p=self.root/DIRECTORY/'athlete_registry_tools.py';p.write_text(p.read_text()+'\n# changed\n')
  self.authority['modules']['athlete_registry_tools'].update(sha256=sha(p),bytes=p.stat().st_size)
  _,r=self.capture('forged');self.assertEqual(r['builder_pool']['status'],'failed_nonblocking')
 def test_changed_resource_rejected_and_failure_restores_imports(self):
  before=sys.path[:];modules={n:sys.modules.get(n) for n in MODULES};self.resource.write_text('{}')
  _,r=self.capture('resource');self.assertEqual(r['builder_pool']['status'],'failed_nonblocking');self.assertEqual(sys.path,before)
  for n in MODULES:self.assertIs(sys.modules.get(n),modules[n])
 def test_absent_resource_neutral(self):
  self.resource.unlink();self.authority['resource']=None
  out,r=self.capture('absent');p=json.loads((out/'fantasy_builder_pool.json').read_text());self.assertEqual(next(a for a in p['athletes'] if a['local_id']=='42')['label'],'Model M0')
 def test_source_changed_during_export_rejected(self):
  with self.assertRaisesRegex(ValueError,'resource differs'):
   with accepted_display_api(self.authority):self.resource.write_text('{}')
 def test_missing_native_game_key_and_label_key_never_substitute(self):
  for a in self.catalog:a.pop('id')
  _,r=self.capture('missing');self.assertEqual(r['status'],'candidate');self.assertEqual(r['builder_pool']['status'],'failed_nonblocking')
  _,r=self.capture('label',builder_game_id_field='name');self.assertEqual(r['builder_pool']['status'],'failed_nonblocking')
 def test_normal_CLI_defaults_preserved_and_explicit_builder_authority_bound(self):
  import io
  receipt=self.root/'authority.json';receipt.write_text(json.dumps(self.authority));pin=sha(receipt)
  argv=['prices','--workbook',str(self.book),'--logical-date','2031-01-04','--random-seed','20261127','--n-simulations','1000','--output-dir',str(self.root/'cli'),'--report',str(self.root/'cli-report.json')]
  with patch.object(sys,'argv',argv),patch.object(prices,'capture_and_enrich_prices',return_value={}) as call,patch('sys.stdout',new_callable=io.StringIO):
   self.assertEqual(prices.main(),0);self.assertNotIn('builder_display_authority',call.call_args.kwargs)
  extra=['--builder-game-id-field','id','--builder-display-authority',str(receipt),'--builder-display-authority-sha256',pin]
  with patch.object(sys,'argv',argv+extra),patch.object(prices,'capture_and_enrich_prices',return_value={}) as call,patch('sys.stdout',new_callable=io.StringIO):
   self.assertEqual(prices.main(),0);self.assertEqual(call.call_args.kwargs['builder_display_authority'],self.authority)
  with patch.object(sys,'argv',argv+extra[:-1]+['0'*64]),patch.object(prices,'capture_and_enrich_prices') as call,patch('sys.stderr',new_callable=io.StringIO):
   with self.assertRaises(SystemExit):prices.main()
   call.assert_not_called()
if __name__=='__main__':unittest.main()
