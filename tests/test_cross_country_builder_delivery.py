"""Future supplied normal caller fixture; no model/provider/price operations."""
import copy,csv,json,hashlib,shutil,subprocess
from pathlib import Path
from unittest.mock import patch
import unittest
from datetime import datetime,timezone
import test_cross_country_weekend_delivery as base
from pipelines import cross_country_weekend_delivery as delivery
from pipelines import cross_country_builder_delivery as builder
from pipelines import cross_country_fantasy_prices as prices
from pipelines.cross_country_fantasy_contract import PRICE_SOURCE
from openpyxl import load_workbook

REAL_FANTASY=delivery.fantasy_product
REPO=Path(__file__).parents[1]
@unittest.skipUnless(shutil.which('Rscript'),'actual source-only typed R preflight required')
class CallerTests(unittest.TestCase):
 def setUp(self):
  base.DeliveryTests.setUp(self)
  clock=patch.object(delivery,'now',return_value=datetime(2031,1,3,13,tzinfo=timezone.utc));clock.start();self.addCleanup(clock.stop)
 write_model=base.DeliveryTests.write_model
 seal_phase=base.DeliveryTests.seal_phase
 admission=base.DeliveryTests.admission
 def request(self):
  shared=self.ski/'elo/python/ski/polars';shared.mkdir(parents=True)
  names=['athlete_registry_tools','cross_country_athlete_registry','cross_country_prediction_sources']
  for name in names:shutil.copyfile(REPO/'tests/fixtures/registry_display_api'/(name+'.py'),shared/(name+'.py'))
  def git(*args):return subprocess.check_output(['git','-C',str(self.ski),*args],stderr=subprocess.DEVNULL).decode().strip()
  git('init','-q');git('add','.');git('-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','fictional accepted source')
  revision=git('rev-parse','HEAD');meta=delivery.read(self.root/'run_metadata.json');meta.update(ski_commit=revision,started_at='2031-01-03T12:00:00Z');delivery.write(self.root/'run_metadata.json',meta)
  display=dict(schema_version='accepted-registry-display-source/v1',accepted_revision=revision,modules={},resource=None)
  for name in names:
   p=shared/(name+'.py');display['modules'][name]=dict(git_blob=git('rev-parse',revision+':elo/python/ski/polars/'+name+'.py'),sha256=delivery.export.digest(p),bytes=p.stat().st_size)
  fixtures=self.root/'request';fixtures.mkdir()
  rules=dict(version='fictional-rules/v1',season='2031',budget_price_units=100000,roster_by_sex={s:dict(exact=8,max=8) for s in ['M','L']},authority_ref='fictional-rule-evidence',selection_deadline_utc=self.authority['fantasy_deadline_utc'])
  docs={'display_authority':display,'rules':dict(schema_version='qualified-fantasy-individual-rules/v1',source_ref='fictional-official-rules',rules=rules),'game_schema':dict(schema_version='qualified-fantasy-catalogue-schema/v1',source_url=PRICE_SOURCE,game_id_field='id',authority_ref='fictional-native-id-schema')}
  request=dict(schema_version=builder.SCHEMA,logical_date=base.DAY,target_scope='ordinary_events_only')
  for name,doc in docs.items():
   p=fixtures/(name+'.json');delivery.write(p,doc);request[name]=dict(path=p.name,sha256=delivery.export.digest(p))
  path=fixtures/'request.json';delivery.write(path,request);self.args.builder_request=path;self.args.builder_request_sha256=delivery.export.digest(path)
 def model_with_audit(self,args,report,save):
  self.write_model(args,report,save)
  output=self.root/'predictions'/base.DAY.replace('-','');book=load_workbook(output/'weekend_fantasy_inputs.xlsx')
  for row in book['Ladies Full Pool'].iter_rows(min_row=2):row[1].value=str(4000000+int(row[0].value))
  book.save(output/'weekend_fantasy_inputs.xlsx')
  rows=[]
  for sex in ['M','L']:
   for i in range(1,9):rows.append(dict(schema_version='nordicnumbers.xc-weekend-points-audit/v1',logical_date=base.DAY,sex=sex,race_index='1',race_distance='Sprint',race_technique='F',canonical_athlete_id=str(i),scoring_target='WC_finish_points_score',q_after_quota='1' if i<=2 else '0',conditional_wc_finish_points_score=str(60+i) if i<=2 else ''))
  with (output/'weekend_points_audit.csv').open('w',newline='') as f:
   w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
 def catalog(self):
  return [dict(id=10000+(0 if sex=='M' else 100)+i,athlete_id=str((3000000 if sex=='M' else 4000000)+i),name=f'Athlete {i}',price=4000,country='NOR',gender='m' if sex=='M' else 'f',active=True,is_team=False) for sex in ['M','L'] for i in range(1,9)]+[dict(id=999999,athlete_id='9999999',name='No Model',price=1000,country='NOR',gender='m',active=True,is_team=False)]
 def run_ready(self,fail_dp=False):
  with patch.object(delivery,'fantasy_product',REAL_FANTASY),patch.object(delivery,'model_once',self.model_with_audit),patch.object(prices,'fetch_price_payload',return_value=json.dumps(self.catalog()).encode()) as fetch,patch.object(delivery,'seal_optional_capture',return_value={'state':'retained'}),patch('pipelines.cross_country_fantasy_optimizer.optimize_fantasy_teams',side_effect=ValueError('optional DP fixture failure') if fail_dp else None,return_value={'status':'candidate'}):
   report=delivery.run(self.args);self.assertEqual(fetch.call_count,1)
  return report
 def test_actual_normal_once_audit_saved_price_pool_builder_independent_of_DP(self):
  self.request();report=self.run_ready(fail_dp=True)
  self.assertEqual(self.calls,1);self.assertEqual(report['products']['race_picks']['state'],'ready');self.assertEqual(report['products']['fantasy']['state'],'failed');self.assertEqual(report['products']['builder']['state'],'ready')
  data=delivery.read(Path(report['products']['builder']['dataset']));self.assertEqual(len(data['athletes']),17);self.assertEqual(data['units'],'legacy_surrogate');self.assertEqual(len(data['events']),2)
  actor=next(a for a in data['athletes'] if a['sex']=='M' and a['local_id']=='1');self.assertEqual(actor['projections'][0]['conditional_mean_points'],61);self.assertEqual(actor['projections'][0]['participation_state'],'confirmed_starter')
  self.assertEqual(actor['projections'][1]['applicability'],'not_applicable');self.assertEqual(data['events'][0]['startlist']['state'],'confirmed')
  post=(self.root/'delivery/weekly-candidate/content/post/weekly-picks/20310104.md').read_text();self.assertIn('fantasy-team-builder data=',post)
  self.assertEqual(delivery.read(self.root/'delivery/weekly-candidate/data/fantasy-team-builder/20310104.json'),data)
  fragment=next((self.root/'delivery/export/publication').glob('*.md'));self.assertNotIn('fantasy-team-builder',fragment.read_text())
  first=delivery.read(self.root/'delivery/status.json');self.assertEqual(delivery.run(self.args),first);self.assertEqual(self.calls,1)
  sealed=(self.root/'delivery/builder/status.json').read_bytes();builder.finish(self.args,{},clock=datetime(2032,1,1,tzinfo=timezone.utc));self.assertEqual((self.root/'delivery/builder/status.json').read_bytes(),sealed)
  self.args.builder_output=self.root.parent/'qualification'
  with patch.object(prices,'fetch_price_payload',side_effect=AssertionError('qualification cannot acquire prices')):
   qualified=delivery.qualify_builder(self.args)
  self.assertEqual(qualified['state'],'ready');self.assertEqual(delivery.read(self.root/'delivery/status.json'),first);self.assertEqual(self.calls,1)
 @unittest.skipUnless(shutil.which('hugo'),'actual isolated normal Hugo renderer required')
 def test_normal_post_render_and_installer_admit_only_sealed_builder_candidate(self):
  from pipelines import cross_country_weekend_publication as publication
  self.request();r=self.run_ready(fail_dp=True)
  theme=self.blog/'themes/white/layouts/_default';theme.mkdir(parents=True)
  (theme/'single.html').write_text('<!doctype html><html><head><title>{{ .Title }}</title></head><body>{{ .Content }}</body></html>')
  for rel in ['layouts/shortcodes/cross-country/datatable.html','layouts/shortcodes/fantasy-team-builder.html','static/js/fantasy-team-builder.js','static/css/fantasy-team-builder.css']:
   dest=self.blog/rel;dest.parent.mkdir(parents=True,exist_ok=True);shutil.copyfile(REPO/rel,dest)
  candidate=self.root/'delivery/weekly-candidate';site=self.root/'rendered';receipt=self.root/'render.json'
  rendered=publication.render_weekend_candidate(blog_root=self.blog,candidate_root=candidate,logical_date=__import__('datetime').date.fromisoformat(base.DAY),destination=site,report_path=receipt)
  self.assertEqual(rendered['status'],'passed');self.assertTrue((site/'js/fantasy-team-builder.js').exists())
  html=(site/'post/weekly-picks/20310104/index.html').read_text();self.assertIn('fantasy-team-builder/v2',html);self.assertIn('legacy_surrogate',html)
  target=self.root/'mock-install';target.mkdir();(target/'.git').write_text('gitdir: fictional')
  paths=publication.install_weekend_candidate(candidate_root=candidate,render_report_path=receipt,rendered_site_root=site,logical_date=__import__('datetime').date.fromisoformat(base.DAY),repository_root=target)
  self.assertIn(Path('data/fantasy-team-builder/20310104.json'),paths)
  (target/'data/fantasy-team-builder/20310104.json').write_text('different existing first output')
  with self.assertRaisesRegex(publication.WeekendPublicationError,'first builder'):
   publication.install_weekend_candidate(candidate_root=candidate,render_report_path=receipt,rendered_site_root=site,logical_date=__import__('datetime').date.fromisoformat(base.DAY),repository_root=target)
 def test_explicit_normal_snapshot_policy_still_verifies_pinned_resolver_code(self):
  self.request();request=delivery.read(self.args.builder_request);path=self.args.builder_request.parent/request['display_authority']['path'];authority=delivery.read(path);authority['accepted_revision']='normal_run_ski_commit';delivery.write(path,authority);request['display_authority']['sha256']=delivery.export.digest(path);delivery.write(self.args.builder_request,request);self.args.builder_request_sha256=delivery.export.digest(self.args.builder_request)
  r=self.run_ready(fail_dp=True);self.assertEqual(r['products']['builder']['state'],'ready')
  prepared=delivery.read(self.root/'delivery/builder/prepared.json');self.assertEqual(prepared['display_authority']['accepted_revision'],delivery.read(self.root/'run_metadata.json')['ski_commit'])
 def test_stage_unsupported_never_blocks_ordinary_siblings(self):
  self.request();path=self.root/'runtime/weekends.csv';rows=delivery.export.rows(path)
  for row in rows:row['Stage']='1'
  with path.open('w',newline='') as f:
   w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
  plan=delivery.export.select_plan(rows,base.DAY,self.authority)
  status=builder.prepare(self.args,self.authority,plan,clock=delivery.now());self.assertEqual(status['state'],'unsupported');self.assertFalse(builder.price_kwargs(self.args))
 def test_missing_saved_audit_pending_not_refit(self):
  self.request()
  def model(args,report,save):
   self.model_with_audit(args,report,save);(self.root/f'predictions/{base.DAY.replace("-", "")}/weekend_points_audit.csv').unlink()
  with patch.object(delivery,'fantasy_product',REAL_FANTASY),patch.object(delivery,'model_once',model),patch.object(prices,'fetch_price_payload',return_value=json.dumps(self.catalog()).encode()),patch.object(delivery,'seal_optional_capture',return_value={'state':'retained'}),patch('pipelines.cross_country_fantasy_optimizer.optimize_fantasy_teams',side_effect=ValueError('optional DP fixture failure')):
   r=delivery.run(self.args)
  self.assertEqual(self.calls,1);self.assertEqual(r['products']['race_picks']['state'],'ready');self.assertEqual(r['products']['builder']['state'],'pending');self.assertIn('do not refit',r['products']['builder']['reason'])
 def test_partial_and_missing_rosters_have_explicit_product_status(self):
  for a in self.masks['athletes']:
   for e in a['events']:e.update(official=False,announced=False,probability=None)
  self.request();r=self.run_ready(fail_dp=True);self.assertEqual(r['products']['builder']['state'],'ready')
  self.assertTrue(all(x['list_state']=='missing' for x in r['products']['builder']['roster_observations'].values()))
 def test_partial_roster_is_not_promoted_to_confirmed(self):
  for a in self.masks['athletes']:
   for e in a['events']:e.update(official=False,announced=False,probability=None)
  self.masks['athletes'][0]['events'][0].update(announced=True,probability=1)
  self.request();r=self.run_ready(fail_dp=True);self.assertEqual(r['products']['builder']['state'],'ready')
  self.assertEqual(r['products']['builder']['roster_observations']['903']['list_state'],'partial')
  data=delivery.read(Path(r['products']['builder']['dataset']));self.assertEqual(data['events'][0]['startlist']['state'],'partial')
 def test_audit_wrong_route_duplicate_or_conditional_missing_rejects(self):
  self.request();(self.root/'delivery').mkdir();self.model_with_audit(self.args,{'model':{}},lambda:None)
  plan=delivery.export.select_plan(self.schedule,base.DAY,self.authority);p=self.root/f'predictions/{base.DAY.replace("-", "")}/weekend_points_audit.csv';rows=delivery.export.rows(p);rows[0]['conditional_wc_finish_points_score']=''
  with p.open('w',newline='') as f:
   w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
  with self.assertRaisesRegex(ValueError,'positive-q'):builder.audit_transport(p,plan,self.root/'bad.csv',base.DAY)

class PureAuditTests(unittest.TestCase):
 def setUp(self):
  import tempfile
  from types import SimpleNamespace
  self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.root=Path(self.temp.name)
  self.plan=[dict(sex=s,race_index=1,source_race_id=n,final_native_id=f,distance='Sprint',technique='F') for s,n,f in [('M','901','903'),('L','902','904')]]
  self.rows=[dict(schema_version='nordicnumbers.xc-weekend-points-audit/v1',logical_date=base.DAY,sex=s,race_index='1',race_distance='Sprint',race_technique='F',canonical_athlete_id=i,scoring_target='WC_finish_points_score',q_after_quota=q,conditional_wc_finish_points_score=mu) for s,i,q,mu in [('M','-110925','0',''),('L','42','0.75','60.125')]]
  self.args=SimpleNamespace(root=self.root,builder_request=None)
 def audit(self):
  p=self.root/'audit.csv'
  with p.open('w',newline='') as f:
   w=csv.DictWriter(f,fieldnames=list(self.rows[0]));w.writeheader();w.writerows(self.rows)
  return p
 def test_pure_copy_preserves_q0_unknown_mu_signed_identity_and_location(self):
  p=self.audit();before=p.read_bytes();builder.audit_transport(p,self.plan,self.root/'out.csv',base.DAY);out=delivery.export.rows(self.root/'out.csv')
  self.assertEqual(p.read_bytes(),before);self.assertEqual(out[0]['canonical_athlete_id'],'-110925');self.assertEqual(out[0]['mean_points'],'');self.assertEqual(out[1]['mean_points'],'60.125');self.assertEqual(out[1]['p_start'],'0.75');self.assertTrue(all(r['units']=='legacy_surrogate' for r in out))
 def test_duplicate_or_missing_physical_event_cannot_be_silent(self):
  self.rows.append(copy.deepcopy(self.rows[0]))
  with self.assertRaisesRegex(ValueError,'duplicate'):builder.audit_transport(self.audit(),self.plan,self.root/'out.csv',base.DAY)
  self.rows=self.rows[:1]
  with self.assertRaisesRegex(ValueError,'missing'):builder.audit_transport(self.audit(),self.plan,self.root/'out.csv',base.DAY)
 def test_nonfinite_or_wrong_source_definition_rejected(self):
  self.rows[1]['q_after_quota']='NaN'
  with self.assertRaises(ValueError):builder.audit_transport(self.audit(),self.plan,self.root/'out.csv',base.DAY)
  self.rows[1]['q_after_quota']='0.75';self.rows[1]['scoring_target']='official_fantasy_points'
  with self.assertRaisesRegex(ValueError,'definition'):builder.audit_transport(self.audit(),self.plan,self.root/'out.csv',base.DAY)
 def test_old_sealed_four_product_report_reuse_emits_builder_pending_without_refit(self):
  import os,sys,io
  from types import SimpleNamespace
  report={'products':{p:{'state':'pending'} for p in ['race_picks','weekly','fantasy','market']}}
  output=self.root/'outputs.txt'
  args=['delivery','run','--root',str(self.root),'--blog-root',str(self.root),'--data-root',str(self.root),'--source-schedule',str(self.root/'schedule'),'--ski-repository',str(self.root),'--logical-date',base.DAY]
  with patch.object(sys,'argv',args),patch.dict(os.environ,{'GITHUB_OUTPUT':str(output)}),patch.object(delivery,'run',return_value=copy.deepcopy(report)),patch('sys.stdout',new_callable=io.StringIO):delivery.main()
  self.assertIn('builder_ready=false',output.read_text());self.assertNotIn('builder',report['products'])
 def test_no_request_is_pending_not_execution_or_input_acquisition(self):
  status=builder.prepare(self.args,{},[],clock=datetime.now(timezone.utc));self.assertEqual(status['state'],'pending');self.assertFalse((self.root/'delivery').exists())
 def test_changed_request_hash_fails_optional_product_before_sources(self):
  p=self.root/'request.json';p.write_text('{}');self.args.builder_request=p;self.args.builder_request_sha256='0'*64
  status=builder.prepare(self.args,{},[],clock=datetime.now(timezone.utc));self.assertEqual(status['state'],'failed');self.assertIn('pin differs',status['reason'])

class NativeCatalogueTests(unittest.TestCase):
 # Exact accepted401 source-fixture setup, isolated per test; no R or real data.
 def setUp(self):
  import test_fantasy_builder_integration as verified
  verified.IntegrationTests.setUp(self)
 repin_resource=__import__('test_fantasy_builder_integration').IntegrationTests.repin_resource
 capture=__import__('test_fantasy_builder_integration').IntegrationTests.capture
 def native(self):
  for row in self.catalog:
   row.pop('id');row['links']={'self':'https://www.fantasyxc.se/api/athletes/'+str(row['athlete_id'])}
 def test_literal_native_athlete_id_self_resource_namespace_not_FIS_inference(self):
  self.native()
  for row in self.pred:row['fis_code']=''
  out,r=self.capture('native',builder_game_id_field='athlete_id')
  self.assertEqual(r['status'],'candidate');self.assertEqual(r['builder_pool']['status'],'exported_pool_only')
  pool=delivery.read(out/'fantasy_builder_pool.json');a=next(a for a in pool['athletes'] if a['local_id']=='42')
  self.assertEqual(a['game_id'],'300000');self.assertIsNone(a['fis_code']);self.assertEqual(a['label'],'Shared Name')
  self.assertEqual(a['source_label'],'Model M0');self.assertEqual(a['identity_bridge']['version'],'exact_active_name_tokens')
 def test_forged_game_self_link_is_optional_failure_not_normal_admission_change(self):
  self.native();self.catalog[0]['links']['self']='https://www.fantasyxc.se/api/athletes/wrong'
  out,r=self.capture('bad-native',builder_game_id_field='athlete_id')
  self.assertEqual(r['status'],'candidate');self.assertEqual(r['builder_pool']['status'],'failed_nonblocking');self.assertFalse((out/'fantasy_builder_pool.json').exists())

class WorkflowBuilderTests(unittest.TestCase):
 def test_normal_sparse_and_request_discovery_only_no_added_dispatch_input(self):
  import yaml
  path=REPO/'.github/workflows/cross-country-weekend-shadow.yml';text=path.read_text();obj=yaml.safe_load(text);self.assertIn('cross_country_builder_delivery.py',text);self.assertIn('athlete_registry_tools.py',text);self.assertIn("pattern='test_cross_country_builder_delivery.py'",text);self.assertIn('Set up existing Hugo version',text)
  self.assertIn('git ls-files --error-unmatch -- "$requested"',text);self.assertIn('"${builder_args[@]}"',text)
  on=obj.get('on',obj.get(True));self.assertNotIn('builder_request',on['workflow_dispatch']['inputs'])
if __name__=='__main__':unittest.main()
