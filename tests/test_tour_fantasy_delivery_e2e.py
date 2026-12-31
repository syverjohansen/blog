"""Actual synthetic current-type delivery seam; external authority is fictional here."""
from pathlib import Path
from datetime import datetime,timezone,timedelta
import copy,csv,hashlib,importlib.util,json,os,shutil,subprocess,sys,unittest
from unittest.mock import patch,MagicMock

REPO=Path(__file__).resolve().parents[1]

def sha(body):return hashlib.sha256(body).hexdigest()
def write(path,value):path.write_text(json.dumps(value,sort_keys=True,ensure_ascii=False,separators=(',',':'))+'\n')
def descriptor(path):
 b=path.read_bytes();return {'path':str(path),'bytes':len(b),'sha256':sha(b)}

class DeliveryE2E(unittest.TestCase):
 @unittest.skipUnless(os.environ.get('TOUR_FANTASY_DELIVERY_E2E_REQUIRED')=='1','dedicated real CLI/R/Hugo job only')
 def test_actual_delivery_cli_and_hugo(self):
  source=os.environ['RUNTIME_SKI_SOURCE'];rscript=os.environ.get('TOUR_FANTASY_RSCRIPT') or shutil.which('Rscript');self.assertTrue(rscript,'actual R required in dedicated delivery E2E');root=Path(os.environ['TOUR_FANTASY_DELIVERY_WORKSPACE']);root.mkdir(parents=True,exist_ok=False)
  spec=importlib.util.spec_from_file_location('delivery_fixture',REPO/'tests/fixtures/tour_fantasy/fixture_builder.py');f=importlib.util.module_from_spec(spec);spec.loader.exec_module(f)
  path,m=f.build_inputs(root/'inputs',source,rscript,legacy_metadata=True);m['fixture']=False;m['plan']['fixture']=False;m['purpose']='FANTASY_POST_DELIVERY';m['run_id']='fictional-real-typed-delivery'
  # Official-shaped fictional inputs test real mode/provenance mechanics. This
  # external receipt never constitutes user adoption/current-data authority.
  ctx=m['plan']['contexts'][-1];ctx['field_source']='OFFICIAL';ctx['source_url']='fixture://official-first-race'
  policy='EXACT_OFFICIAL_FIS_CODE_ACTIVE_PRICE_V1';m['game_price_policy']=policy
  prices=json.loads(Path(m['inputs']['prices']['path']).read_bytes())
  # Add ORIGINAL official codes to the normal fixture's native-only source rows.
  # Actor2 deliberately disagrees with its still-priced, accepted registry code:
  # it must be excluded by the price gate before the registry can rescue it.
  for sex in ['M','L']:
   sex_prices=[r for r in prices if r['gender']==('M' if sex=='M' else 'F')]
   for actor,price in zip(m['current_field'][sex][:-1],sex_prices):actor['fis_code']=str(price['athlete_id'])
   m['current_field'][sex][1]['fis_code']='9998001' if sex=='M' else '9998002'
  ctx['field_sha256']=sha(f.canonical(m['current_field']));write(path,m)
  from pipelines.cross_country_tour_fantasy import select_current_field
  from pipelines.cross_country_fantasy_prices import _active_priced_predictions,SCOPED_PRICE_BRIDGES
  # Actual tiny registry API, no model/registry stubs; malformed records affect
  # only their actor, and every rejected actor has model_id=None before fit.
  baseline=copy.deepcopy(m);selected_plan=copy.deepcopy(m['plan']);select_current_field(baseline,selected_plan)
  self.assertEqual([sum(a.get('model_id') is not None for a in selected_plan['contexts'][-1]['fields'][sex]) for sex in ['M','L']],[9,9])
  for sex in ['M','L']:
   for original,selected in zip(m['current_field'][sex],selected_plan['contexts'][-1]['fields'][sex]):
    if selected.get('model_id') is not None:self.assertEqual((selected['name'],selected['nation']),(original['name'],original['nation']))
  negatives=[('inactive','NO_ACTIVE_EXACT_CODE_PRICE'),('team','NO_ACTIVE_EXACT_CODE_PRICE'),('wrong-sex','EXACT_CODE_PRICE_SEX_MISMATCH'),('duplicate','NON_UNIQUE_ACTIVE_EXACT_CODE_PRICE'),('zero','INVALID_EXACT_CODE_PRICE'),('fractional','INVALID_EXACT_CODE_PRICE')]
  for kind,reason in negatives:
   variant=copy.deepcopy(m);changed=copy.deepcopy(prices);code=variant['current_field']['M'][0]['fis_code'];row=next(r for r in changed if str(r['athlete_id'])==code)
   if kind=='inactive':row['active']=False
   elif kind=='team':row['is_team']=True
   elif kind=='wrong-sex':row['gender']='F'
   elif kind=='duplicate':changed.append(copy.deepcopy(row))
   elif kind=='zero':row['price']=0
   else:row['price']=1.5
   pricepath=root/('prices-'+kind+'.json');write(pricepath,changed);variant['inputs']['prices']=descriptor(pricepath)
   vp=copy.deepcopy(variant['plan']);select_current_field(variant,vp);actors=vp['contexts'][-1]['fields'];held=actors['M'][0]
   self.assertIsNone(held['model_id']);self.assertEqual(held['input_pending_reason'],reason)
   self.assertEqual(actors['L'],selected_plan['contexts'][-1]['fields']['L'])
   self.assertEqual(actors['M'][1:],selected_plan['contexts'][-1]['fields']['M'][1:])
  # This existing bridge CAN rescue the old helper, but cannot rescue an
  # unmatched ORIGINAL official code through the delivery selector.
  key,bridge=next(iter(SCOPED_PRICE_BRIDGES.items()))
  bridgeprice={'athlete_id':int(bridge['fis_code']),'name':bridge['price_name'],'country':bridge['price_country'],'gender':bridge['price_gender'],'price':500,'active':True,'is_team':False}
  rescued,_=_active_priced_predictions([{'sex':key[0],'canonical_athlete_id':key[1],'canonical_name':key[2],'canonical_nation':key[3],'fis_code':''}],[bridgeprice]);self.assertEqual(rescued[0]['identity_match_method'],'root_curated_official_profile_price_bridge')
  variant=copy.deepcopy(m);variant['current_field']['L'][1].update(canonical_athlete_id=key[1],name=key[2],nation=key[3]);bp=root/'prices-bridge.json';write(bp,prices+[bridgeprice]);variant['inputs']['prices']=descriptor(bp);vp=copy.deepcopy(variant['plan']);vp['contexts'][-1]['field_sha256']=sha(f.canonical(variant['current_field']));select_current_field(variant,vp)
  self.assertIsNone(vp['contexts'][-1]['fields']['L'][1]['model_id']);self.assertEqual(vp['contexts'][-1]['fields']['L'][1]['input_pending_reason'],'NO_ACTIVE_EXACT_CODE_PRICE')
  now=datetime.now(timezone.utc);lease={'status':'LEASED','candidate':'TOUR_FINAL_FIS50_ELO_FC_HISTORY_V2','issued_utc':(now-timedelta(seconds=2)).isoformat(),'expires_utc':(now+timedelta(minutes=10)).isoformat(),'model_version':m['model_version'],'input_manifest_sha256':sha(path.read_bytes()),'model_source_sha256':sha((REPO/'pipelines/resources/tour_fantasy_history_v2/model.R').read_bytes())}
  receipt={'status':'USER_ADMITTED_FOR_THIS_FANTASY_DELIVERY_STAGED_FORECAST_ONLY','purpose':'FANTASY_POST_DELIVERY','data_origin':'FICTIONAL_SOURCE_ACCEPTANCE','fixture':False,'publication':'disabled','model_version':m['model_version'],'model_source_sha256':lease['model_source_sha256'],'input_manifest_sha256':sha(path.read_bytes()),'raw_field_sha256':sha(f.canonical(m['current_field'])),'price_sha256':m['inputs']['prices']['sha256'],'selection_contract':'SELECT_ELIGIBLE_BEFORE_MATH_V1','game_price_policy':policy}
  rp=root/'SYNTHETIC-MODEL-RECEIPT.json';write(rp,receipt);lease['model_admission_receipt_sha256']=sha(rp.read_bytes());lp=root/'SYNTHETIC-OPERATION-LEASE.json';write(lp,lease);ad=root/'SYNTHETIC-ADMISSION.json';write(ad,{'lease':descriptor(lp),'model_receipt':descriptor(rp)})
  output=root/m['run_id'];cmd=[sys.executable,'-B','-m','pipelines.cross_country_tour_fantasy','--manifest',str(path),'--output-root',str(output),'--admission',str(ad),'--execute']
  def call(command,name,success=True):
   p=subprocess.run(command,cwd=REPO,text=True,capture_output=True,timeout=25);(root/(name+'.log')).write_text(p.stdout+'\n'+p.stderr)
   self.assertEqual(p.returncode==0,success,p.stdout+p.stderr);return p
  call(cmd,'actual-delivery-model');self.assertEqual((output/'model/FIT-COUNT.txt').read_text().strip(),'26')
  request=json.loads((output/'REQUEST.json').read_bytes());self.assertEqual(request['mode'],'UNPUBLISHED_FANTASY_DELIVERY');self.assertFalse(request['fixture'])
  self.assertEqual({s:(x['original_count'],x['included_count'],x['excluded_count']) for s,x in request['coverage']['by_sex'].items()},{'M':(11,9,2),'L':(11,9,2)})
  self.assertTrue(json.loads((output/'SELECTED-FIELD-RECEIPT.json').read_bytes())['selected_before_fit'])
  before={str(p.relative_to(output)):(sha(p.read_bytes()),p.stat().st_mtime_ns) for p in output.rglob('*') if p.is_file()};call(cmd,'model-immutable-repeat');self.assertEqual(before,{str(p.relative_to(output)):(sha(p.read_bytes()),p.stat().st_mtime_ns) for p in output.rglob('*') if p.is_file()})
  from pipelines.cross_country_tour_fantasy_publication import export_candidate,render_candidate,validate_candidate
  from pipelines.cross_country_tour_point_contract import Held
  candidate=root/'candidate';report=export_candidate(run_root=output,admission_path=ad,output_root=candidate)
  self.assertTrue(report['fixture']);self.assertFalse(report['eligible_for_reviewable_live_PR'])
  original={str(p.relative_to(candidate)):sha(p.read_bytes()) for p in candidate.rglob('*') if p.is_file()};self.assertEqual(export_candidate(run_root=output,admission_path=ad,output_root=candidate),report);self.assertEqual(original,{str(p.relative_to(candidate)):sha(p.read_bytes()) for p in candidate.rglob('*') if p.is_file()})
  render=render_candidate(blog_root=REPO,candidate_root=candidate,destination=root/'rendered',report_path=root/'render.json');self.assertEqual(render['status'],'passed')
  html=(root/'rendered'/render['page']).read_text();self.assertIn('FICTIONAL SOURCE ACCEPTANCE',html)
  for sex,name in [('M','men'),('L','ladies')]:
   data=json.loads((candidate/'data/cross-country/fantasy-tour/20270101'/(name+'.json')).read_bytes());self.assertEqual(len(data['rows']),9)
   expected={a['athlete_id']:a for a in request['field']};body=json.loads((output/'PRODUCT.json').read_bytes())['body']
   self.assertEqual([(r[1],r[4],r[5]) for r in data['rows']],[(expected[r['athlete_id']]['model_id'],r['price'],r['direct_expected_FIS50']) for r in body['rankings'][sex]])
   self.assertIn(data['rows'][0][0],html)
  self.assertIn('included of',html);self.assertIn('missing recent freestyle form',html)
  self.assertIn('9998001',html);self.assertIn('9998002',html)
  for sex in ['M','L']:
   excluded=request['coverage']['by_sex'][sex]['excluded'];self.assertEqual(len(excluded),2)
   self.assertTrue(all(x['reason']=='NO_ACTIVE_EXACT_CODE_PRICE' for x in excluded))
   for x in excluded:self.assertIn(x['source_native_id'],html)
  self.assertEqual(request['input_provenance']['game_price_policy'],policy)
  metadata=json.loads((candidate/'run-report/metadata.json').read_bytes());text=(candidate/'run-report/text.txt').read_text();mailhtml=(candidate/'run-report/html.html').read_text()
  self.assertIn('9998001',text);self.assertIn('9998002',text);self.assertIn('9 included / 11 original / 2 excluded',text)
  self.assertEqual(metadata['unresolved'],4);self.assertEqual(json.loads((candidate/'run-report/status.json').read_bytes())['status'],'NOT_ATTEMPTED')
  # Exercise the EXISTING configured-channel sender with mocked SMTP only.
  mail_spec=importlib.util.spec_from_file_location('existing_digest',REPO/'.github/scripts/fantasyxc_roster_digest.py');mail=importlib.util.module_from_spec(mail_spec);mail_spec.loader.exec_module(mail)
  transport=MagicMock()
  with patch.object(mail.smtplib,'SMTP_SSL',return_value=transport):
   mail.send_digest(sender='fixture@example.invalid',recipient='fixture@example.invalid',password='fixture-only',subject=metadata['subject'],text_body=text,html_body=mailhtml)
  self.assertEqual(transport.__enter__.return_value.send_message.call_count,1)
  with patch.object(mail.smtplib,'SMTP_SSL',side_effect=OSError('fictional mail unavailable')):
   with self.assertRaises(OSError):mail.send_digest(sender='fixture@example.invalid',recipient='fixture@example.invalid',password='fixture-only',subject=metadata['subject'],text_body=text,html_body=mailhtml)
  # A mail failure cannot mutate or invalidate the usable publication candidate.
  self.assertEqual(original,{str(p.relative_to(candidate)):sha(p.read_bytes()) for p in candidate.rglob('*') if p.is_file()})
  # Invalid delivery authority and altered coverage must fail before a new export.
  bad=copy.deepcopy(receipt);bad['status']='USER_ADMITTED_FOR_UNPUBLISHED_DIRECT_TEST_ONLY';br=root/'BAD-TEST-ONLY-RECEIPT.json';write(br,bad);bl=copy.deepcopy(lease);bl['model_admission_receipt_sha256']=sha(br.read_bytes());blp=root/'BAD-LEASE.json';write(blp,bl);ba=root/'BAD-ADMISSION.json';write(ba,{'lease':descriptor(blp),'model_receipt':descriptor(br)})
  with self.assertRaises(Held):export_candidate(run_root=output,admission_path=ba,output_root=root/'invalid-authority-export')
  self.assertFalse((root/'invalid-authority-export').exists())
  target=output/'REQUEST.json';raw=target.read_bytes();altered=copy.deepcopy(request);altered['coverage']['by_sex']['M']['included_count']+=1
  try:
   write(target,altered)
   with self.assertRaises(Held):export_candidate(run_root=output,admission_path=ad,output_root=root/'invalid-coverage-export')
   self.assertFalse((root/'invalid-coverage-export').exists())
  finally:target.write_bytes(raw)
  self.assertEqual(original,{str(p.relative_to(candidate)):sha(p.read_bytes()) for p in candidate.rglob('*') if p.is_file()})
  validate_candidate(candidate)
  write(root/'RESULT.json',{'status':'PASS','fixture':True,'scope':'actual CLI model26fits, delivery-mode typed receipt/selectedcoverage/directconsumer/unchangedfrontier, real Hugo tables/post/readback, no-refit repeat, invalidauthority/coverage prewriteHOLD','publication':'disabled','eligible_for_live_PR':False,'real_current_data_or_adoption':False,'Hugo':render,'candidate':report})
if __name__=='__main__':unittest.main()
