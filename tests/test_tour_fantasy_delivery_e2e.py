"""Actual synthetic current-type delivery seam; external authority is fictional here."""
from pathlib import Path
from datetime import datetime,timezone,timedelta
import copy,csv,hashlib,importlib.util,json,os,shutil,subprocess,sys,unittest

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
  path,m=f.build_inputs(root/'inputs',source,rscript);m['fixture']=False;m['plan']['fixture']=False;m['purpose']='FANTASY_POST_DELIVERY';m['run_id']='fictional-real-typed-delivery'
  # Official-shaped fictional inputs test real mode/provenance mechanics. This
  # external receipt never constitutes user adoption/current-data authority.
  ctx=m['plan']['contexts'][-1];ctx['field_source']='OFFICIAL';ctx['source_url']='fixture://official-first-race';write(path,m)
  now=datetime.now(timezone.utc);lease={'status':'LEASED','candidate':'TOUR_FINAL_FIS50_ELO_FC_HISTORY_V2','issued_utc':(now-timedelta(seconds=2)).isoformat(),'expires_utc':(now+timedelta(minutes=10)).isoformat(),'model_version':m['model_version'],'input_manifest_sha256':sha(path.read_bytes()),'model_source_sha256':sha((REPO/'pipelines/resources/tour_fantasy_history_v2/model.R').read_bytes())}
  receipt={'status':'USER_ADMITTED_FOR_THIS_FANTASY_DELIVERY_STAGED_FORECAST_ONLY','purpose':'FANTASY_POST_DELIVERY','data_origin':'FICTIONAL_SOURCE_ACCEPTANCE','fixture':False,'publication':'disabled','model_version':m['model_version'],'model_source_sha256':lease['model_source_sha256'],'input_manifest_sha256':sha(path.read_bytes()),'raw_field_sha256':sha(f.canonical(m['current_field'])),'price_sha256':m['inputs']['prices']['sha256'],'selection_contract':'SELECT_ELIGIBLE_BEFORE_MATH_V1'}
  rp=root/'SYNTHETIC-MODEL-RECEIPT.json';write(rp,receipt);lease['model_admission_receipt_sha256']=sha(rp.read_bytes());lp=root/'SYNTHETIC-OPERATION-LEASE.json';write(lp,lease);ad=root/'SYNTHETIC-ADMISSION.json';write(ad,{'lease':descriptor(lp),'model_receipt':descriptor(rp)})
  output=root/m['run_id'];cmd=[sys.executable,'-B','-m','pipelines.cross_country_tour_fantasy','--manifest',str(path),'--output-root',str(output),'--admission',str(ad),'--execute']
  def call(command,name,success=True):
   p=subprocess.run(command,cwd=REPO,text=True,capture_output=True,timeout=25);(root/(name+'.log')).write_text(p.stdout+'\n'+p.stderr)
   self.assertEqual(p.returncode==0,success,p.stdout+p.stderr);return p
  call(cmd,'actual-delivery-model');self.assertEqual((output/'model/FIT-COUNT.txt').read_text().strip(),'26')
  request=json.loads((output/'REQUEST.json').read_bytes());self.assertEqual(request['mode'],'UNPUBLISHED_FANTASY_DELIVERY');self.assertFalse(request['fixture'])
  self.assertEqual({s:(x['original_count'],x['included_count'],x['excluded_count']) for s,x in request['coverage']['by_sex'].items()},{'M':(11,10,1),'L':(11,10,1)})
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
   data=json.loads((candidate/'data/cross-country/fantasy-tour/20270101'/(name+'.json')).read_bytes());self.assertEqual(len(data['rows']),10)
   expected={a['athlete_id']:a for a in request['field']};body=json.loads((output/'PRODUCT.json').read_bytes())['body']
   self.assertEqual([(r[1],r[4],r[5]) for r in data['rows']],[(expected[r['athlete_id']]['model_id'],r['price'],r['direct_expected_FIS50']) for r in body['rankings'][sex]])
   self.assertIn(data['rows'][0][0],html)
  self.assertIn('included of',html);self.assertIn('missing recent freestyle form',html)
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
