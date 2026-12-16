import copy
import hashlib
import json
from pathlib import Path
import subprocess
import shutil
import unittest
from unittest.mock import patch
import test_fantasy_builder_integration as normal
from pipelines.fantasy_builder_dataset import assemble,load_bundle,assemble_supplied

class DatasetTests(unittest.TestCase):
 setUp=normal.IntegrationTests.setUp
 repin_resource=normal.IntegrationTests.repin_resource
 capture=normal.IntegrationTests.capture
 def payload_parts(self):
  out,_=self.capture('pool');pool=json.loads((out/'fantasy_builder_pool.json').read_text())
  v1=json.loads((Path(__file__).parent/'fixtures/fantasy_team_builder/complete-pool-v1.json').read_text())
  b=dict(dataset_id='fictional-2031-physical',generated_at='2031-01-03T12:00:00Z',logical_date='2031-01-04',units='legacy_surrogate',model=v1['model'],rules=v1['rules'],price_snapshot=v1['price_snapshot'],inputs={},events=[])
  b['prediction_input']=copy.deepcopy(pool['prediction_source'])
  b['price_snapshot']['version']=hashlib.sha256(json.dumps(self.catalog).encode()).hexdigest()
  for sex,native,index in [('M','8103','8101'),('L','8104','8102')]:
   b['events'].append(dict(event_id=f'CC:{sex}:2031-01-04:{native}',native_id=native,eligible_sexes=[sex],eligibility_authority_ref='a'*64,eligibility_mapping_version='nordicnumbers.xc-weekend-phase-plan/v1',race_index=1,format='Sprint F',startlist=copy.deepcopy(v1['events'][0]['startlist'])))
  rows=[dict(sex='M',canonical_athlete_id='42',event_id=b['events'][0]['event_id'],participation_state='estimated',p_start=.75,conditional_mean_points=61.125,unconditional_mean_points=None,uncertainty=dict(availability='unavailable',sd_points=None,interval=None,joint_ref=None))]
  return pool,b,rows
 def test_supplied_projection_complete_pool_physical_sexes_and_no_fake_dns(self):
  pool,b,rows=self.payload_parts();original=copy.deepcopy((pool,b,rows));p=assemble(pool,b,rows)
  self.assertEqual((pool,b,rows),original);self.assertEqual(len(p['athletes']),17)
  a=next(a for a in p['athletes'] if a['local_id']=='42');self.assertEqual(a['label'],'Shared Name')
  self.assertEqual(a['projections'][0]['conditional_mean_points'],61.125);self.assertEqual(a['projections'][1]['applicability'],'not_applicable')
  self.assertIsNone(a['projections'][1]['participation_state']);self.assertIsNone(a['projections'][1]['p_start'])
  game=next(a for a in p['athletes'] if a['game_id']=='42');self.assertEqual(game['projections'][0]['participation_state'],'unknown')
  script="const b=require(process.argv[1]),d=JSON.parse(require('fs').readFileSync(process.argv[2]));b.validate(d);let s=b.initial(d);s.selected=[d.athletes.find(a=>a.local_id==='42').game_id];if(b.summary(d,s).expected_points!==.75*61.125)throw Error('wrong physical-event expectation');"
  path=self.root/'dataset.json';path.write_text(json.dumps(p));subprocess.run(['node','-e',script,str(Path(__file__).parents[1]/'static/js/fantasy-team-builder.js'),str(path)],check=True,capture_output=True)
 def test_unconditional_classified_and_unknown_eligibility_not_reweighted(self):
  pool,b,rows=self.payload_parts();rows[0]['conditional_mean_points']=None;rows[0]['unconditional_mean_points']=40
  p=assemble(pool,b,rows);a=next(a for a in p['athletes'] if a['local_id']=='42');self.assertIsNone(a['projections'][0]['conditional_mean_points'])
  rows[0]['conditioning']='CLASSIFIED_RESULT_SUBSET'
  with self.assertRaisesRegex(ValueError,'classified'):assemble(pool,b,rows)
  b['events'][0]['eligible_sexes']=None;p=assemble(pool,b,[]);self.assertEqual(p['athletes'][0]['projections'][0]['applicability'],'unknown')
 def test_duplicate_source_wrong_event_sex_and_missing_support_reject(self):
  pool,b,rows=self.payload_parts()
  with self.assertRaisesRegex(ValueError,'duplicate'):assemble(pool,b,rows+rows)
  rows[0]['sex']='L'
  with self.assertRaisesRegex(ValueError,'sex'):assemble(pool,b,rows)
  rows[0]['sex']='M';b['model']['supported_formats']=[]
  with self.assertRaisesRegex(ValueError,'unsupported'):assemble(pool,b,rows)
 def test_exact_B6_supplied_producer_and_classified_diagnostic_rejection(self):
  import importlib.util
  module=Path(__file__).parent/'fixtures/fantasy_builder_integration/b6_event_producer.py'
  spec=importlib.util.spec_from_file_location('fixture_b6_event_producer',module);api=importlib.util.module_from_spec(spec);spec.loader.exec_module(api)
  pool,b,rows=self.payload_parts();b['producer_source_pins']={'fixture':'d3e03661d0f0f7655d11a4fb9581d129a76bf838a63dfac4e09e36f921f072a0'}
  supplied=dict(schema_version='b6-supplied-event-predictions/v1',units=b['units'],model=b['model'],rules=b['rules'],source_pins=b['producer_source_pins'],rows=[dict(sex='M',athlete_id='typed-source-42',event_id=b['events'][0]['event_id'],participation_state='estimated',p_start=.75,mean_points='61.125',mean_basis='CONDITIONAL_ON_START')])
  projected=api.extract_supplied(supplied,[dict(sex='M',source_athlete_id='typed-source-42',canonical_athlete_id='42',bridge_state='verified')])
  p=assemble_supplied(pool,b,projected);a=next(a for a in p['athletes'] if a['local_id']=='42');self.assertEqual(a['projections'][0]['conditional_mean_points'],61.125)
  supplied['rows'][0]['mean_basis']='UNCONDITIONAL_OPPORTUNITY';projected=api.extract_supplied(supplied,[dict(sex='M',source_athlete_id='typed-source-42',canonical_athlete_id='42',bridge_state='verified')])
  p=assemble_supplied(pool,b,projected);a=next(a for a in p['athletes'] if a['local_id']=='42');self.assertIsNone(a['projections'][0]['conditional_mean_points']);self.assertEqual(a['projections'][0]['unconditional_mean_points'],61.125)
  with self.assertRaisesRegex(ValueError,'classified'):assemble_supplied(pool,b,{'schema_version':'b6-classified-diagnostic-projection/v1'})
 @unittest.skipUnless(shutil.which("Rscript") and shutil.which("node"), "Rscript and Node are required for the cross-language integration test")
 def test_actual_R_existing_locations_q_to_normal_price_hook_to_JS(self):
  pool,b,_=self.payload_parts();d=self.root/'transport';d.mkdir()
  rscript=Path(__file__).parents[1]/'pipelines/cross_country_builder_means.R'
  subprocess.run(['Rscript',str(Path(__file__).parent/'fixtures/fantasy_builder_integration/transport.R'),str(rscript),str(d),str(Path(__file__).parents[1]/'content/post/cross-country/drafts/weekly-picks-simulation.R')],check=True,capture_output=True)
  (d/'program.txt').write_text('FICTIONAL phase source fixture; no real event.')
  phase=dict(schema_version='nordicnumbers.xc-weekend-phase-plan/v1',logical_date=b['logical_date'],forecast_deadline_utc='2031-01-04T06:00:00Z',sources=[dict(file='program.txt',url='https://www.fis-ski.com/fictional-program',sha256=hashlib.sha256((d/'program.txt').read_bytes()).hexdigest())],families=[dict(sex=e['eligible_sexes'][0],qualification_roster_native_id='8101' if e['eligible_sexes']==['M'] else '8102',final_native_id=e['native_id'],race_date='2031-01-04',distance='Sprint',technique='F',model_compatible=True,earliest_phase_utc='2031-01-04T12:00:00Z') for e in b['events']])
  import csv,io
  schedule=[dict(Date='2031-01-04',Race_Date='2031-01-04',Sex=e['eligible_sexes'][0],Startlist='https://www.fis-ski.com/?raceid='+('8101' if e['eligible_sexes']==['M'] else '8102'),Distance='Sprint',Technique='F',MS='0',City='Fictional') for e in b['events']]
  with (d/'schedule.csv').open('w') as handle:
   writer=csv.DictWriter(handle,fieldnames=list(schedule[0]));writer.writeheader();writer.writerows(schedule)
  phase['modeled_events']=[dict(sex=e['Sex'],race_date=e['Race_Date'],source_race_id='8101' if e['Sex']=='M' else '8102',meeting='Fictional',distance='Sprint',technique='F',ms='0',earliest_phase_utc='2031-01-04T12:00:00Z') for e in schedule]
  (d/'phase.json').write_text(json.dumps(phase));b['inputs']={}
  import shutil
  shutil.copyfile(rscript,d/'producer.R')
  shutil.copyfile(Path(__file__).parents[1]/'content/post/cross-country/drafts/weekly-picks-simulation.R',d/'weekly.R')
  for k,f in [('plan','plan.csv'),('phase','phase.json'),('projections','means.csv'),('schedule','schedule.csv'),('producer','producer.R'),('weekly_model','weekly.R')]:b['inputs'][k]=dict(path=f,sha256=hashlib.sha256((d/f).read_bytes()).hexdigest())
  b['model']['source_sha256']=b['inputs']['weekly_model']['sha256']
  for e in b['events']:e['eligibility_authority_ref']=b['inputs']['phase']['sha256']
  b['schema_version']='normal-weekend-builder-projections/v1';bp=d/'bundle.json';bp.write_text(json.dumps(b));pin=hashlib.sha256(bp.read_bytes()).hexdigest()
  out,report=self.capture('dataset',builder_projection_bundle=(bp,pin));self.assertEqual(report['builder_pool']['status'],'dataset_exported')
  data=json.loads((out/'fantasy_team_builder.json').read_text());self.assertEqual(len(data['athletes']),17)
  a=next(a for a in data['athletes'] if a['local_id']=='42');self.assertEqual(a['projections'][0]['conditional_mean_points'],61.125)
  l=next(a for a in data['athletes'] if a['local_id']=='-110925');self.assertEqual(l['projections'][1]['conditional_mean_points'],70)
  node="const b=require(process.argv[1]),d=JSON.parse(require('fs').readFileSync(process.argv[2]));b.validate(d);let s=b.initial(d);s.selected=d.athletes.filter(a=>['42','-110925'].includes(a.local_id)).map(a=>a.game_id);if(b.summary(d,s).expected_points!==.75*61.125+.5*70)throw Error('wrong mean');"
  subprocess.run(['node','-e',node,str(Path(__file__).parents[1]/'static/js/fantasy-team-builder.js'),str(out/'fantasy_team_builder.json')],check=True,capture_output=True)
  (d/'means.csv').write_text((d/'means.csv').read_text().replace('61.125','62'))
  with self.assertRaisesRegex(ValueError,'pin differs'):load_bundle(bp,pin)
if __name__=='__main__':unittest.main()
