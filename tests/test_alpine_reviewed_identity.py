"""Fictional field -> original identity/build helpers -> strict quality boundary."""
import contextlib,copy,csv,hashlib,json,os,shutil,subprocess,sys,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
import pandas as pd
from pipelines import alpine_reviewed_identity as bridge
from pipelines import alpine_late_reconstruction as late
from pipelines import alpine_prediction_quality as quality

FIX=Path(__file__).parent/'fixtures/alpine_normal_identity'

def dump(path,value):
 path.parent.mkdir(parents=True,exist_ok=True);path.write_text(json.dumps(value));return hashlib.sha256(path.read_bytes()).hexdigest()

def csvfile(path,rows,fields=None):
 with path.open('w',newline='') as f:
  w=csv.DictWriter(f,fieldnames=fields or list(rows[0]));w.writeheader();w.writerows(rows)

def normal_context():
 pins=[{'path':str(p),'bytes':p.stat().st_size,'sha256':hashlib.sha256(p.read_bytes()).hexdigest()} for p in FIX.glob('*.py')]
 return late.normal_module(pins,str(FIX/'alpine_startlist_replay.py'))

def fixture(root):
 participants=[{'FISCompetitorID':str(10000+i),'FisCode':str(20000+i),'Name':f'Athlete {i}','Nation':'NOR','Year':'1990','Bib':str(i+1)} for i in range(60)]
 history=[{'ID':str(5000+i),'Date':'2026-12-17','Skier':f'Athlete {i}','Nation':'Norway'} for i in range(60)]
 records=[]
 for native,values in bridge.EXPECTED.items():
  code,name,nation,year,actor,canonical,role=values
  records.append(dict(zip(('fis_competitor_id','fis_code','fis_name','fis_nation','source_year','canonical_id','canonical_name','source_role'),(native,*values)),sex='L',sector='AL',provider='FIS'))
  participants.append({'FISCompetitorID':native,'FisCode':code,'Name':name,'Nation':nation,'Year':year,'Bib':str(len(participants)+1)})
 history += [{'ID':'3777','Date':'2026-12-17','Skier':'Cande Moreno Becerra','Nation':'Andorra'} for _ in range(33)]
 evidence=root/'reports/reviewed-identity';evidence.mkdir(parents=True)
 documents={'proposal.json':{'records':records},'membership.json':{'cutoff_exclusive':'2026-12-18','eof_verified':True,'copied_input_sha256':'bfcd8cc786db2c31fc1c9df8018b70e93c573bdbc1287075e8c9a848aede78c3'},'physical-verdict.json':{'overall':'CLEAR_BOTH_PHYSICAL_IDENTITY_ONLY','adoption_authorized':False,'prediction_admission_cleared':False,'rows':[{'native':r['fis_competitor_id'],'code':r['fis_code'],'sex':'L','existing_local_id':r['canonical_id'],'canonical_name_preserved':r['canonical_name'],'source_role':r['source_role']} for r in records]}}
 pins={name:dump(evidence/name,value) for name,value in documents.items()}
 return participants,pd.DataFrame(history),evidence,pins

class ReviewedIdentityTests(unittest.TestCase):
 def test_actual_original_resolver_build_and_honest_partition(self):
  with tempfile.TemporaryDirectory() as t,normal_context() as normal:
   p,h,e,pins=fixture(Path(t))
   before=h.copy(deep=True)
   with patch.dict(bridge.PINS,pins,clear=True):resolved,report=bridge.resolve_field(normal,p,h,{},e)
   self.assertEqual((len(resolved),report['history_matches'],report['known_no_history_count']),(62,61,1))
   self.assertEqual([x['FISCompetitorID'] for x in resolved],[x['FISCompetitorID'] for x in p])
   self.assertEqual(resolved[-1]['ID'],'5935');self.assertFalse(resolved[-1]['HistoryMatched'])
   self.assertEqual(resolved[-1]['CanonicalName'],'Fabienne Wenger')
   pd.testing.assert_frame_equal(before,h)
   race=pd.Series({'Distance':'Super G','Sex':'L','Country':'Switzerland','City':'Fictional','Date':'12/18/2026'})
   start=normal.build_startlist(race,resolved,h,'Race1_Prob','historical_result_proxy')
   self.assertEqual(len(start),62);self.assertEqual(start.iloc[-1]['Race_Elo'],0.0)
   self.assertFalse(start.iloc[-1]['HistoryMatched']);self.assertNotIn('Elo',start.columns)
 def test_unknown_conflict_wrong_native_and_existing_history_reject(self):
  for mode in ['unknown','code','collision','history','name','proof','duplicate-proof','wrong-external-decision']:
   with self.subTest(mode=mode),tempfile.TemporaryDirectory() as t,normal_context() as normal:
    p,h,e,pins=fixture(Path(t))
    if mode=='unknown':p[0]['Name']='Unknown Actor'
    if mode=='code':p[-1]['FisCode']='12345'
    if mode=='collision':p[0]['FISCompetitorID']=p[-1]['FISCompetitorID']
    if mode=='history':h.loc[len(h)]={'ID':'5935','Date':'2026-12-17','Skier':'Fabienne Wenger','Nation':'Switzerland'}
    if mode=='name':h.loc[h['ID']=='3777','Skier']='Different Name'
    if mode=='proof':(e/'physical-verdict.json').write_text('{}')
    if mode=='duplicate-proof':
     value=json.loads((e/'proposal.json').read_text());value['records'].append(value['records'][0]);pins['proposal.json']=dump(e/'proposal.json',value)
    if mode=='wrong-external-decision':
     value=json.loads((e/'physical-verdict.json').read_text());value['rows'][1]['existing_local_id']='993';pins['physical-verdict.json']=dump(e/'physical-verdict.json',value)
    with patch.dict(bridge.PINS,pins,clear=True),self.assertRaises(ValueError):bridge.resolve_field(normal,p,h,{},e)
 def quality_fixture(self,root):
  participants,history,e,pins=fixture(root)
  with patch.dict(bridge.PINS,pins,clear=True),normal_context() as normal:
   resolved,identity=bridge.resolve_field(normal,participants,history,{},e)
  bynative={p['FISCompetitorID']:p for p in resolved}
  participants=[dict(p,canonical_id=bynative[p['FISCompetitorID']]['ID'],canonical_name=bynative[p['FISCompetitorID']].get('CanonicalName'),identity_source_role=bynative[p['FISCompetitorID']].get('IdentitySourceRole')) for p in participants]
  context={'Date':'12/18/2026','Sex':'L','Startlist':'https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=131604','Distance':'Super G','Country':'Switzerland','City':'Fictional','Period':'1'}
  raw='<select id="raceid"><option selected value="131604">18.12.2026 Ladies\' Super G</option></select><section><div id="events-info-results">'
  for p in participants:raw+=f'<a class="table-row" href="https://www.fis-ski.com/DB/general/athlete-biography.html?sectorcode=AL&amp;competitorid={p["FISCompetitorID"]}"><div class="g-lg-2 g-md-2 g-sm-2 hidden-xs justify-right gray pr-1">{p["FisCode"]}</div>{p["Name"]}<span class="country__name-short">{p["Nation"]}</span></a>'
  raw=(raw+'</div></section>').encode();source=root/'reports/sources/L-131604.html';source.parent.mkdir();source.write_bytes(raw)
  event=dict(identity,sex='L',race_id='131604',probability_column='Race1_Prob',schedule_context=context,source_url=context['Startlist'],source_file='reports/sources/L-131604.html',source_bytes=len(raw),source_sha256=hashlib.sha256(raw).hexdigest(),source_participants=participants,modeled_ids=sorted(p['canonical_id'] for p in participants))
  path=root/'reports/prediction-identity-report.json'
  report={'schema_version':'nordicnumbers.alpine-prediction-identity/v1','policy':bridge.POLICY,'logical_date':'2026-12-18','status':'passed','prediction_eligible':True,'accepted_histories_modified':False,'as_issued':False,'excluded_from_prematch_evaluation':True,'events':[event]}
  dump(path,report)
  replay={'status':'passed','logical_date':'2026-12-18','prediction_identity_policy':bridge.POLICY,'prediction_identity_report_sha256':hashlib.sha256(path.read_bytes()).hexdigest(),'races':[copy.deepcopy(event)],'late_source_transport':{'mode':'LATE_RECONSTRUCTION'}}
  dump(root/'reports/replay.json',replay)
  csvfile(root/'races.csv',[context]);history.to_csv(root/'ladies_chrono.csv',index=False)
  csvfile(root/'startlist_races_ladies.csv',[{'ID':p['ID'],'FISCompetitorID':p['FISCompetitorID'],'FisCode':p['FisCode'],'Race1_Prob':1,'HistoryMatched':str(p['HistoryMatched']),'IdentityMatchMethod':p['IdentityMatchMethod'],'IdentitySourceRole':p.get('IdentitySourceRole',''),'FISName':p['Name'],'Nation':p['Nation'],'Year':p['Year'],'Skier':p.get('CanonicalName',p['Name']) if p['HistoryMatched'] else p['Name'],'CanonicalName':p.get('CanonicalName','')} for p in resolved])
  csvfile(root/'reports/unresolved_identities.csv',[],['sex','fis_competitor_id','fis_code','fis_name','fis_nation','reason','candidate_identities','race_id','source_url','source_sha256'])
  return path,pins
 def test_prepare_actual_original_helpers_to_strict_quality_no_model(self):
  with tempfile.TemporaryDirectory() as t, normal_context() as normal:
   root=Path(t);path,pins=self.quality_fixture(root)
   participants,history,_,_=fixture(root/'independent-fixture')
   source=root/'reports/sources/L-131604.html'
   url='https://assets.fis-ski.com/DB/v2/download/competition-attachment/abc-123.pdf'
   source.write_text(source.read_text()+f'<div data-ga-download="Start List" data-link="{url}"></div><div class="event-header__schedule"><span data-iso-date="2026-12-18T10:30:00+01:00"></span></div>')
   context=json.loads(path.read_text())['events'][0]['schedule_context'];context.update(Championship='0',Race='9')
   csvfile(root/'races.csv',[context])
   history.to_csv(root/'ladies_chrono.csv',index=False);history.iloc[:1].to_csv(root/'men_chrono.csv',index=False)
   csvfile(root/'aliases.csv',[],['sex','fis_competitor_id','fis_code','fis_name','canonical_id','canonical_name'])
   repo=root/'fixture-git';repo.mkdir()
   for name in ['races.csv','ladies_chrono.csv','men_chrono.csv','aliases.csv']:(repo/name).write_bytes((root/name).read_bytes())
   subprocess.run(['git','init','-q',str(repo)],check=True)
   subprocess.run(['git','-C',str(repo),'add','.'],check=True)
   subprocess.run(['git','-C',str(repo),'-c','user.name=Fictional','-c','user.email=test@example.invalid','commit','-qm','fictional pre-event'],env={**os.environ,'GIT_AUTHOR_DATE':'2026-12-17T12:00:00Z','GIT_COMMITTER_DATE':'2026-12-17T12:00:00Z'},check=True)
   revision=subprocess.check_output(['git','-C',str(repo),'rev-parse','HEAD'],text=True).strip()
   def authority(name):return dict(late.pin(repo/name),repository=str(repo),revision=revision,repository_path=name)
   pdf=root/'fake.pdf';pdf.write_bytes(b'%PDF fictional supplied decoder')
   swift=root/'fake.swift';swift.write_text('// fictional supplied decoder')
   docrows=['AUDI FIS SKI WORLD CUP','St. Moritz (SUI)',"Women's START LIST SUPER-G",'FRI 18 DEC 2026','Number of Competitors: 62, Number of NSAs: 3']
   for participant in participants:docrows += [f"{participant['Bib']} {participant['FisCode']} {participant['Year']} {participant['Nation']}",participant['Name']+' Head']
   docrows += ['Generation date : THU 17 DEC 2026','Time : 17:23 Document C51A']
   document={'creation_utc':'2026-12-17T17:23:00Z','pages':['\n'.join(docrows)]}
   helper=Path(bridge.__file__)
   evidence=root/'reports/reviewed-identity'
   request={'schema_version':late.SCHEMA,'mode':late.MODE,'feature_contract':copy.deepcopy(late.FEATURE_CONTRACT),'event':{'sex':'L','native_id':'131604','race_date':'2026-12-18','discipline':'Super G','earliest_phase_utc':'2026-12-18T09:30:00Z'},'as_issued':False,'excluded_from_prematch_evaluation':True,
    'published_startlist':dict(late.pin(pdf),url=url),'native_identity_html':late.pin(source),'pdf_extractor':late.pin(swift),
    'pre_race_schedule':authority('races.csv'),'ladies_history':authority('ladies_chrono.csv'),'men_history':authority('men_chrono.csv'),'identity_aliases':authority('aliases.csv'),
    'normal_source_files':[],'normal_replay_source':'original functions already pinned by test fixtures',
    'reviewed_identity_resources':{'source':late.pin(helper),'files':{name:late.pin(evidence/name) for name in pins}}}
   req=root/'request.json';dump(req,request)
   original_spec=late.importlib.util.spec_from_file_location
   def fixture_spec(name,file,*a,**kw):
    spec=original_spec(name,file,*a,**kw)
    if name=='_finite_alpine_reviewed_identity':
     original_exec=spec.loader.exec_module
     def inject_fixture_pins(module):
      original_exec(module);module.PINS.clear();module.PINS.update(pins)
     spec.loader.exec_module=inject_fixture_pins
    return spec
   output=root/'prepared'
   # Only decoded source/authority pins are fictional. Resolver/build/writer and
   # quality are the actual source; no scientific model entrypoint is invoked.
   with patch.object(late,'extract_pdf',return_value=document),patch.object(late,'normal_module',return_value=contextlib.nullcontext(normal)),patch.object(normal,'parse_archived_results',return_value=(participants,[])),patch.object(normal,'validate_prediction_source'),patch.object(late.importlib.util,'spec_from_file_location',side_effect=fixture_spec):
    prepared=late.prepare(req,late.sha(req),output)
   self.assertEqual(prepared['modeled_count'],62);self.assertEqual(prepared['normal_model_calls'],0)
   with patch.dict(bridge.PINS,pins,clear=True):q=quality.validate_identity_report(output/'acquisition/reports/prediction-identity-report.json','2026-12-18')
   self.assertEqual(q['events'][0]['modeled_athletes'],62)
   report=json.loads((output/'acquisition/reports/prediction-identity-report.json').read_text())
   self.assertEqual(report['events'][0]['history_matches'],61)
   frame=pd.read_csv(output/'acquisition/startlist_races_ladies.csv')
   self.assertEqual(len(frame),62);self.assertFalse(frame[frame.ID==5935].iloc[0]['HistoryMatched'])
   self.assertNotIn('Place',frame.columns)
 def test_full_quality_validates_honest_61_plus_1(self):
  with tempfile.TemporaryDirectory() as t:
   path,pins=self.quality_fixture(Path(t))
   with patch.dict(bridge.PINS,pins,clear=True):result=quality.validate_identity_report(path,'2026-12-18')
   self.assertEqual(result['events'][0]['modeled_athletes'],62)
 def test_pinned_pre_model_quality_and_import_restoration(self):
  with tempfile.TemporaryDirectory() as t:
   root=Path(t);path,pins=self.quality_fixture(root/'acquisition')
   blog=root/'blog';(blog/'pipelines').mkdir(parents=True)
   for module in (bridge,quality):shutil.copyfile(module.__file__,blog/'pipelines'/Path(module.__file__).name)
   source_pins=[late.pin(file) for file in (blog/'pipelines').glob('*.py')]
   original_spec=late.importlib.util.spec_from_file_location
   def fixture_spec(name,file,*a,**kw):
    spec=original_spec(name,file,*a,**kw)
    if name=='pipelines.alpine_reviewed_identity':
     original_exec=spec.loader.exec_module
     def inject(module):original_exec(module);module.PINS.clear();module.PINS.update(pins)
     spec.loader.exec_module=inject
    return spec
   previous=sys.modules['pipelines.alpine_reviewed_identity']
   with patch.object(late.importlib.util,'spec_from_file_location',side_effect=fixture_spec):
    result=late.reviewed_pre_model_quality(path.parent.parent,blog,source_pins)
   self.assertEqual(result['status'],'passed')
   self.assertIs(sys.modules['pipelines.alpine_reviewed_identity'],previous)
 def test_execute_preflight_rejects_consumed_conjunction_before_model(self):
  for mode in ['policy','consumed-year']:
   with self.subTest(mode=mode),tempfile.TemporaryDirectory() as t:
    root=Path(t);path,pins=self.quality_fixture(root/'acquisition')
    if mode=='policy':
     value=json.loads(path.read_text());value['policy']='omit-unresolved-v2';dump(path,value)
    else:
     file=root/'acquisition/startlist_races_ladies.csv'
     with file.open(newline='') as f:rows=list(csv.DictReader(f))
     next(r for r in rows if r['ID']=='5935')['Year']='1984';csvfile(file,rows)
    blog=root/'blog';blog.mkdir();ski=root/'ski';ski.mkdir()
    required=['pipelines/test_pipeline.py','pipelines/alpine_snapshot.py','pipelines/alpine_feature_state.py','pipelines/alpine_publication_candidate.py','pipelines/alpine_prediction_quality.py','pipelines/alpine_reviewed_identity.py','pipelines/config/alpine-daily-inputs.json','content/post/alpine/drafts/race-picks-simulation.R','content/post/shared/sport_params.R','content/post/shared/alpine_feature_state.R','content/post/shared/logging-utils.R','static/python/excel_to_hugo_multiple_sheets.py']
    for relative in required:
     target=blog/relative;target.parent.mkdir(parents=True,exist_ok=True);target.write_text('fictional unexecuted source boundary')
    for module in (bridge,quality):shutil.copyfile(module.__file__,blog/'pipelines'/Path(module.__file__).name)
    source_pins=[late.pin(blog/relative) for relative in required]
    prep={'schema_version':late.SCHEMA,'mode':late.MODE,'feature_contract':late.FEATURE_CONTRACT,'reviewed_identity_resources':{'fictional':True},'acquisition_files':{},'accepted_data_revision':'a'*40}
    preparation=root/'PREPARED.json';dump(preparation,prep)
    original_spec=late.importlib.util.spec_from_file_location
    def fixture_spec(name,file,*a,**kw):
     spec=original_spec(name,file,*a,**kw)
     if name=='pipelines.alpine_reviewed_identity':
      original_exec=spec.loader.exec_module
      def inject(module):original_exec(module);module.PINS.clear();module.PINS.update(pins)
      spec.loader.exec_module=inject
     return spec
    with patch.object(late.importlib.util,'spec_from_file_location',side_effect=fixture_spec),patch.object(late.subprocess,'run') as model,self.assertRaises(ValueError):
     late.execute_once(preparation,blog_root=blog,ski_root=ski,source_pins=source_pins,output=root/'model-output',command_runner=model)
    model.assert_not_called();self.assertFalse((root/'model-output').exists())
 def test_ordinary_v2_can_honestly_omit_finite_actor(self):
  with tempfile.TemporaryDirectory() as t:
   root=Path(t);path,pins=self.quality_fixture(root)
   report=json.loads(path.read_text());event=report['events'][0]
   report.update(policy='omit-unresolved-v2',status='warning')
   target=next(p for p in event['source_participants'] if p['FISCompetitorID']=='271386');target['canonical_id']=None
   omission={'sex':'L','fis_competitor_id':'271386','fis_code':'516884','fis_name':'WENGER Fabienne','fis_nation':'SUI','reason':'missing','candidate_identities':[]}
   event.update(modeled_athletes=61,history_matches=61,history_match_rate=61/62,omitted_athletes=1,omitted_identities=[omission])
   event['modeled_ids'].remove('5935')
   for key in ['known_no_history_count','known_no_history_ids','reviewed_identity_evidence']:event.pop(key)
   dump(path,report)
   replay=json.loads((root/'reports/replay.json').read_text());replay.update(prediction_identity_policy='omit-unresolved-v2',prediction_identity_report_sha256=hashlib.sha256(path.read_bytes()).hexdigest(),races=[event]);dump(root/'reports/replay.json',replay)
   file=root/'startlist_races_ladies.csv'
   with file.open(newline='') as f:rows=list(csv.DictReader(f))
   csvfile(file,[r for r in rows if r['ID']!='5935'])
   queue=dict(omission,candidate_identities='[]',race_id='131604',source_url=event['source_url'],source_sha256=event['source_sha256'])
   csvfile(root/'reports/unresolved_identities.csv',[queue])
   result=quality.validate_identity_report(path,'2026-12-18')
   self.assertEqual(result['events'][0]['modeled_athletes'],61)
   self.assertEqual(result['events'][0]['unknown_omissions'],1)
 def test_full_quality_rejects_unreviewed_fakehistory_and_changed_proof(self):
  for mode in ['unknown-policy','false-history','changed-proof','source-role','as-issued','unexpected-history','missing-history','duplicate','csv-year','csv-nation','csv-skier','csv-fisname','csv-canonical-name','csv-moreno-role','retag-v1','retag-v2']:
   with self.subTest(mode=mode),tempfile.TemporaryDirectory() as t:
    root=Path(t);path,pins=self.quality_fixture(root)
    report=json.loads(path.read_text());event=report['events'][0]
    if mode=='unknown-policy':report['policy']='unreviewed-policy'
    if mode=='false-history':event['history_matches']=62;event['history_match_rate']=1
    if mode=='changed-proof':(root/'reports/reviewed-identity/proposal.json').write_text('{}')
    if mode=='source-role':event['source_participants'][-1]['identity_source_role']='accepted_chrono'
    if mode=='as-issued':report['as_issued']=True
    if mode=='unexpected-history':
     with (root/'ladies_chrono.csv').open('a') as f:f.write('5935,2026-12-17,Fabienne Wenger,Switzerland\n')
    if mode=='missing-history':
     rows=pd.read_csv(root/'ladies_chrono.csv');rows[rows['ID']!=5000].to_csv(root/'ladies_chrono.csv',index=False)
    if mode=='duplicate':event['source_participants'][-1]['canonical_id']=event['source_participants'][0]['canonical_id']
    if mode.startswith('csv-'):
     file=root/'startlist_races_ladies.csv'
     with file.open(newline='') as f:rows=list(csv.DictReader(f))
     key={'csv-year':'Year','csv-nation':'Nation','csv-skier':'Skier','csv-fisname':'FISName','csv-canonical-name':'CanonicalName','csv-moreno-role':'IdentitySourceRole'}[mode]
     actor='3777' if mode=='csv-moreno-role' else '5935'
     next(row for row in rows if row['ID']==actor)[key]='WRONG_REVIEWED_VALUE'
     csvfile(file,rows)
    if mode.startswith('retag-'):
     report['policy']='omit-unresolved-'+mode.removeprefix('retag-')
     event['history_matches']=62;event['history_match_rate']=1
     for key in ['known_no_history_count','known_no_history_ids','reviewed_identity_evidence']:event.pop(key)
     for file in (root/'reports/reviewed-identity').iterdir():file.unlink()
     file=root/'startlist_races_ladies.csv'
     with file.open(newline='') as f:rows=list(csv.DictReader(f))
     row=next(row for row in rows if row['ID']=='5935');row.update(HistoryMatched='True',IdentityMatchMethod='unique_normalized_name')
     csvfile(file,rows)
    dump(path,report);replay=json.loads((root/'reports/replay.json').read_text());replay['prediction_identity_report_sha256']=hashlib.sha256(path.read_bytes()).hexdigest();replay['races']=[event];replay['prediction_identity_policy']=report['policy'];dump(root/'reports/replay.json',replay)
    with patch.dict(bridge.PINS,pins,clear=True),self.assertRaises(quality.IdentityQualityError):quality.validate_identity_report(path,'2026-12-18')

if __name__=='__main__':unittest.main()
