"""Maintained fictional multi-edition data; no acquired athlete data or outcomes in queries."""
from datetime import date, timedelta
from pathlib import Path
import random, copy, hashlib, json
from pipelines.cross_country_tour_features import RATINGS
from pipelines.cross_country_tour_point_contract import canonical
ROOT=Path(__file__).parent
def sha(b):return hashlib.sha256(b).hexdigest()
def fixture():
 rules=json.loads((ROOT/'BOUND-OVERALL-SCORING.json').read_bytes());rows={'M':[],'L':[]};contexts=[];rng=random.Random(1731)
 for y in range(2020,2028):
  query=y==2027;opening=date(y,1,1);end=opening+timedelta(days=1);fields={}
  for sex,offset in [('M',0),('L',100)]:
   members=[];final=list(range(1,13));fc=list(range(1,13));rng.shuffle(final);rng.shuffle(fc)
   for actor in range(1,13):
    aid=str(offset+actor) if actor!=12 else str(-12-offset)
    f={'source_native_id':'fixture:'+sex+':'+aid,'model_id':aid,'athlete_id':str(99000000+offset+actor),'fis_code':str(3000000+offset+actor),'name':f'TOY-{sex}-{actor}','nation':'Norway','sex':sex,'price':[18000,15000,12000,8000,5000,2000][actor-1] if actor<=6 else 3000}
    if not query or actor<=6:members.append(f)
    ratings=[1200+rng.random()*900 for _ in range(5)]
    for race in range(1,7):
     row={'Date':str(opening-timedelta(days=20-race)),'Season':str(y),'Race':str(race),'ID':aid,'Skier':f['name'],'Nation':'Norway','City':'Davos','Event':'World Cup','Distance':'10','Technique':'F','Place':str(rng.randint(1,45)),'Elo':str(ratings[0]+race*actor),'Distance_C_Elo':str(ratings[1]+race*actor*.3),'Distance_F_Elo':str(ratings[2]+race*actor*.7),'Sprint_C_Elo':str(ratings[3]+race*actor*.2),'Sprint_F_Elo':str(ratings[4]+race*actor*.6)}
     rows[sex].append(row)
    if query:continue
    for idx,city,tech,place in [(20,'Toblach','C',str(actor)),(21,'Val Di Fiemme','F',str(fc[actor-1]) if actor!=6 else 'DNF'),(22,'Tour De Ski','',str(final[actor-1]))]:
     r=rows[sex][-1].copy();r.update(Date=str(opening if idx==20 else end),Race=str(idx),City=city,Event='Tour de Ski',Technique=tech,Distance='0' if idx==22 else '10',Place=place)
     for col in ['Elo','Distance_C_Elo','Distance_F_Elo','Sprint_C_Elo','Sprint_F_Elo']:r[col]=str(float(r[col])+300+actor*5)
     rows[sex].append(r)
   if query:
    members += [{'source_native_id':'unresolved:'+sex,'model_id':None,'name':'UNSUPPORTED FIXTURE','nation':'Norway','sex':sex}, {'source_native_id':'newcomer:'+sex,'model_id':str(offset+50),'athlete_id':str(99000000+offset+50),'fis_code':str(3000000+offset+50),'name':'NO HISTORY FIXTURE','nation':'Norway','sex':sex,'price':1000}]
    # Unresolved source9000 rating cannot change the selected-field denominator.
    r=rows[sex][-1].copy();r.update(ID=str(offset+999),Skier='UNRESOLVED9000',Elo='9000',Distance_C_Elo='9000',Distance_F_Elo='9000',Sprint_C_Elo='9000',Sprint_F_Elo='9000');rows[sex].append(r)
   fields[sex]=members
  contexts.append({'edition':y,'opening':str(opening),'end':None if query else str(end),'fields':fields,'field_source':'PROVISIONAL_TOP50_ELO' if query else 'HISTORICAL_REVISED_CLASSIFIED','source_url':'fixture://declared/'+str(y),'field_sha256':sha(canonical(fields)),'as_of':f'{y-1}-12-30T00:00:00Z'})
 return rows,{'fixture':True,'contexts':contexts,'query_edition':2027,'evaluation_editions':[2025,2026],'rules':rules,'identity_sources':{k:sha(k.encode()) for k in ['legacy_registry_sha256','unified_registry_sha256','game_relation_sha256']}}

def expanded_fixture():
 raw,plan=fixture();rng=random.Random(713)
 for sex,offset in [('M',0),('L',100)]:
  original=list(raw[sex]);mapping={str(offset+a) if a!=12 else str(-12-offset):str(offset+20+a) for a in range(1,13)}
  for row in original:
   if row['ID'] not in mapping:continue
   clone=copy.deepcopy(row);clone['ID']=mapping[row['ID']];clone['Skier']='CLONE-'+sex+'-'+clone['ID']
   for col in RATINGS.values():clone[col]=str(float(row[col])+rng.uniform(-300,300))
   raw[sex].append(clone)
  for c in plan['contexts']:
   if c['edition']==2027:c['fields'][sex]=c['fields'][sex][:6];continue
   old=list(c['fields'][sex])
   for f in old:
    g=copy.deepcopy(f);g['model_id']=mapping[f['model_id']];g['name']='CLONE-'+sex+'-'+g['model_id'];g['source_native_id']='fixture:'+sex+':'+g['model_id'];g['athlete_id']=str(int(f['athlete_id'])+500);g['fis_code']=str(int(f['fis_code'])+500);c['fields'][sex].append(g)
  # Retain only exact3/2/1/0 overall classifications for four query examples.
  keep_after={str(offset+3):2024,str(offset+4):2025,str(offset+5):2026,str(offset+6):9999}
  raw[sex]=[x for x in raw[sex] if not (x['City']=='Tour De Ski' and x['ID'] in keep_after and int(x['Season'])<keep_after[x['ID']])]
  # New known identities with prior non-F form: A-Q1,Q1,B-Elo,newcomer prior.
  for a in [1001,1002,1003,1004]:
   aid=str(offset+a);f={'source_native_id':f'fixture:{sex}:{aid}','model_id':aid,'athlete_id':str(99000000+offset+a),'fis_code':str(3000000+offset+a),'name':f'NEW-{sex}-{a}','nation':'Norway','sex':sex,'price':1000};plan['contexts'][-1]['fields'][sex].append(f)
   row=copy.deepcopy(raw[sex][0]);row.update(ID=aid,Skier=f['name'],Date='2026-12-12',Season='2027',Race='7',Technique='C',Place='10',City='Davos',Event='World Cup' if a<1003 else 'FIS')
   for col in RATINGS.values():row[col]='1600' if a<1003 else '1300'
   raw[sex].append(row)
 # Every changed query field gets explicit source hash before project.
 for c in plan['contexts']:c['field_sha256']=sha(canonical(c['fields']))
 return raw,plan


def write_csv(path, rows, columns=None):
 import csv
 with path.open('w',newline='') as handle:
  writer=csv.DictWriter(handle,fieldnames=columns or list(rows[0]),lineterminator='\n');writer.writeheader();writer.writerows(rows)


def build_inputs(root, ski_source, rscript, *, shift=0, legacy_metadata=False, unrelated_registry_rows=0):
 """Create only fictional inputs and local fake Git, for the actual public CLI."""
 import csv,subprocess
 root=Path(root);root.mkdir(parents=True,exist_ok=False)
 raw,plan=expanded_fixture()
 if shift:
  def moved(value):
   d=date.fromisoformat(value);return d.replace(year=d.year+shift).isoformat()
  for rows in raw.values():
   for row in rows:row['Date']=moved(row['Date']);row['Season']=str(int(row['Season'])+shift)
  for ctx in plan['contexts']:
   ctx['edition']+=shift;ctx['opening']=moved(ctx['opening']);ctx['end']=moved(ctx['end']) if ctx['end'] else None;ctx['as_of']=moved(ctx['as_of'][:10])+ctx['as_of'][10:];ctx['source_url']='fixture://annual/'+str(ctx['edition'])
  plan['query_edition']+=shift;plan['evaluation_editions']=[x+shift for x in plan['evaluation_editions']]
 data=root/'source';data.mkdir();query=plan['contexts'][-1];current={};registry=[];prices=[]
 for sex,gender in [('M','men'),('L','ladies')]:
  write_csv(data/(gender+'_chrono.csv'),raw[sex])
  current[sex]=[]
  for member in query['fields'][sex]:
   native=str(40000000+int(member['model_id']));code=member['fis_code']
   current[sex].append({'source_native_id':native,'fis_competitor_id':native,'name':member['name'],'nation':member['nation']})
   registry.append({'sex':sex,'canonical_athlete_id':member['model_id'],'fis_competitor_id':native,'fis_code':code,'display_name':member['name'],'country':member['nation']})
   prices.append({'athlete_id':int(code),'name':member['name'],'gender':'M' if sex=='M' else 'F','country':member['nation'],'price':member['price'],'active':True,'is_team':False})
  # Same display name must not make an unknown native ID into a known actor.
  current[sex].append({'source_native_id':'9999999'+sex,'fis_competitor_id':'99999991' if sex=='M' else '99999992','name':current[sex][0]['name'],'nation':'Norway'})
 write_csv(data/'elevation.csv',[{'City':'Davos','Elevation':'1560'},{'City':'Val Di Fiemme','Elevation':'1000'},{'City':'Tour De Ski','Elevation':'0'}])
 # Fictional scale cohort: no histories/queries/prices and no real data lookup.
 for i in range(unrelated_registry_rows):
  registry.append({'sex':'M' if i%2==0 else 'L','canonical_athlete_id':str(90000000+i if i%2==0 else -90000000-i),'fis_competitor_id':str(73000000+i),'fis_code':str(8800000+i),'display_name':'Unrelated Fictional '+str(i),'country':'NOR'})
 # Production reconciliation retains BOTH metadata layouts; names are not IDs.
 legacy_rows=[dict(row) for row in registry[::2]]
 if legacy_metadata:
  for row in legacy_rows:
   row['canonical_name']=row.pop('display_name');row['canonical_nation']=row.pop('country')
 write_csv(data/'fis_identity_registry.csv',legacy_rows);write_csv(data/'athlete_registry.csv',registry[1::2])
 prices_path=root/'prices.json';prices_path.write_bytes(canonical(prices))
 def git(*args):return subprocess.run(['git','-C',str(data),*args],check=True,capture_output=True,text=True).stdout.strip()
 git('init','-q');git('-c','user.name=Tour E2E','-c','user.email=tour-fixture@example.invalid','add','.')
 git('-c','user.name=Tour E2E','-c','user.email=tour-fixture@example.invalid','commit','-qm','Fictional Tour fixture inputs')
 ref=git('rev-parse','HEAD')
 def descriptor(path):
  body=path.read_bytes();return {'path':str(path.resolve()),'bytes':len(body),'sha256':sha(body)}
 original_source=Path(ski_source).resolve();upstream_ref=subprocess.run(['git','-C',str(original_source),'rev-parse','HEAD'],check=True,capture_output=True,text=True).stdout.strip()
 source=root/'ski-code';(source/'elo/python/ski/polars').mkdir(parents=True)
 code_names=['cross_country_archive_identity','cross_country_athlete_registry','cross_country_prediction_sources','cross_country_source_identity_curation','cross_country_results_identity']
 # Isolated exact code-byte copy: repeat corruption controls never edit shared Ski code.
 for name in code_names:
  rel=Path('elo/python/ski/polars')/(name+'.py');(source/rel).write_bytes((original_source/rel).read_bytes())
 def code_git(*args):return subprocess.run(['git','-C',str(source),*args],check=True,capture_output=True,text=True).stdout.strip()
 code_git('init','-q');code_git('add','.')
 code_git('-c','user.name=Tour E2E','-c','user.email=tour-fixture@example.invalid','commit','-qm','Exact accepted API bytes for isolated fictional registry')
 code_ref=code_git('rev-parse','HEAD')
 members=[]
 for name in code_names:
  path=source/'elo/python/ski/polars'/(name+'.py');entry=descriptor(path);entry['path']=str(path.relative_to(source));members.append(entry)
 query['field_sha256']=sha(canonical(current))
 # Replace only the current native field; historical declared cohorts are fixed.
 query['fields']={s:[] for s in ['M','L']}
 for ctx in plan['contexts'][:-1]:ctx['field_sha256']=sha(canonical(ctx['fields']))
 year=plan['query_edition'];run_id='fictional-tour-'+str(year)
 manifest={'schema':'nordicnumbers.tour-fantasy-run/v1','run_id':run_id,'fixture':True,'publication':'disabled',
  'model_version':'TOUR_FINAL_FIS50_ELO_FC_V2_PERSONAL_HISTORY_Q1','plan':plan,'current_field':current,
  'game_selection_id':'fictional-selection-'+str(year),'scoring_version':'FIS_OVERALL50_USER_BOUND_V1',
  'first_race_sources':{s:{'source_id':'fictional-'+str(year)+'-'+s,'url':'fixture://first-race/'+str(year)+'/'+s} for s in ['M','L']},
  'information_cutoff':str(year-1)+'-12-30T01:00:00Z','as_of':str(year-1)+'-12-30T01:00:00Z','lock':str(year)+'-01-01T06:00:00Z',
  'price_capture_utc':str(year-1)+'-12-30T00:00:00Z','price_provider_as_of':None,
  'data_root':str(data.resolve()),'data_source':{'root':str(data.resolve()),'ref':ref},
  'ski_code':{'root':str(source),'ref':code_ref,'upstream_ref':upstream_ref,'members':members},
  'inputs':{role:descriptor(path) for role,path in [('men_base',data/'men_chrono.csv'),('ladies_base',data/'ladies_chrono.csv'),('elevation',data/'elevation.csv'),('legacy_registry',data/'fis_identity_registry.csv'),('unified_registry',data/'athlete_registry.csv'),('prices',prices_path)]},
  'diagnostics':{'simulations':250,'seed':20270101},'runtime':{'rscript':str(rscript),'model_timeout_seconds':25,'fit_ceiling':26}}
 path=root/'RUN-MANIFEST.json';path.write_bytes(canonical(manifest));return path,manifest
