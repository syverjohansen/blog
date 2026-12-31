"""Outcome-free four-column query persistence for the declared admitted Tour field."""
import copy,csv,io,hashlib
from pipelines.cross_country_tour_point_contract import canonical,persist,Held
from pathlib import Path
def sha(body):return hashlib.sha256(body).hexdigest()
def input_contract(projected,plan):
 ctx=next(c for c in plan['contexts'] if c['edition']==plan['query_edition']);queries={};fields=[];bysex={}
 for sex in ['M','L']:
  cov=copy.deepcopy(projected['coverage'][f'{sex}:{plan["query_edition"]}']);supported={r['model_id'] for r in cov['included']};original={f['model_id']:f for f in ctx['fields'][sex] if f.get('model_id') is not None}
  query=[]
  for i in cov['included']:
   f=original[i['model_id']];query.append({'ID':f['model_id'],'Skier':f['name'],'Nation':f['nation'],'Price':f['price']});fields.append({**{k:f[k] for k in ['model_id','athlete_id','fis_code','name','nation','sex','price']},**{k:f[k] for k in ['official_fis_code','game_price_policy'] if k in f}})
  sio=__import__('io').StringIO(newline='');w=csv.DictWriter(sio,fieldnames=['ID','Skier','Nation','Price'],lineterminator='\n');w.writeheader();w.writerows(query);cov['model_query_sha256']=sha(sio.getvalue().encode());queries[sex]=query;bysex[sex]=cov
 return {'status':'INPUT_CONTRACT_BOUND_NO_MODEL_EXECUTION','fixture':plan['fixture'],'mode':'SYNTHETIC_REAL_ADMISSION_TEST' if plan['fixture'] else 'REAL_DRY_RUN','logical_date':ctx['opening'],'field':fields,'queries':queries,'coverage':{'fixture':plan['fixture'],'identity_sources':plan['identity_sources'],'by_sex':bysex,'probability_scope':'CONDITIONAL_ON_INCLUDED_ACTORS_CLASSIFYING'},'publication':'disabled'}

def write_query_contract(contract,output):
 output=Path(output); output.mkdir(parents=True,exist_ok=True)
 outputs={}
 for sex,name in [('M','startlist_tds_men.csv'),('L','startlist_tds_ladies.csv')]:
  s=io.StringIO(newline=''); w=csv.DictWriter(s,fieldnames=['ID','Skier','Nation','Price'],lineterminator='\n');w.writeheader();w.writerows(contract['queries'][sex]);body=s.getvalue().encode()
  if sha(body)!=contract['coverage']['by_sex'][sex]['model_query_sha256']:raise Held('query/coverage hash mismatch')
  persist(output/name,body);outputs[sex]={'path':name,'sha256':sha(body),'rows':len(contract['queries'][sex])}
 persist(output/'report.json',canonical({'schema':'nordicnumbers.cross-country-tour-inputs/v1','fixture':contract['fixture'],'publication':'disabled','outputs':outputs}))
 persist(output/'input-admission.json',canonical(contract))
 return outputs
