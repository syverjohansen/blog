"""Pure chronological projection of an explicitly declared Tour cohort.
The caller authenticates input descriptors/lease. No acquisition/registry writes.
"""
from pathlib import Path
from datetime import date,datetime
from decimal import Decimal,InvalidOperation
from collections import defaultdict
import csv,hashlib,io,json,math
from pipelines.cross_country_tour_point_contract import expected_award,canonical
RATINGS={'Overall_Elo_AsOf_Pct':'Elo','Distance_C_Elo_AsOf_Pct':'Distance_C_Elo','Distance_F_Elo_AsOf_Pct':'Distance_F_Elo','Sprint_C_Elo_AsOf_Pct':'Sprint_C_Elo','Sprint_F_Elo_AsOf_Pct':'Sprint_F_Elo'}
COLUMNS=['Date','Season','Race','ID','Skier','Nation','City','Event','Distance','Technique','Place',*RATINGS.values()]
WC=[100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1]
class InputHeld(ValueError):pass
def day(value):
 if not isinstance(value,str):raise InputHeld('untyped date')
 try:
  if len(value)==10:return date.fromisoformat(value)
  d=datetime.fromisoformat(value)
  if d.tzinfo is not None or d.time().isoformat()!='00:00:00':raise ValueError()
  return d.date()
 except ValueError as e:raise InputHeld('invalid/non-midnight date') from e
def ident(value):
 if not isinstance(value,str) or not value or value.strip()!=value:raise InputHeld('unresolved typed canonical ID')
 try:n=Decimal(value)
 except InvalidOperation as e:raise InputHeld('opaque canonical ID') from e
 if not n.is_finite() or n!=n.to_integral_value() or n==0 or abs(n)>2**53-1:raise InputHeld('unsafe canonical ID')
 return str(int(n))
def integer(value):
 try:
  d=Decimal(str(value))
  return int(d) if d.is_finite() and d==d.to_integral_value() else None
 except (InvalidOperation,ValueError):return None
def rating(value):
 try:x=float(value)
 except (ValueError,TypeError):return None
 return x if math.isfinite(x) and x>0 else None
def overall(row):
 city=str(row['City']).strip().casefold()=='tour de ski';event=row['Event']=='Tour de Ski';d=row['Distance'];zero=d in ('0','0.0')
 if ((city or event) and not d) or ((city or event) and zero and not(city and event)):raise InputHeld('ambiguous Tour aggregate metadata')
 return city and event and zero
def individual(row):
 return row['Event']!='Offseason' and row['Distance'] not in ('Rel','Ts','0','0.0') and (integer(row['Race']) or 0)>0
def freestyle_distance(row):
 if not individual(row) or row['Distance']=='Sprint' or row['Technique']!='F':return False
 try:return Decimal(row['Distance']).is_finite() and Decimal(row['Distance'])>0
 except InvalidOperation:return False
def event_key(row):return day(row['Date']),int(row['Season']),int(row['Race'])
def unique_event(rows,fields):
 if len({tuple(r[k] for k in fields) for r in rows})!=1:raise InputHeld('conflicting same actor/event records')
 return rows[0]
def point(rank,rules):return str(expected_award([{'probability':'1','rank':rank,'status':'FINISHED','tied':1}],rules))
def wc(rank):return WC[rank-1] if rank<=50 else 0
class DigestReader(io.RawIOBase):
 def __init__(self,f,size):self.f=f;self.size=size;self.count=0;self.hash=hashlib.sha256()
 def readable(self):return True
 def readinto(self,b):
  n=self.f.readinto(b)
  if n:self.count+=n;self.hash.update(memoryview(b)[:n])
  if self.count>self.size:raise InputHeld('accepted saved derivative grew')
  return n

def read_saved_roles(roles):
 result={};receipts=[]
 for sex,e in roles.items():
  f=Path(e['path']);before=f.stat()
  if before.st_size!=e['bytes']:raise InputHeld('saved derivative size drift')
  with f.open('rb',buffering=0) as raw:
   reader=DigestReader(raw,e['bytes'])
   with io.TextIOWrapper(io.BufferedReader(reader),encoding='utf-8-sig',newline='') as text:
    rows=csv.DictReader(text)
    if not set(COLUMNS).issubset(rows.fieldnames or []):raise InputHeld('full projection source schema missing')
    result[sex]=[{k:r[k] for k in COLUMNS} for r in rows]
    count=reader.count;digest=reader.hash.hexdigest()
  after=f.stat()
  if count!=e['bytes'] or digest!=e['sha256'] or any(getattr(before,k)!=getattr(after,k) for k in ['st_size','st_mtime_ns','st_ctime_ns','st_dev','st_ino']):raise InputHeld('saved derivative EOF/hash/stat mismatch')
  receipts.append({'sex':sex,'path':str(f),'bytes':count,'sha256':digest,'rows':len(result[sex]),'EOF':True,'source':'accepted saved derivative, not original/registry'})
 return result,receipts

def project(rows_by_sex,plan):
 contexts=sorted(plan['contexts'],key=lambda c:c['edition']);query=plan['query_edition'];bysex={};labels=[];stage_keys={};label_maps={};feature=[];coverage={};traces=[];support=[]
 for sex,raw in rows_by_sex.items():
  actor_union={ident(f['model_id']) for c in contexts for f in c['fields'][sex] if f.get('model_id') is not None};actors=defaultdict(list)
  for ordinal,original in enumerate(raw,1):
   try:aid=ident(original['ID'])
   except InputHeld:continue # unrelated unresolved source rows never receive invented identities
   if aid not in actor_union:continue
   r={k:original[k] for k in COLUMNS};r['ID']=aid;r['_ordinal']=ordinal
   if r['Event']=='Offseason':continue
   r['_day']=day(r['Date'])
   if integer(r['Season']) is None or integer(r['Race']) is None:raise InputHeld('selected source event ordering is untyped')
   actors[aid].append(r)
  for rows in actors.values():rows.sort(key=lambda r:(event_key(r),r['_ordinal']))
  bysex[sex]=actors
  # Labels are separate from every feature/query file. They cannot be fed into
  # snapshot construction except ACTUAL earlier-edition FC history below.
  for c in contexts:
   if c['edition']==query:continue
   opening=day(c['opening']);end=day(c['end']);wanted={ident(f['model_id']) for f in c['fields'][sex] if f.get('model_id') is not None}
   tours=[r for aid,rows in actors.items() if aid in wanted for r in rows if int(r['Season'])==c['edition'] and r['Event']=='Tour de Ski' and opening<=r['_day']<=end]
   stages=[r for r in tours if individual(r) and not overall(r)]
   keys={event_key(r) for r in stages};fc={event_key(r) for r in stages if freestyle_distance(r) and ' '.join(r['City'].casefold().split())=='val di fiemme'}
   if not keys or len(fc)!=1 or max(keys) not in fc or max(keys)[0]!=end:raise InputHeld('FC absent/ambiguous/nonterminal in bound Tour '+sex+str(c['edition']))
   terminal=max(keys);stage_keys[(sex,c['edition'])]=terminal;maps={}
   for aid in sorted(wanted):
    rows=actors.get(aid,[]);agg=[r for r in rows if overall(r) and r['_day']==end and int(r['Season'])==c['edition']]
    climb=[r for r in rows if individual(r) and event_key(r)==terminal and r['Event']=='Tour de Ski']
    lab={'sex':sex,'edition':c['edition'],'ID':aid,'Final_Overall_FIS50':'','FC_WC_Points':'','overall_rank':'','overall_date':'','FC_rank':'','FC_date':'','label_reason':''}
    for family,matching in [('overall',agg),('FC',climb)]:
     if not matching:lab['label_reason']+=family+':MISSING;';continue
     chosen=unique_event(matching,COLUMNS);rank=integer(chosen['Place'])
     if rank is None or rank<1:lab['label_reason']+=family+':UNKNOWN_OR_UNCLASSIFIED_NOT_ZERO;';continue
     lab[family+'_rank']=rank;lab[family+'_date']=chosen['Date']
     lab['Final_Overall_FIS50' if family=='overall' else 'FC_WC_Points']=point(rank,plan['rules']) if family=='overall' else wc(rank)
    labels.append(lab);maps[aid]=lab
   label_maps[(sex,c['edition'])]=maps
 for c in contexts:
  edition=c['edition'];opening=day(c['opening'])
  for sex in ['M','L']:
   fields=c['fields'][sex];originals=[];excluded=[];included=[];candidates=[];seen=set();actors=bysex[sex]
   for f in fields:
    native=f['source_native_id'];name=f.get('source_name',f['name'])
    if native in originals:raise InputHeld('duplicate original native field')
    originals.append(native)
    try:
     aid=ident(f.get('model_id'))
     if aid in seen:raise InputHeld('duplicate normalized canonical field')
     seen.add(aid)
    except InputHeld:
     if f.get('model_id') is not None:raise
     excluded.append({'source_native_id':native,'name':name,'fis_code':f.get('official_fis_code',f.get('fis_code')),'reason':f.get('input_pending_reason','NO_ACCEPTED_CANONICAL_ID')});continue
    reason=None
    if edition==query and (type(f.get('price')) is not int or f['price']<=0 or not f.get('athlete_id')):reason='NO_ACCEPTED_NATIVE_PRICE_RELATION'
    prior=[r for r in actors.get(aid,[]) if r['_day']<opening and individual(r)]
    if not prior:reason=reason or 'NO_PRIOR_COMPETITIVE_ROW'
    chosen=None;form=[];ratings={}
    if prior:
     key=max(event_key(r) for r in prior)
     try:chosen=unique_event([r for r in prior if event_key(r)==key],COLUMNS)
     except InputHeld:reason=reason or 'CONFLICTING_LATEST_EVENT'
     if chosen:
      ratings={col:rating(chosen[col]) for col in RATINGS.values()}
      overlay=plan.get('predictive_elo_by_context',{}).get(f'{sex}:{edition}:{aid}')
      if overlay is not None:
       if overlay.get('sex')!=sex or ident(overlay.get('model_id'))!=aid or overlay.get('fis_code')!=f.get('fis_code') or overlay.get('rating_source') not in ['accepted_official_elo','fixed_anchor_prediction_elo','newcomer_prior']:raise InputHeld('predictive Elo identity/source mismatch')
       if overlay.get('rating_as_of_date') and day(overlay['rating_as_of_date'])>=opening:raise InputHeld('predictive Elo source is not preopening')
       if overlay['rating_source']!='accepted_official_elo' and overlay.get('rating_k_factor')!='4.0':raise InputHeld('private Elo must use maintained K4')
       ratings={col:rating(overlay['streams'].get(col)) for col in RATINGS.values()}
       if not overlay.get('source_sha256'):raise InputHeld('predictive Elo source hash unbound')
      if any(v is None for v in ratings.values()):reason=reason or 'MISSING_REQUIRED_POST_EVENT_ELO'
     events=defaultdict(list)
     for r in prior:
      rank=integer(r['Place'])
      if freestyle_distance(r) and rank is not None and rank>=1:events[event_key(r)].append(r)
     for key in sorted(events)[-5:]:
      try:r=unique_event(events[key],COLUMNS);form.append({'Date':r['Date'],'Race':r['Race'],'rank':integer(r['Place']),'points':wc(integer(r['Place'])),'source_record':r['_ordinal']})
      except InputHeld:reason=reason or 'CONFLICTING_LAST5_EVENT'
    if reason:excluded.append({'source_native_id':native,'name':name,'fis_code':f.get('official_fis_code',f.get('fis_code')),'reason':reason});continue
    past=[]
    for pc in contexts:
     if pc['edition']>=edition:continue
     lab=label_maps.get((sex,pc['edition']),{}).get(aid,{})
     if lab.get('FC_WC_Points','')!='' and day(lab['FC_date'])<opening:past.append({'edition':pc['edition'],'Date':lab['FC_date'],'points':lab['FC_WC_Points']})
    overall_rows=[r for r in actors.get(aid,[]) if r['_day']<opening and overall(r)];overall_events={event_key(r) for r in overall_rows}
    candidates.append((f,chosen,ratings,form,past[-3:],len(overall_events)))
   # Resolve the required FORM cell from observed same-field, same-sex,
   # same-edition strict-preopening donors before FC prediction or denominators.
   # Donor values are frozen before filling; imputed cells never become donors.
   def weighted_form(values):
    n=len(values);return sum(v['points']*(n-i) for i,v in enumerate(values))/sum(range(1,n+1))
   donors=[{'model_id':ident(f['model_id']),'value':weighted_form(form)} for f,_,_,form,_,_ in candidates if form]
   if any(not __import__('math').isfinite(d['value']) for d in donors):raise InputHeld('nonfinite observed form donor')
   ordered=sorted(d['value'] for d in donors);q1=None
   if ordered:
    position=(len(ordered)-1)*.25;lo=int(position);hi=min(lo+1,len(ordered)-1)
    q1=ordered[lo]+(ordered[hi]-ordered[lo])*(position-lo)
   resolved=[];form_provenance={}
   for f,chosen,ratings,form,past,nprior in candidates:
    aid=ident(f['model_id']);observed=bool(form)
    if not observed and q1 is None:
     excluded.append({'source_native_id':f['source_native_id'],'name':f.get('source_name',f['name']),'fis_code':f.get('official_fis_code',f.get('fis_code')),'reason':'NO_FINITE_PREOPENER_FORM_DONORS'});continue
    value=weighted_form(form) if observed else q1
    form_provenance[aid]={'feature':'Distance_F_Last_5_PreOpen','status':'OBSERVED' if observed else 'IMPUTED_Q1','value':value,'reason':None if observed else 'NO_PRIOR_FREESTYLE_DISTANCE_FORM','policy':'SAME_SEX_EDITION_PREOPENER_OBSERVED_FIELD_Q1_TYPE7_V1','sex':sex,'edition':edition,'strict_cutoff':c['opening'],'donor_count':len(donors),'donors':donors,'quartile_type':7,'quartile_probability':.25,'quartile_value':q1,'B_form_source':'NOT_BOUND_NO_ACQUISITION_OR_RANK_CONVERSION','all_missing_policy':'UNAVAILABLE_NOT_ZERO'}
    if not observed:form=[{'Date':None,'Race':None,'rank':None,'points':q1,'source_record':None,'imputed_feature_not_observed_race':True}]
    resolved.append((f,chosen,ratings,form,past,nprior))
   candidates=resolved
   denominators={col:max((ratings[col] for _,_,ratings,_,_,_ in candidates),default=None) for col in RATINGS.values()}
   for f,chosen,ratings,form,past,nprior in candidates:
    row={'sex':sex,'edition':edition,'ID':ident(f['model_id']),'name':f['name'],'cutoff':c['opening'],'selected_Date':chosen['Date'],'selected_Season':chosen['Season'],'selected_Race':chosen['Race'],'selected_source_record':chosen['_ordinal'],'Distance_F_Last5_Points':'|'.join(str(r['points']) for r in form),'FC_Prior_Points':'|'.join(str(r['points']) for r in past),'Prior_Overall_Record_Count':nprior}
    actual_overall=defaultdict(list)
    for r in actors.get(row['ID'],[]):
     if r['_day']<opening and overall(r) and (integer(r['Place']) or 0)>0:actual_overall[event_key(r)].append(r)
    personal=[]
    for key,matching in sorted(actual_overall.items()):
     h=unique_event(matching,COLUMNS);personal.append({'Date':h['Date'],'rank':integer(h['Place']),'FIS50':point(integer(h['Place']),plan['rules']),'source_record':h['_ordinal']})
    row['Overall_Prior_Points']='|'.join(h['FIS50'] for h in personal)
    row['Overall_Prior_Dates']='|'.join(h['Date'] for h in personal)
    for feature_name,col in RATINGS.items():row[feature_name]=ratings[col]/denominators[col]
    feature.append(row);included.append({'source_native_id':f['source_native_id'],'model_id':row['ID'],'athlete_id':f.get('athlete_id') or 'historical:'+sex+':'+row['ID'],'name':f['name'],'sex':sex,'nation':f['nation']})
    traces.append({'sex':sex,'edition':edition,'ID':row['ID'],'cutoff':c['opening'],'latest_source_tuple':[chosen['Date'],chosen['Season'],chosen['Race'],chosen['_ordinal']],'raw_post_Elo':ratings,'field_denominators':denominators,'distanceF_last5_oldest_first':form,'form_provenance':form_provenance[row['ID']],'FC_prior_last3_oldest_first':past,'FC_target_year_not_used':True,'prior_overall_count_inspectable_not_model_feature':nprior,'personal_overall_only':personal,'rating_provenance':plan.get('predictive_elo_by_context',{}).get(f"{sex}:{edition}:{row['ID']}",{'rating_source':'RECORDED_ONLY_NO_BOUND_PREDICTIVE_EVIDENCE','strict_cutoff':c['opening']})})
   cov={'field_source':c['field_source'],'estimated':c['field_source']!='OFFICIAL','original_count':len(originals),'included_count':len(included),'excluded_count':len(excluded),'original_native_ids':originals,'included':included,'excluded':excluded,'source_url':c['source_url'],'source_as_of':c['as_of'],'source_sha256':c['field_sha256'],'denominators':denominators,'form_feature_provenance':form_provenance,'support_rule':'feature support/Q1 before FC and final field denominators; empty donors unavailable; no post-fit shrinking'}
   coverage[f'{sex}:{edition}']=cov;support.append({'sex':sex,'edition':edition,'original':len(originals),'included':len(included),'excluded':len(excluded),'reasons':dict(__import__('collections').Counter(r['reason'] for r in excluded))})
 return {'features':feature,'labels':labels,'coverage':coverage,'traces':traces,'support':support,'FC_terminal_stage_keys':{f'{s}:{y}':[str(k[0]),k[1],k[2]] for (s,y),k in stage_keys.items()},'fixture':plan['fixture'],'query_edition':query,'warmup':contexts[0]['edition'],'estimand':'CONDITIONAL_FINAL_CLASSIFIED_CURRENT_FIS50_EXPECTED_POINTS','as_issued':False}

def write_csv(path,rows,columns=None):
 with path.open('x',newline='') as f:
  w=csv.DictWriter(f,fieldnames=columns or list(rows[0]));w.writeheader();w.writerows(rows)
def save_projection(projected,out):
 out.mkdir(exist_ok=False)
 if not projected['features']:raise InputHeld('no supported features')
 write_csv(out/'FEATURES.csv',projected['features']);write_csv(out/'LABELS.csv',projected['labels'])
 for name,key in [('COVERAGE.json','coverage'),('TRACES.json','traces'),('SUPPORT.json','support'),('FC-STAGE-KEYS.json','FC_terminal_stage_keys')]: (out/name).write_bytes(canonical(projected[key]))
 (out/'MANIFEST.json').write_bytes(canonical({k:v for k,v in projected.items() if k not in ['features','labels','coverage','traces','support']}))
 return out
