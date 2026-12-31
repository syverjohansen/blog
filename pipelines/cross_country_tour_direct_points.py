"""Typed DIRECT expected FIS50 award inlet; never rank/re-award a direct mean."""
from pathlib import Path
from decimal import Decimal,InvalidOperation
import json,hashlib,csv,io
from pipelines.cross_country_tour_point_contract import Held,canonical,persist,text,keyed,number,utc,validate_coverage,optimize_rows
SCHEMA='nordicnumbers.tour-direct-expected-fis50/v1'
OBJECTIVE='DIRECT_EXPECTED_OVERALL_FIS50'
DELIVERY_MODE='UNPUBLISHED_FANTASY_DELIVERY'
DELIVERY_STATUS='USER_ADMITTED_FOR_THIS_FANTASY_DELIVERY_STAGED_FORECAST_ONLY'
def sha(body):return hashlib.sha256(body).hexdigest()
def signed(value):
 if isinstance(value,bool):raise Held('boolean prediction')
 try:n=Decimal(str(value))
 except InvalidOperation as e:raise Held('invalid direct mean') from e
 if not n.is_finite():raise Held('nonfinite direct mean')
 return n
def validate_form_provenance(request,binding):
 """Validate every admitted cell against the already-authenticated projection.
 The caller supplies that existing ledger's bytes/hash and bound opener/source
 context; none is learned from the request being checked. No new signature tier.
 """
 if request.get('model_version')!='TOUR_FINAL_FIS50_ELO_FC_V2_PERSONAL_HISTORY_Q1':raise Held('unbound model feature contract')
 if not isinstance(binding,dict) or not isinstance(binding.get('feature_contract'),dict):raise Held('bound feature ledger/context required')
 ctx=binding['feature_contract'];body=ctx.get('coverage_bytes')
 if not isinstance(body,bytes) or sha(body)!=ctx.get('expected_sha256'):raise Held('feature ledger hash mismatch')
 try:ledger=json.loads(body)
 except (ValueError,TypeError) as e:raise Held('invalid feature ledger') from e
 if not isinstance(ledger,dict):raise Held('invalid feature ledger structure')
 edition=ctx.get('edition');cutoff=ctx.get('cutoff')
 from datetime import date
 try:valid_cutoff=isinstance(cutoff,str) and date.fromisoformat(cutoff).isoformat()==cutoff
 except ValueError:valid_cutoff=False
 if type(edition) is not int or not valid_cutoff:raise Held('untyped feature edition/opener')
 policy='SAME_SEX_EDITION_PREOPENER_OBSERVED_FIELD_Q1_TYPE7_V1'
 for sex in ['M','L']:
  c=request['coverage']['by_sex'].get(sex);expected=ledger.get(f'{sex}:{edition}');source=ctx.get('source_by_sex',{}).get(sex)
  if not isinstance(c,dict) or not isinstance(expected,dict) or not isinstance(source,dict):raise Held('missing bound feature scope')
  for k in ['field_source','source_url','source_as_of','source_sha256']:
   if c.get(k)!=expected.get(k) or c.get(k)!=source.get(k):raise Held('feature source scope mismatch')
  for k in ['original_count','included_count','excluded_count','original_native_ids','included','excluded','denominators']:
   if c.get(k)!=expected.get(k):raise Held('feature field/denominator ledger mismatch')
  cells=c.get('form_feature_provenance');trusted=expected.get('form_feature_provenance')
  ids=[i['model_id'] for i in c['included']]
  if not isinstance(cells,dict) or not isinstance(trusted,dict) or set(cells)!=set(ids) or len(ids)!=len(set(ids)) or canonical(cells)!=canonical(trusted):raise Held('incomplete or altered actor provenance')
  if any(not isinstance(v,dict) or v.get('status') not in ['OBSERVED','IMPUTED_Q1'] for v in cells.values()):raise Held('unknown feature provenance status')
  observed={aid for aid,v in cells.items() if v['status']=='OBSERVED'}
  if not observed:raise Held('no finite observed donor population')
  donor_reference=None
  for aid,v in cells.items():
   if v.get('feature')!='Distance_F_Last_5_PreOpen' or v.get('policy')!=policy or v.get('sex')!=sex or type(v.get('edition')) is not int or v['edition']!=edition or v.get('strict_cutoff')!=cutoff or type(v.get('quartile_type')) is not int or v['quartile_type']!=7 or signed(v.get('quartile_probability'))!=Decimal('.25') or v.get('all_missing_policy')!='UNAVAILABLE_NOT_ZERO' or v.get('B_form_source')!='NOT_BOUND_NO_ACQUISITION_OR_RANK_CONVERSION':raise Held('contradictory actor feature policy/scope')
   donors=v.get('donors')
   if not isinstance(donors,list) or type(v.get('donor_count')) is not int or v['donor_count']!=len(donors) or len(donors)!=len(observed):raise Held('invalid observed donor count')
   values={}
   for donor in donors:
    if not isinstance(donor,dict) or set(donor)!={'model_id','value'} or not isinstance(donor.get('model_id'),str) or donor['model_id'] in values:raise Held('invalid duplicate donor identity')
    x=signed(donor['value'])
    if not Decimal(0)<=x<=Decimal(100):raise Held('invalid finite observed form donor')
    values[donor['model_id']]=x
   if set(values)!=observed:raise Held('donor identities are not observed field actors')
   if donor_reference is None:donor_reference=values
   elif values!=donor_reference:raise Held('donor population differs within field scope')
   for donor_id,x in values.items():
    if signed(cells[donor_id].get('value'))!=x:raise Held('observed donor evidence value mismatch')
   ordered=sorted(float(x) for x in values.values());position=(len(ordered)-1)*.25;lo=int(position);hi=min(lo+1,len(ordered)-1);q1=ordered[lo]+(ordered[hi]-ordered[lo])*(position-lo)
   value=signed(v.get('value'));quartile=signed(v.get('quartile_value'))
   if not Decimal(0)<=value<=Decimal(100) or float(quartile)!=q1:raise Held('type7 quartile/value mismatch')
   if v['status']=='OBSERVED':
    if aid not in values or value!=values[aid] or v.get('reason') is not None:raise Held('observed feature falsely relabeled')
   elif aid in values or float(value)!=q1 or v.get('reason')!='NO_PRIOR_FREESTYLE_DISTANCE_FORM':raise Held('imputed feature status/reason/value mismatch')
 return True

def prepare_direct(request,*,now,binding=None):
 if request.get('schema')!=SCHEMA or request.get('objective_kind')!=OBJECTIVE or request.get('mode') not in ['FICTIONAL','UNPUBLISHED_DIRECT_TEST',DELIVERY_MODE]:raise Held('wrong direct expected-point contract')
 fixture=request['mode']=='FICTIONAL'
 if request.get('fixture') is not fixture or request.get('publication')!='disabled':raise Held('publication/fixture contract mismatch')
 if not fixture:
  if not isinstance(binding,dict) or not isinstance(binding.get('receipt_bytes'),bytes):raise Held('external ROOT direct-model admission required')
  raw=binding['receipt_bytes'];receipt=json.loads(raw);lease=binding['lease'];digest=sha(raw)
  if digest!=binding.get('expected_sha256') or digest!=lease.get('model_admission_receipt_sha256') or receipt.get('status')!=(DELIVERY_STATUS if request['mode']==DELIVERY_MODE else 'USER_ADMITTED_FOR_UNPUBLISHED_DIRECT_TEST_ONLY') or receipt.get('model_version')!=request.get('model_version') or receipt.get('publication')!='disabled' or lease.get('candidate')!='TOUR_FINAL_FIS50_ELO_FC_HISTORY_V2' or lease.get('status')!='LEASED' or not utc(lease['issued_utc'])<=utc(now)<utc(lease['expires_utc']):raise Held('unpublished direct receipt/scope mismatch')
 if request['mode']==DELIVERY_MODE and (receipt.get('game_price_policy')!='EXACT_OFFICIAL_FIS_CODE_ACTIVE_PRICE_V1' or request.get('input_provenance',{}).get('game_price_policy')!=receipt.get('game_price_policy') or receipt.get('purpose')!='FANTASY_POST_DELIVERY' or receipt.get('raw_field_sha256')!=request.get('input_provenance',{}).get('raw_field_sha256') or receipt.get('input_manifest_sha256')!=request.get('input_provenance',{}).get('input_manifest_sha256') or receipt.get('selection_contract')!='SELECT_ELIGIBLE_BEFORE_MATH_V1' or receipt.get('price_sha256')!=request.get('input_provenance',{}).get('price_sha256')):raise Held('delivery field/price/purpose binding mismatch')
 if utc(request['information_cutoff'])>utc(now) or utc(now)>=utc(request['lock']):raise Held('future cutoff/locked test')
 rules=request['rules']
 if rules.get('authority')!='USER_CONFIRMED_FANTASYXC_FIS_OVERALL' or len(rules.get('rank_awards',[]))!=50 or sha(canonical(rules))!=request['target_rules_sha256']:raise Held('wrong FIS50 label/estimate scale')
 if type(rules.get('budget')) is not int or type(rules.get('max_per_sex')) is not int or rules['budget']<=0 or rules['max_per_sex']<=0:raise Held('invalid roster rules')
 field=keyed(request['field'],'athlete_id');forecast={}
 for row in request['predictions']:
  key=(text(row['sex']),text(row['model_id']))
  if key in forecast:raise Held('duplicate typed direct prediction')
  forecast[key]=row
 modelkeys=[(r['sex'],r['model_id']) for r in field.values()]
 if len(modelkeys)!=len(set(modelkeys)) or set(modelkeys)!=set(forecast):raise Held('direct field/prediction identity mismatch')
 validate_coverage(request['coverage'],list(field.values()),utc(request['information_cutoff']),expected_fixture=fixture)
 validate_form_provenance(request,binding)
 result=[];codes=set()
 for game,actor in field.items():
  f=forecast[(actor['sex'],actor['model_id'])]
  if f.get('objective_kind')!=OBJECTIVE:raise Held('rank-implied quantity cannot replace direct expected mean')
  raw=signed(f['mu_raw']);value=number(f['direct_expected_FIS50'])
  if value!=max(Decimal(0),min(Decimal(300),raw)):raise Held('unreported direct-mean bounds transformation')
  if type(actor.get('price')) is not int or actor['price']<=0 or actor['sex'] not in ['M','L'] or not actor['fis_code'].isdigit() or actor['fis_code'] in codes:raise Held('invalid native/price/sex')
  if request['mode']==DELIVERY_MODE and (actor.get('game_price_policy')!='EXACT_OFFICIAL_FIS_CODE_ACTIVE_PRICE_V1' or actor.get('official_fis_code')!=actor['fis_code'] or actor['athlete_id']!=actor['fis_code']):raise Held('delivery requires exact original official code game ID')
  codes.add(actor['fis_code']);result.append({'canonical_athlete_id':game,'canonical_name':text(actor['name']),'canonical_nation':text(actor['nation']),'fis_code':actor['fis_code'],'sex':actor['sex'],'price':actor['price'],'total_points':value})
 return result

def build_direct(request,path,*,now,binding=None):
 rows=prepare_direct(request,now=now,binding=binding);team,value,cost=optimize_rows(rows,budget=request['rules']['budget'],max_per_sex=request['rules']['max_per_sex'])
 body={'schema':SCHEMA,'mode':request['mode'],'fixture':request['fixture'],'publication':'disabled','objective_kind':OBJECTIVE,'model_version':request['model_version'],'request_sha256':sha(canonical(request)),'coverage':request['coverage'],'target_rules_sha256':request['target_rules_sha256'],'model_qualification':request.get('model_qualification',{}),'input_provenance':request.get('input_provenance',{}),'cost':cost,'expected_FIS50_points':str(value),'team':[{'athlete_id':r['canonical_athlete_id'],'name':r['canonical_name'],'sex':r['sex'],'price':r['price'],'direct_expected_FIS50':str(r['total_points'])} for r in team],'rankings':{sex:[{'athlete_id':r['canonical_athlete_id'],'name':r['canonical_name'],'sex':sex,'price':r['price'],'direct_expected_FIS50':str(r['total_points'])} for r in sorted((r for r in rows if r['sex']==sex),key=lambda r:(-r['total_points'],r['canonical_athlete_id']))] for sex in ['M','L']}}
 envelope={'body':body,'sha256':sha(canonical(body))};persist(path,canonical(envelope));return envelope

def consume_direct(request,path,*,now,binding=None):
 rows=prepare_direct(request,now=now,binding=binding);envelope=json.loads(Path(path).read_bytes());b=envelope['body']
 if envelope['sha256']!=sha(canonical(b)) or b['request_sha256']!=sha(canonical(request)) or b['objective_kind']!=OBJECTIVE or b['coverage']!=request['coverage'] or b['fixture']!=request['fixture'] or b['model_version']!=request['model_version'] or b['publication']!='disabled' or b.get('model_qualification')!=request.get('model_qualification',{}) or b.get('input_provenance',{})!=request.get('input_provenance',{}):raise Held('direct product readback mismatch')
 expected={r['canonical_athlete_id']:r for r in rows};cost=0;value=Decimal(0);sexes=[];seen=set()
 for member in b['team']:
  key=member['athlete_id']
  if key in seen or key not in expected:raise Held('unknown/duplicate selected athlete')
  seen.add(key);r=expected[key]
  if member['price']!=r['price'] or member['sex']!=r['sex'] or number(member['direct_expected_FIS50'])!=r['total_points']:raise Held('changed direct objective/price')
  cost+=r['price'];value+=r['total_points'];sexes.append(r['sex'])
 if cost!=b['cost'] or cost>request['rules']['budget'] or value!=number(b['expected_FIS50_points']) or any(sexes.count(s)>request['rules']['max_per_sex'] for s in ['M','L']):raise Held('infeasible/corrupt direct team')
 return b

def write_direct_post(request,product,path,*,now,binding=None):
 b=consume_direct(request,product,now=now,binding=binding)
 lines=['---','title: "UNPUBLISHED direct Tour FIS50 expected-points test"','draft: true','publication: disabled','---','','# Direct expected overall FIS50 points — unpublished test',f"Model: {request['model_version']}. Fixed LINEAR ADDITIVE Gaussian identity Elo/FC base plus earlier-OOF personal-overall complement; no nonlinear smooths or count override.",'Conditional on classified outcomes and declared included field. Not confirmed starters/current eligibility or production adoption.','Combined prebound means and base values are retained; no-history actors keep the exact base mean. No arbitrary newcomer variance penalty. Direct conditional game-point means drive the optimizer. No2.5, second rank/re-award, or forced pool normalization. Seeded residual-score/rank outputs are separate uncalibrated diagnostics.']
 provenance=b.get('input_provenance',{})
 if provenance:lines += [f"Price capture UTC: {provenance['price_capture_utc']}; provider as-of: {provenance.get('price_provider_as_of') or 'UNKNOWN'}; SHA256 {provenance['price_sha256']}; selection {provenance['game_selection_id']}; scoring {provenance['scoring_version']}. Retained price is not current eligibility authority."]
 for sex,q in b.get('model_qualification',{}).items():
  lines += [f"{sex} history complement: {q['status']}; effective beta {q['beta_effective']}. Unqualified endpoint/unavailable calibration retains independent base forecast. Personal-history age/support is explicit; normalized decay is not an inactivity penalty."]
 for sex,c in b['coverage']['by_sex'].items():lines += [f"{sex}: original {c['original_count']}, included {c['included_count']}, excluded {c['excluded_count']}; {c['field_source']}; {c['source_url']}; as of {c['source_as_of']}; SHA256 {c['source_sha256']}."]+[f"Excluded {r['source_native_id']} / FIS code {r.get('fis_code','unknown')} — {r['name']}: {r['reason']}" for r in c['excluded']]
 # Render the exact persisted provenance, not a detached summary or recomputation.
 for sex,c in b['coverage']['by_sex'].items():
  provenance=c.get('form_feature_provenance',{})
  actors={(a['sex'],a['model_id']):a for a in request['field']}
  imputed=[(aid,p) for aid,p in provenance.items() if p.get('status')=='IMPUTED_Q1']
  if imputed:lines += ['\n### '+sex+' missing-form fallback disclosure','These are imputed feature inputs, not observed race results or personal Tour ability.','| Athlete | Native ID | Feature | Status | Form value | Observed donors | Method / scope | Strict cutoff | Reason |','|---|---|---|---|---:|---:|---|---|---|']
  for aid,p in imputed:
   actor=actors.get((sex,aid))
   native=next((i['source_native_id'] for i in c['included'] if i['model_id']==aid),None)
   if actor is None or not native or p.get('feature')!='Distance_F_Last_5_PreOpen' or p.get('sex')!=sex or p.get('quartile_type')!=7 or type(p.get('donor_count')) is not int or p.get('donor_count')!=len(p.get('donors',[])) or p.get('donor_count',0)<=0 or signed(p['value'])!=signed(p['quartile_value']):raise Held('invalid visible Q1 provenance')
   lines += [f"| {actor['name']} | {native} | {p['feature']} | IMPUTED_Q1 | {p['value']} | {p['donor_count']} | R type7 Q1; same-sex {sex}, edition {p['edition']}; finite observed pre-opening field donors | Date < {p['strict_cutoff']} | {p['reason']} |",f"Q1 policy: {p['policy']}. B-form source: {p['B_form_source']}. Empty donors: {p['all_missing_policy']}. Source: {c['source_url']}; captured/as of {c['source_as_of']}; SHA256 {c['source_sha256']}."]
 lines += [f"\nRoster cost {b['cost']}/{request['rules']['budget']}; direct expected FIS50 total {b['expected_FIS50_points']}. This is an offline test, not a submitted/recommended eligible team."]
 for sex in ['M','L']:
  lines += ['\n## '+sex+' direct expected overall awards','| Athlete | Price | Direct expected FIS50 |','|---|---:|---:|']+[f"| {r['name']} | {r['price']} | {r['direct_expected_FIS50']} |" for r in b['rankings'][sex]]
 if request['mode']==DELIVERY_MODE:
  lines=[line.replace('UNPUBLISHED direct Tour FIS50 expected-points test','Tour Fantasy staged delivery preview').replace('Direct expected overall FIS50 points — unpublished test','Direct expected overall FIS50 points — staged delivery preview').replace('Not confirmed starters/current eligibility or production adoption.','Official-field provenance is stated below; withdrawals and eligibility may change. This receipt permits only this staged delivery.').replace('This is an offline test, not a submitted/recommended eligible team.','This is an offline delivery preview, not an account submission or eligibility guarantee.') for line in lines]
 persist(path,('\n'.join(lines)+'\n').encode());return {'path':str(path),'sha256':sha(Path(path).read_bytes()),'fixture':request['fixture'],'publication':'disabled'}
