"""Internal supplied-snapshot team evaluator; no acquisition, fitting or publication."""
from __future__ import annotations

import argparse
import hashlib
import json
from datetime import datetime, timezone
from decimal import Decimal
from pathlib import Path

from pipelines.cross_country_fantasy_contract import BUDGET, ATHLETES_PER_SEX, validate_team
from pipelines.cross_country_fantasy_optimizer import (
    FantasyOptimizerError, _normalized_rows, _optimize_objective,
)

VERSION = 'nordicnumbers.internal-fantasy-lab/v1'
RULES = 'internal-regular-wc-finish-100k-16-8x2/v1'
POINTS = (100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
LIMIT = 2 * 1024 * 1024

class LabError(ValueError):
    pass

class Unavailable(LabError):
    pass

def canonical(value):
    return (json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False)+'\n').encode()

def digest(value):
    return hashlib.sha256(canonical(value)).hexdigest()

def require(condition, reason):
    if not condition:
        raise LabError(reason)

def exact(value, keys, label):
    require(isinstance(value, dict) and set(value) == set(keys), label+': closed fieldset mismatch')

def sha(value):
    require(isinstance(value, str) and len(value)==64 and all(c in '0123456789abcdef' for c in value), 'invalid SHA256')
    return value

def text(value, label):
    require(isinstance(value, str) and bool(value.strip()) and len(value)<=160, label+': required literal string')
    return value

def number(value, label, maximum=None):
    require(type(value) in (int,float) or isinstance(value,str), label+': numeric required')
    try: result=Decimal(str(value))
    except Exception as exc: raise LabError(label+': invalid number') from exc
    require(result.is_finite() and result>=0 and (maximum is None or result<=maximum), label+': numeric bounds')
    return result

def instant(value):
    text(value,'timestamp')
    try: result=datetime.fromisoformat(value.replace('Z','+00:00'))
    except ValueError as exc: raise LabError('invalid timestamp') from exc
    require(result.tzinfo is not None and result.utcoffset().total_seconds()==0,'UTC timestamp required')
    return result

def pairs(items):
    result={}
    for key,value in items:
        require(key not in result,'duplicate JSON key: '+key)
        result[key]=value
    return result

def read_pinned(path, expected):
    sha(expected)
    with Path(path).open('rb') as handle: raw=handle.read(LIMIT+1)
    require(len(raw)<=LIMIT,'snapshot exceeds 2MiB')
    require(hashlib.sha256(raw).hexdigest()==expected,'consumed snapshot SHA mismatch')
    try: value=json.loads(raw,object_pairs_hook=pairs,parse_constant=lambda _: (_ for _ in ()).throw(LabError('nonfinite JSON')))
    except (UnicodeDecodeError,json.JSONDecodeError) as exc: raise LabError('invalid JSON') from exc
    return value

def write_new(path, value):
    path=Path(path);path.parent.mkdir(parents=True,exist_ok=True)
    with path.open('xb') as handle: handle.write(canonical(value))
    return hashlib.sha256(path.read_bytes()).hexdigest()

def event_key(event):
    return event['namespace'],event['event_id'],event['stage'],event['sex']

def person_key(person):
    return person['sex'],person['canonical_id']

def native(value):
    exact(value,{'namespace','profile_id','fis_code'},'native identity')
    require(value['namespace']=='FIS:CC','native namespace must be FIS:CC')
    for key in ('profile_id','fis_code'):
        require(isinstance(value[key],str) and value[key].isascii() and value[key].isdigit() and not value[key].startswith('0'),'native key must be a positive literal string')
    return value

def components(snapshot):
    athletes=snapshot['athletes']
    return {
        'prices':[{'key':person_key(a),'price':a['price']} for a in athletes],
        'eligibility':[{'key':person_key(a),'eligibility':a['eligibility'],'active':a['active'],'is_team':a['is_team']} for a in athletes],
        'forecast':[{'key':person_key(a),'predictions':a['predictions'],'aggregate_expected_points':a['aggregate_expected_points']} for a in athletes],
        'identity':[{'key':person_key(a),'native':a['native']} for a in athletes],
        'event_registry':snapshot['events'],
    }

def validate_snapshot(s):
    exact(s,{'schema','study_id','weekend_id','data_class','cutoff_utc','created_at','rules_version',
             'forecast_representation','forecast_role','forecast_provenance','price_currency','events','athletes','coverage','availability'},'decision snapshot')
    require(s['schema']==VERSION and s['rules_version']==RULES,'unsupported lab/scoring rules version')
    require(s['data_class'] in {'synthetic_functional','original_retained_forecast_diagnostic','retrospective_replay_uncertified'},'causal real-replay approval not implemented')
    for k in ('study_id','weekend_id'): text(s[k],k)
    require(s['price_currency']=='game_credits','price currency must be captured game credits')
    provenance=s['forecast_provenance']
    exact(provenance,{'run_id','code_revision','input_snapshot_sha256','producer_timestamp'},'forecast provenance')
    text(provenance['run_id'],'forecast run ID');sha(provenance['input_snapshot_sha256'])
    revision=provenance['code_revision']
    require(isinstance(revision,str) and len(revision)==40 and all(c in '0123456789abcdef' for c in revision),'forecast code revision required')
    cutoff=instant(s['cutoff_utc'])
    if instant(provenance['producer_timestamp'])>cutoff: raise Unavailable('forecast producer timestamp after cutoff')
    if instant(s['created_at'])>cutoff: raise Unavailable('decision snapshot was created after cutoff')
    require(isinstance(s['events'],list) and 1<=len(s['events'])<=6,'1..6 regular individual events required')
    events={}
    for event in s['events']:
        exact(event,{'namespace','event_id','stage','sex','start_utc','discipline','competition'},'event')
        require(event['namespace']=='FIS:CC' and isinstance(event['event_id'],str) and event['event_id'].isdigit(),'invalid event namespace/ID')
        require(event['competition']=='WC_regular_individual','unsupported competition category')
        require(event['stage']=='final' and event['sex'] in {'M','L'} and event['discipline'] in {'Sprint_C','Sprint_F','Distance_C_Ind','Distance_F_Ind','Distance_C_Ms','Distance_F_Ms'},'unsupported event mode/stage')
        require(instant(event['start_utc'])>=cutoff,'target event precedes registered deadline')
        key=event_key(event);require(key not in events,'duplicate event');events[key]=event
    require(isinstance(s['athletes'],list) and 16<=len(s['athletes'])<=128,'bounded full decision pool required')
    require(s['forecast_representation'] in {'per_event_q_mu','retained_aggregate_score'},'unsupported forecast representation')
    expected_role='original_retained_forecast' if s['forecast_representation']=='retained_aggregate_score' else 'supplied_expected_points'
    require(s['forecast_role']==expected_role,'forecast vintage/representation mismatch')
    seen=set();codes=set();profiles=set();rows=[]
    for a in s['athletes']:
        exact(a,{'canonical_id','canonical_namespace','native','sex','name','nation','price','active','is_team','eligibility','predictions','aggregate_expected_points'},'athlete')
        text(a['canonical_id'],'canonical ID');text(a['name'],'name');text(a['nation'],'nation')
        require(a['canonical_namespace']=='legacy_ski_canonical_id' and a['sex'] in {'M','L'},'invalid canonical namespace/sex')
        n=native(a['native']);key=person_key(a)
        require(key not in seen and n['fis_code'] not in codes and n['profile_id'] not in profiles,'duplicate/colliding canonical/native identity')
        seen.add(key);codes.add(n['fis_code']);profiles.add(n['profile_id'])
        if a['price'] is None: raise Unavailable('missing retained price for '+a['canonical_id'])
        require(type(a['price']) is int and a['price']>0,'price must be positive integer game credits')
        require(type(a['active']) is bool and type(a['is_team']) is bool,'active/non-team flags must be booleans')
        require(a['eligibility']!='eligible' or (a['active'] and not a['is_team']),'eligible individual must be active and non-team')
        if a['eligibility']=='unknown': raise Unavailable('unknown deadline eligibility for '+a['canonical_id'])
        require(a['eligibility'] in {'eligible','ineligible'},'invalid eligibility')
        if s['forecast_representation']=='retained_aggregate_score':
            require(a['predictions'] is None,'aggregate snapshot must not invent event components')
            if a['aggregate_expected_points'] is None: raise Unavailable('original retained aggregate score missing')
            score=number(a['aggregate_expected_points'],'aggregate expected score',100*len(events))
        else:
            require(a['aggregate_expected_points'] is None,'per-event snapshot must not replace components with aggregate')
            if a['predictions'] is None: raise Unavailable('per-event q/mu components not retained')
            require(isinstance(a['predictions'],list),'predictions list required');keys=set();score=Decimal(0)
            for prediction in a['predictions']:
                exact(prediction,{'event_id','q','conditional_mu','known_status'},'prediction')
                e=('FIS:CC',prediction['event_id'],'final',a['sex']);require(e in events and e not in keys,'unknown/duplicate prediction event');keys.add(e)
                q=number(prediction['q'],'q',1);mu=number(prediction['conditional_mu'],'conditional mu',100)
                require(prediction['known_status'] in {'IN','OUT','UNKNOWN'},'invalid known status')
                require(prediction['known_status']=='UNKNOWN' or q==(1 if prediction['known_status']=='IN' else 0),'known event mask contradicts q')
                score+=q*mu
            require(keys=={k for k in events if k[3]==a['sex']},'missing sex-specific event prediction')
        if a['eligibility']=='eligible':
            rows.append({'canonical_athlete_id':a['canonical_id'],'fis_code':n['fis_code'],'canonical_name':a['name'],
                         'canonical_nation':a['nation'],'sex':a['sex'],'price':a['price'],
                         **{k:str(score) for k in ('total_points','total_safe','total_upside','sprint_points','distance_points')},
                         'sprint_races_count':0,'distance_races_count':0})
    exact(s['coverage'],{'scope','market_athletes','pool_athletes','outside_pool'},'coverage')
    c=s['coverage'];require(c['scope']=='retained_admitted_priced_pool','pool scope must be explicit')
    require(all(type(c[k]) is int and c[k]>=0 for k in ('market_athletes','pool_athletes','outside_pool')) and c['pool_athletes']==len(s['athletes']) and c['market_athletes']==c['pool_athletes']+c['outside_pool'],'coverage accounting mismatch')
    evidence=s['availability'];require(isinstance(evidence,dict) and set(evidence)==set(components(s)),'availability evidence roles incomplete')
    for role,content in components(s).items():
        record=evidence[role];exact(record,{'component_sha256','source_sha256','observed_at','retained_at','independent_receipt_sha256'},role+' evidence')
        require(record['component_sha256']==digest(content),'component/source cross-hash mismatch: '+role);sha(record['source_sha256'])
        if record['observed_at'] is None or record['retained_at'] is None: raise Unavailable('historical availability unknown: '+role)
        observed=instant(record['observed_at']);retained=instant(record['retained_at'])
        require(retained>=observed,'retention precedes observation')
        if retained>cutoff: raise Unavailable('post-cutoff availability: '+role)
        if record['independent_receipt_sha256'] is not None: sha(record['independent_receipt_sha256'])
    require(BUDGET==100000 and ATHLETES_PER_SEX==8,'optimizer contract changed')
    return _normalized_rows({'rows':rows})

def optimize(rows, objective_values=None):
    copied=[dict(r) for r in rows]
    if objective_values is not None:
        for row in copied: row['total_points']=Decimal(str(objective_values[(row['sex'],row['canonical_athlete_id'])]))
    try: team,value,cost=_optimize_objective(copied,objective='normal')
    except FantasyOptimizerError as exc: raise Unavailable('legal team unavailable: '+str(exc)) from exc
    legality=validate_team(objective='normal',team_rows=team)
    return {'team':team,'objective':str(value),'cost':cost,'legality':legality}

def adapter_pins():
    root=Path(__file__).resolve().parent
    return {name:hashlib.sha256((root/name).read_bytes()).hexdigest() for name in
            ('fantasy_model_lab.py','cross_country_fantasy_optimizer.py','cross_country_fantasy_contract.py',
             'cross_country_fantasy_prices.py','cross_country_weekend_shadow.py')}

def select(snapshot, snapshot_sha256):
    sha(snapshot_sha256);rows=validate_snapshot(snapshot)
    return {'schema':VERSION,'phase':'frozen_decisions','snapshot_sha256':snapshot_sha256,
            'weekend_id':snapshot['weekend_id'],'cutoff_utc':snapshot['cutoff_utc'],'rules_version':RULES,
            'data_class':snapshot['data_class'],'forecast_role':snapshot['forecast_role'],
            'adapter_pins':adapter_pins(),'pool_sha256':digest(snapshot['athletes']),
            'decisions':{'expected_points':optimize(rows),'price_only':optimize(rows,{(r['sex'],r['canonical_athlete_id']):r['price'] for r in rows})},
            'input_clock_evidence':'supplied metadata; no independent timestamp authentication claimed',
            'visibility':'internal_only','publication':False,'fits':0}

def validate_decision(snapshot, snapshot_sha256, decision):
    rows=validate_snapshot(snapshot)
    exact(decision,{'schema','phase','snapshot_sha256','weekend_id','cutoff_utc','rules_version',
                    'data_class','forecast_role','adapter_pins','pool_sha256','decisions',
                    'input_clock_evidence','visibility','publication','fits'},'frozen decision')
    require(decision['schema']==VERSION and decision['phase']=='frozen_decisions'
            and decision['snapshot_sha256']==snapshot_sha256 and decision['pool_sha256']==digest(snapshot['athletes']),
            'frozen decision snapshot binding mismatch')
    for key in ('weekend_id','cutoff_utc','data_class','forecast_role'):
        require(decision[key]==snapshot[key],'frozen decision context mismatch: '+key)
    require(decision['adapter_pins']==adapter_pins() and decision['rules_version']==RULES
            and decision['visibility']=='internal_only' and decision['publication'] is False
            and type(decision['fits']) is int and decision['fits']==0,'decision source/capability mismatch')
    require(set(decision['decisions'])=={'expected_points','price_only'},'strategy set changed')
    pool={(r['sex'],r['canonical_athlete_id']):r for r in rows}
    for strategy,chosen in decision['decisions'].items():
        exact(chosen,{'team','objective','cost','legality'},'chosen team')
        legality=validate_team(objective='normal',team_rows=chosen['team'])
        require(legality==chosen['legality'] and chosen['cost']==legality['total_price'],'illegal frozen team/cost')
        value=Decimal(0)
        for athlete in chosen['team']:
            key=(athlete['sex'],athlete['canonical_athlete_id']);require(key in pool,'team athlete outside frozen eligible pool')
            row=pool[key];score=row['total_points'] if strategy=='expected_points' else Decimal(row['price'])
            expected={'canonical_athlete_id':row['canonical_athlete_id'],'fis_code':row['fis_code'],
                      'skier':row['canonical_name'],'nation':row['canonical_nation'],'sex':row['sex'],
                      'price':row['price'],'objective_points':float(score)}
            require(athlete==expected,'frozen team identity/price/objective mismatch');value+=score
        require(number(chosen['objective'],'team objective')==value,'frozen team objective sum mismatch')
    return rows

def evaluate(snapshot, snapshot_sha256, decision, results, hindsight=False):
    # Rebuild/validate frozen teams from prediction inputs BEFORE touching labels.
    validate_decision(snapshot,snapshot_sha256,decision)
    exact(results,{'schema','snapshot_sha256','truth_version','observed_at','source_sha256','rows'},'results')
    require(results['schema']==VERSION and results['snapshot_sha256']==snapshot_sha256,'results snapshot/version mismatch')
    text(results['truth_version'],'truth version');sha(results['source_sha256']);observed=instant(results['observed_at'])
    events={event_key(e):e for e in snapshot['events']};pool={person_key(a):a for a in snapshot['athletes']}
    require(isinstance(results['rows'],list) and len(results['rows'])<=len(pool)*len(events),'invalid result rows')
    values={}
    for row in results['rows']:
        exact(row,{'canonical_id','sex','native','event_id','status','place'},'result')
        p=(row['sex'],row['canonical_id']);e=('FIS:CC',row['event_id'],'final',row['sex'])
        require(p in pool and native(row['native'])==pool[p]['native'] and e in events,'result identity/event/native join mismatch')
        require(observed>=instant(events[e]['start_utc']),'results observed before event start')
        key=(p,e);require(key not in values,'duplicate result athlete/event')
        status=row['status']
        if status=='CLASSIFIED':
            require(type(row['place']) is int and row['place']>0,'classified place must be positive integer')
            points=POINTS[row['place']-1] if row['place']<=50 else 0
        else:
            require(status in {'DNS','DNF','DSQ','UNKNOWN','CANCELLED'} and row['place'] is None,'terminal status must not invent numeric placing')
            points=0 if status in {'DNS','DNF','DSQ'} else None
        values[key]=points
    athlete_scores={};contributions={}
    for p,a in pool.items():
        event_values=[{'event_id':e[1],'points':values.get((p,e))} for e in events if e[3]==p[0]]
        known=sum(v['points'] for v in event_values if v['points'] is not None);unknown=sum(v['points'] is None for v in event_values)
        contributions[p]={'canonical_id':p[1],'sex':p[0],'native':a['native'],'events':event_values,
                          'known_subtotal':known,'unknown_events':unknown,'total':None if unknown else known}
        athlete_scores[p]=None if unknown else known
    teams={}
    for strategy,chosen in decision['decisions'].items():
        validate_team(objective='normal',team_rows=chosen['team'])
        per_athlete=[contributions[(a['sex'],a['canonical_athlete_id'])] for a in chosen['team']]
        subtotal=sum(a['known_subtotal'] for a in per_athlete);unknown=sum(a['unknown_events'] for a in per_athlete)
        teams[strategy]={'status':'UNSCORABLE' if unknown else 'SCORED','total':None if unknown else subtotal,
                         'known_subtotal':subtotal,'unknown_events':unknown,'lower_bound':subtotal,
                         'upper_bound':subtotal+100*unknown,'cost':chosen['cost'],'contributions':per_athlete}
    paired=None if any(t['total'] is None for t in teams.values()) else teams['expected_points']['total']-teams['price_only']['total']
    oracle={'status':'NOT_REQUESTED','role':'same_frozen_pool_hindsight_upper_bound_not_strategy'}
    if hindsight:
        rows=validate_snapshot(snapshot);eligible={(r['sex'],r['canonical_athlete_id']) for r in rows}
        if any(athlete_scores[p] is None for p in eligible): oracle['status']='UNAVAILABLE_UNKNOWN_POOL_OUTCOMES'
        else:
            best=optimize(rows,athlete_scores);total=int(Decimal(best['objective']))
            oracle.update(status='SCORED',total=total,team=best['team'],scope=snapshot['coverage']['scope'],
                          regret={k:None if v['total'] is None else total-v['total'] for k,v in teams.items()})
    return {'schema':VERSION,'phase':'evaluated','weekend_id':snapshot['weekend_id'],'data_class':snapshot['data_class'],
            'decision_sha256':digest(decision),'truth_version':results['truth_version'],'rules_version':RULES,
            'status_convention':'DNS/DNF/DSQ=0 internal finish-points target; not a universal game settlement claim',
            'teams':teams,'paired_model_minus_price':paired,'paired_evaluable':paired is not None,
            'oracle':oracle,'coverage':snapshot['coverage'],
            'matched_result_rows':len(values),'registered_eligible_athletes':sum(a['eligibility']=='eligible' for a in pool.values()),
            'unknown_pool_athlete_events':sum(a['unknown_events'] for a in contributions.values()),
            'per_event_components_recorded':snapshot['forecast_representation']=='per_event_q_mu',
            'visibility':'internal_only','publication':False,
            'interpretation':'one weekend diagnostic; no historical/model-skill claim or automatic adoption'}

def main():
    parser=argparse.ArgumentParser(description=__doc__);sub=parser.add_subparsers(dest='command',required=True)
    for name in ('select','evaluate'):
        p=sub.add_parser(name);p.add_argument('--snapshot',type=Path,required=True);p.add_argument('--snapshot-sha256',required=True);p.add_argument('--output',type=Path,required=True)
        if name=='evaluate':
            p.add_argument('--decision',type=Path,required=True);p.add_argument('--decision-sha256',required=True)
            p.add_argument('--results',type=Path,required=True);p.add_argument('--results-sha256',required=True);p.add_argument('--hindsight',action='store_true')
    args=parser.parse_args()
    try:
        snapshot=read_pinned(args.snapshot,args.snapshot_sha256)
        if args.command=='select': output=select(snapshot,args.snapshot_sha256)
        else:
            decision=read_pinned(args.decision,args.decision_sha256)
            validate_decision(snapshot,args.snapshot_sha256,decision)
            results=read_pinned(args.results,args.results_sha256)
            output=evaluate(snapshot,args.snapshot_sha256,decision,results,args.hindsight)
            output['results_sha256']=args.results_sha256
            output['decision_file_sha256']=args.decision_sha256
        result_hash=write_new(args.output,output);print(json.dumps({'status':'COMPLETE','output':str(args.output),'sha256':result_hash}));return 0
    except (ValueError,TypeError,KeyError,OSError) as exc:
        print(json.dumps({'status':'UNAVAILABLE' if isinstance(exc,Unavailable) else 'BLOCKED','reason':str(exc)}));return 2

if __name__=='__main__': raise SystemExit(main())
