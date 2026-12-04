"""Internal fixed-mu athlete participation/point comparison; no prices or fits."""
from __future__ import annotations
import argparse
from datetime import date
import hashlib
import json
from pathlib import Path
from statistics import mean
import math

from pipelines.model_lab import canonical, digest, utc, LabError, require
from pipelines.xc_attended_weekend_candidate import estimate, TYPES
from pipelines.xc_existing_quota_bridge import normalize

SCHEMA='nordicnumbers.xc-athlete-points-participation-study/v1'
WC_FINISH_POINTS=(100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
PROTOCOL_SHA256='3c9da3c84e7151bfc190ee072141d058d0045b0b46b27b6c02a2834d70802fca'


def hash_value(value):
    require(isinstance(value,str) and len(value)==64 and all(c in '0123456789abcdef' for c in value),'SHA256 required')


def key(row):
    return row['sex'],row['canonical_id_string'],row['event_id']


def read(path,pin):
    hash_value(pin)
    with Path(path).open('rb') as handle:raw=handle.read(2*1024*1024+1)
    require(len(raw)<=2*1024*1024 and hashlib.sha256(raw).hexdigest()==pin,'consumed input hash/size mismatch')
    def pairs(items):
        result={}
        for k,v in items:
            require(k not in result,'duplicate JSON key');result[k]=v
        return result
    return json.loads(raw,object_pairs_hook=pairs)


def write_new(path,value):
    path=Path(path);path.parent.mkdir(parents=True,exist_ok=True)
    with path.open('xb') as handle:handle.write(canonical(value))


def availability(value,cutoff):
    if value is None:return False
    require(utc(value)<cutoff,'source unavailable at cutoff')
    return True


def validate_input(data):
    require(isinstance(data,dict) and data.get('schema')==SCHEMA and data.get('protocol_sha256')==PROTOCOL_SHA256,'schema/protocol mismatch')
    require(not ({'results','outcomes','actual_score','realized_points'} & data.keys()),'outcomes are not forecast inputs')
    require(data.get('vintage_class') in {'synthetic_functional','retained_metadata_diagnostic','retrospective_uncertified'},'independent causal replay approval not implemented')
    require(data.get('baseline_clock')=='logical_date','baseline comparison must share explicit logical-date clock')
    require(data.get('split') in {'development','holdout1','holdout2'},'finite split required')
    hash_value(data['split_registration_sha256']);hash_value(data['production_source_sha256'])
    cutoff=utc(data['information_cutoff_at']);logical=date.fromisoformat(data['logical_date'])
    start=date.fromisoformat(data['target_meeting_start'])
    require(start<=logical,'target meeting begins after logical event date')
    require(isinstance(data['meeting_records'],list) and len(data['meeting_records'])<=512,'bounded meeting registry required')
    require(data['registry_sha256']==digest(data['meeting_records']),'registry cross-hash mismatch')
    meetings={};certified=True
    for m in data['meeting_records']:
        k=(m['meeting_id'],m['sex']);require(k not in meetings and m['sex'] in {'M','L'},'duplicate/invalid meeting')
        require(type(m['season']) is int and date.fromisoformat(m['start_date'])<=date.fromisoformat(m['end_date']),'invalid meeting chronology')
        hash_value(m['source_sha256']);hash_value(m['classification_evidence'])
        certified=availability(m['available_at_or_unknown'],cutoff) and certified
        require(m['normal_WC_classification'] in {'ordinary_WC','TdS','stage','Worlds','OWG','team','relay','summer'},'reviewed competition classification required')
        require(isinstance(m['type_offers'],dict) and set(m['type_offers'])<=TYPES,'invalid type registry')
        require(type(m['offered_types_complete']) is bool,'type-offer completeness must be explicit')
        parents=[]
        for typ,ids in m['type_offers'].items():
            require(isinstance(ids,list) and ids and all(isinstance(i,str) and i for i in ids),'parent competition registry required')
            parents.extend(ids)
        require(len(parents)==len(set(parents)),'competition parent maps to multiple types')
        meetings[k]=m
    records={};seen=set()
    require(isinstance(data['athlete_competition_records'],list) and len(data['athlete_competition_records'])<=10000,'bounded start evidence required')
    for r in data['athlete_competition_records']:
        require(isinstance(r['canonical_id_string'],str) and r['canonical_id_string'] and r['sex'] in {'M','L'},'literal canonical ID/sex required')
        m=meetings.get((r['meeting_id'],r['sex']));require(m is not None,'start evidence outside meeting registry')
        require(r['source_event_id'] in m['source_event_ids'] and r['parent_competition_id'] in m['type_offers'].get(r['type'],[]),'competition/type/event provenance mismatch')
        require(r['stage'] in {'qualification','heat','final'},'unknown competition stage')
        require(r['type'].startswith('Sprint') or r['stage']=='final','qualification stage on non-sprint')
        identity=(r['sex'],r['canonical_id_string'],r['meeting_id'],r['source_event_id'],r['stage'])
        require(identity not in seen,'duplicate competition evidence');seen.add(identity)
        when=date.fromisoformat(r['date']);require(date.fromisoformat(m['start_date'])<=when<=date.fromisoformat(m['end_date']),'event outside meeting dates')
        hash_value(r['source_sha256']);certified=availability(r['available_at_or_unknown'],cutoff) and certified
        value=r['started_tristate'];require(value is None or type(value) is bool,'started must be true/false/unknown')
        require(r['status'] in {'CLASSIFIED','DNF','DSQ','DNS','NOT_ENTERED','UNKNOWN'},'unknown start status')
        require(r['status'] not in {'CLASSIFIED','DNF'} or value is True,'classified/DNF requires a start')
        require(r['status']!='DNS' or value is False,'DNS alone does not establish attendance')
        require(r['status']!='UNKNOWN' or value is None,'unknown is not absence')
        proof=r['negative_or_completeness_evidence']
        if proof is not None:hash_value(proof)
        require(r['status']!='NOT_ENTERED' or (value is False and proof is not None),'nonentry needs explicit evidence')
        records.setdefault((r['sex'],r['canonical_id_string'],r['meeting_id']),[]).append(r)
    require(isinstance(data['target_rows'],list) and 1<=len(data['target_rows'])<=128,'bounded complete target quota vectors required')
    targets={};types={};person_natives={};native_keys={}
    for t in data['target_rows']:
        require(isinstance(t['canonical_id_string'],str) and t['canonical_id_string'] and t['sex'] in {'M','L'},'target canonical key must be literal')
        k=key(t);require(k not in targets and t['type'] in TYPES,'duplicate target/type')
        require(t['meeting_id']==data['target_meeting_id'],'target meeting mismatch')
        require(utc(t['start_at'])>=cutoff,'forecast cutoff is after target start')
        require(type(t['baseline_raw_q']) in (int,float) and 0<=t['baseline_raw_q']<=1,'invalid baseline raw q')
        require(type(t['conditional_mu']) in (int,float) and 0<=t['conditional_mu']<=100,'invalid fixed conditional mean')
        require(t['national_selection_scope'] in {'positive_weekend','explicit_event','complete_country_out','unknown'},'invalid source scope')
        for field in ('model_receipt_sha256','history_receipt_sha256','identity_receipt_sha256'):hash_value(t[field])
        require(isinstance(t['nation'],str) and t['nation'],'target nation required')
        n=t['native'];require(n['namespace']=='FIS:CC' and all(isinstance(n[x],str) and n[x].isascii() and n[x].isdigit() for x in ('profile_id','fis_code')),'invalid target native identity')
        person=(t['sex'],t['canonical_id_string']);physical=(n['namespace'],n['profile_id'],n['fis_code'])
        require(person not in person_natives or person_natives[person]==physical,'canonical/native identity changed across events')
        native_key=(t['sex'],t['event_id'],physical)
        require(native_key not in native_keys or native_keys[native_key]==person,'native identity assigned to multiple canonical targets')
        person_natives[person]=physical;native_keys[native_key]=person
        if t['national_selection_scope']!='unknown':
            hash_value(t['selection_source_sha256']);require(availability(t['selection_available_at'],cutoff),'selection availability unknown')
        mask=t['event_known_mask'];require(set(mask)=={'official','announced','complete_out'},'closed mask roles required')
        for name in ('official','announced'):require(mask[name] is None or (type(mask[name]) is int and mask[name] in (0,1)),'invalid exact mask')
        require(type(mask['complete_out']) is bool and type(t['official_precedence']) is bool,'mask flags must be booleans')
        require((mask['official'] is not None)==t['official_precedence'],'official precedence contradiction')
        if mask['official'] is not None or mask['announced'] is not None or mask['complete_out']:
            hash_value(t['selection_source_sha256'])
            require(availability(t['selection_available_at'],cutoff),'event mask source availability unknown')
        require(mask['official'] is not None or not(mask['complete_out'] and mask['announced']==1),'conflicting nonofficial masks')
        require(t['national_selection_scope']!='complete_country_out' or mask['complete_out'],'closed OUT scope lacks mask')
        require(t['national_selection_scope']!='explicit_event' or mask['announced'] is not None or mask['official'] is not None,'event scope lacks mask')
        targets[k]=t;types.setdefault((t['sex'],t['type']),set()).add(t['event_id'])
    require(all(len(ids)==1 for ids in types.values()),'UNSUPPORTED_ALLOCATION: repeated target events of one type')
    return cutoff,meetings,records,targets,certified


def observations(target,meetings,records):
    result=[]
    for (meeting_id,sex),m in meetings.items():
        if sex!=target['sex'] or m['normal_WC_classification']!='ordinary_WC':continue
        rows=records.get((sex,target['canonical_id_string'],meeting_id),[])
        states={}
        for parents in m['type_offers'].values():
            for parent in parents:
                rr=[r for r in rows if r['parent_competition_id']==parent]
                if any(r['started_tristate'] is True for r in rr):states[parent]=True
                elif any(r['started_tristate'] is False and r['negative_or_completeness_evidence'] is not None for r in rr):states[parent]=False
                else:states[parent]=None
        any_started=True if any(v is True for v in states.values()) else (False if states and all(v is False for v in states.values()) else None)
        offered=m['type_offers'].get(target['type'],[])
        target_started=True if any(states[p] is True for p in offered) else (False if offered and all(states[p] is False for p in offered) else None)
        result.append({'meeting_id':meeting_id,'first_date':m['start_date'],'completed_date':m['end_date'],
                       'offered_types':list(m['type_offers']),'offered_types_complete':m['offered_types_complete'],
                       'started_any':any_started,'target_started':target_started})
    return result


def forecast(data,input_sha256):
    cutoff,meetings,records,targets,certified=validate_input(data);rows=[]
    for k,t in targets.items():
        mask=t['event_known_mask'];fixed=mask['official'] if mask['official'] is not None else (mask['announced'] if mask['announced'] is not None else (0 if mask['complete_out'] else None))
        detail=estimate(baseline_raw_q=t['baseline_raw_q'],selection_positive=t['national_selection_scope']=='positive_weekend',
                        fixed_event_value=fixed,target_type=t['type'],target_meeting_id=t['meeting_id'],
                        target_meeting_start=data['target_meeting_start'],logical_date=data['logical_date'],cutoff_date=cutoff.date().isoformat(),
                        meetings=observations(t,meetings,records))
        detail['excluded_registry_meetings']=sum(m['sex']==t['sex'] and m['normal_WC_classification']!='ordinary_WC' for m in meetings.values())
        a0=t['baseline_raw_q'] if fixed is None else fixed
        rows.append({**t,'s':detail.get('numerator'),'n':detail.get('denominator'),
                     'unknown_opportunities':detail.get('unknown_meetings'),'support_label':detail['method'],
                     'evidence_type':'strong_event_source' if fixed is not None else 'started_attendance_proxy_not_historical_selection',
                     'q_raw_A0':a0,'q_raw_B1':detail['raw_q'],'candidate':detail,'source_confirmed':fixed is not None,
                     'model_receipt_A0':t['model_receipt_sha256'],'model_receipt_B1':t['model_receipt_sha256']})
    groups=[];layout=[];covered=set();quota_group_keys=set()
    for vector in data['quota_vectors']:
        group_key=(vector['sex'],vector['event_id'],vector['nation'])
        require(group_key not in quota_group_keys,'duplicate national event quota group')
        quota_group_keys.add(group_key)
        require(vector['complete'] is True,'full nation/event quota vector required');hash_value(vector['source_sha256'])
        require(availability(vector['available_at'],cutoff),'quota availability unknown')
        require(type(vector['shared_event_quota']) is int and type(vector['max_nation_starters']) is int and 0<=vector['shared_event_quota']<=vector['max_nation_starters']<=128,'invalid quota bounds')
        members=vector['members'];indices=[]
        for member in members:
            k=(vector['sex'],member['canonical_id_string'],vector['event_id']);require(k in targets and k not in covered,'quota vector missing/duplicate target')
            require(targets[k]['nation']==vector['nation'],'quota nation/identity mismatch')
            require(type(member['personal_quota']) is int and member['personal_quota'] in (0,1),'invalid personal quota')
            covered.add(k);indices.append(next(i for i,r in enumerate(rows) if key(r)==k))
        expected={key(t) for t in targets.values() if (t['sex'],t['event_id'],t['nation'])==group_key}
        require(indices and {key(rows[i]) for i in indices}==expected,'national event quota vector is incomplete')
        for arm in ('A0','B1'):
            groups.append({'q':[rows[i]['q_raw_'+arm] for i in indices],'personal_quota':[m['personal_quota'] for m in members],
                           'shared_event_quota':vector['shared_event_quota'],'max_nation_starters':vector['max_nation_starters']})
            layout.append((vector,arm,indices))
    require(covered==set(targets),'quota field is incomplete')
    response=normalize(groups,data['production_source_sha256']);audits=[]
    require(response['points']==list(WC_FINISH_POINTS),'production finish-points vector changed')
    require(len(response['groups'])==len(layout),'quota response length mismatch')
    for (vector,arm,indices),values in zip(layout,response['groups']):
        require(isinstance(values,list) and len(values)==len(indices),'quota vector response mismatch')
        for i,q in zip(indices,values):rows[i]['q_postquota_'+arm]=q;rows[i]['points_'+arm]=q*rows[i]['conditional_mu']
        audits.append({'sex':vector['sex'],'event_id':vector['event_id'],'nation':vector['nation'],'arm':arm,
            'sum_q':sum(values),'shared_quota':vector['shared_event_quota'],'max_starters':vector['max_nation_starters'],
            'estimated_raw_ones':sum(rows[i]['q_raw_'+arm]==1 and not rows[i]['source_confirmed'] for i in indices),
            'quota_excess':sum(values)>vector['max_nation_starters'] or sum(q for q,m in zip(values,vector['members']) if m['personal_quota']==0)>vector['shared_event_quota']})
    return {'schema':SCHEMA,'phase':'frozen_athlete_forecasts','input_sha256':input_sha256,'protocol_sha256':PROTOCOL_SHA256,
            'source_revision':data['source_revision'],'logical_date':data['logical_date'],'split':data['split'],
            'split_registration_sha256':data['split_registration_sha256'],'vintage_class':data['vintage_class'] if certified else 'retrospective_uncertified',
            'rows':rows,'quota_audit':audits,'scoring_points':response['points'],'conditional_mu_held_fixed':True,
            'source_mask_compliance':all(not r['source_confirmed'] or all(r['q_postquota_'+arm]==r['q_raw_'+arm] for arm in ('A0','B1')) for r in rows),
            'quota_adapter_sha256':response['adapter_sha256'],
            'production_source_sha256':data['production_source_sha256'],'quota_policy':'unchanged pinned production helper','fits':0,'draws':0,'public_output':False}


def evaluate(frozen,truth):
    require(frozen.get('schema')==SCHEMA and frozen.get('phase')=='frozen_athlete_forecasts' and frozen.get('protocol_sha256')==PROTOCOL_SHA256 and frozen.get('conditional_mu_held_fixed') is True,'invalid frozen forecast phase/protocol')
    require(frozen['scoring_points']==list(WC_FINISH_POINTS),'finish-points target changed')
    for target in frozen['rows']:
        for arm in ('A0','B1'):
            q=target['q_postquota_'+arm];mu=target['conditional_mu']
            require(type(q) in (float,int) and math.isfinite(q) and 0<=q<=1 and math.isfinite(mu) and 0<=mu<=100,'invalid frozen q/mu')
            require(math.isclose(target['points_'+arm],q*mu,rel_tol=1e-12,abs_tol=1e-12),'frozen point product mismatch')
    require(truth['forecast_sha256']==digest(frozen),'truth/forecast binding mismatch');hash_value(truth['source_sha256'])
    targets={key(t):t for t in frozen['rows']};outcomes={}
    for actual in truth['rows']:
        k=key(actual);require(k in targets and k not in outcomes and actual['native']==targets[k]['native'],'truth identity/event/native mismatch')
        require(utc(truth['observed_at'])>=utc(targets[k]['start_at']),'truth predates target event')
        status=actual['status'];started=actual['started'];require(started is None or type(started) is bool,'invalid actual started status')
        if status=='CLASSIFIED':
            place=actual['place'];require(type(place) is int and place>0 and started is True,'invalid classified truth')
            points=frozen['scoring_points'][place-1] if place<=50 else 0
        elif status in {'DNS','DNF','DSQ'}:
            require(actual['place'] is None,'terminal outcome cannot invent place')
            require(status!='DNF' or started is True,'DNF must prove start');require(status!='DNS' or started is False,'DNS is not attendance')
            points=0
        else:require(status=='UNKNOWN' and actual['place'] is None and started is None,'unsupported truth status');points=None
        outcomes[k]=(points,started)
    rows=[]
    for k,target in targets.items():
        points,started=outcomes.get(k,(None,None));metrics={}
        for arm in ('A0','B1'):
            error=None if points is None else target['points_'+arm]-points
            metrics[arm]={'point_AE':None if error is None else abs(error),'point_SE':None if error is None else error*error,
                          'point_bias':error,'q_Brier':None if started is None else (target['q_postquota_'+arm]-int(started))**2}
        rows.append({'key':list(k),'actual_points':points,'actual_started':started,'metrics':metrics,'source_confirmed':target['source_confirmed']})
    events=[]
    for event in sorted({(k[0],k[2]) for k in targets}):
        rr=[r for r in rows if (r['key'][0],r['key'][2])==event];summary={}
        for metric in ('point_AE','point_SE','point_bias','q_Brier'):
            eligible=[r for r in rr if r['metrics']['A0'][metric] is not None]
            summary[metric]={'paired_rows':len(eligible),'unknown_rows':len(rr)-len(eligible),
                'A0':mean(r['metrics']['A0'][metric] for r in eligible) if eligible else None,
                'B1':mean(r['metrics']['B1'][metric] for r in eligible) if eligible else None}
            summary[metric]['B1_minus_A0']=None if not eligible else summary[metric]['B1']-summary[metric]['A0']
        events.append({'sex':event[0],'event_id':event[1],'metrics':summary})
    reliability={}
    for arm in ('A0','B1'):
        bins=[]
        for low,high in ((0,.2),(.2,.4),(.4,.6),(.6,.8),(.8,1)):
            chosen=[(targets[tuple(r['key'])]['q_postquota_'+arm],int(r['actual_started'])) for r in rows
                    if r['actual_started'] is not None and low<=targets[tuple(r['key'])]['q_postquota_'+arm]
                    and (targets[tuple(r['key'])]['q_postquota_'+arm]<high or high==1)]
            bins.append({'lower':low,'upper':high,'n':len(chosen),'predicted_mean':mean(q for q,y in chosen) if chosen else None,
                         'observed_started_rate':mean(y for q,y in chosen) if chosen else None})
        reliability[arm]=bins
    macro={}
    for metric in ('point_AE','point_SE','point_bias','q_Brier'):
        values=[event['metrics'][metric]['B1_minus_A0'] for event in events if event['metrics'][metric]['B1_minus_A0'] is not None]
        macro[metric]={'events':len(values),'unknown_events':len(events)-len(values),'B1_minus_A0':mean(values) if values else None}
    metric_tracks={}
    for label,track in (
        ('positive_selected_unallocated',[r for r in rows if targets[tuple(r['key'])]['national_selection_scope']=='positive_weekend' and not r['source_confirmed']]),
        ('known_event_masks',[r for r in rows if r['source_confirmed']])):
        track_events=[]
        for event in sorted({(r['key'][0],r['key'][2]) for r in track}):
            event_rows=[r for r in track if (r['key'][0],r['key'][2])==event]
            metrics={}
            for metric in ('point_AE','point_SE','point_bias','q_Brier'):
                paired=[r for r in event_rows if r['metrics']['A0'][metric] is not None]
                values={arm:mean(r['metrics'][arm][metric] for r in paired) if paired else None for arm in ('A0','B1')}
                metrics[metric]={**values,'paired_rows':len(paired),'unknown_rows':len(event_rows)-len(paired),
                                 'B1_minus_A0':values['B1']-values['A0'] if paired else None}
            track_events.append({'sex':event[0],'event_id':event[1],'metrics':metrics})
        start_known=[r for r in track if r['actual_started'] is not None]
        start_calibration={}
        for arm in ('A0','B1'):
            expected=sum(targets[tuple(r['key'])]['q_postquota_'+arm] for r in track)
            paired_expected=sum(targets[tuple(r['key'])]['q_postquota_'+arm] for r in start_known)
            observed=sum(int(r['actual_started']) for r in start_known)
            start_calibration[arm]={'expected_starts_all_rows':expected,'expected_starts_known_result_rows':paired_expected,
                                    'observed_starts_known_rows':observed,'known_rows':len(start_known),
                                    'unknown_rows':len(track)-len(start_known),'paired_expected_minus_observed':paired_expected-observed}
        track_macro={}
        for metric in ('point_AE','point_SE','point_bias','q_Brier'):
            paired_events=[e['metrics'][metric]['B1_minus_A0'] for e in track_events if e['metrics'][metric]['B1_minus_A0'] is not None]
            track_macro[metric]={'events':len(paired_events),'unknown_events':len(track_events)-len(paired_events),
                                 'B1_minus_A0':mean(paired_events) if paired_events else None}
        metric_tracks[label]={'rows':len(track),'known_start_rows':len(start_known),'unknown_start_rows':len(track)-len(start_known),
                             'known_point_rows':sum(r['actual_points'] is not None for r in track),
                             'source_mask_compliance':all(not r['source_confirmed'] or all(targets[tuple(r['key'])]['q_postquota_'+arm]==targets[tuple(r['key'])]['q_raw_'+arm] for arm in ('A0','B1')) for r in track),
                             'start_calibration':start_calibration,'event_macro_components':track_events,'weekend_event_macro_paired_delta':track_macro}
    return {'schema':SCHEMA,'phase':'athlete_point_evaluation','forecast_sha256':digest(frozen),'split':frozen['split'],
            'vintage_class':frozen['vintage_class'],'rows':rows,'event_macro_components':events,
            'q_reliability':reliability,'weekend_event_macro_paired_delta':macro,'metric_tracks':metric_tracks,
            'unknown_result_rows':sum(r['actual_points'] is None or r['actual_started'] is None for r in rows),
            'missing_result_rows':len(targets)-len(outcomes),'weekend_count':1,'meeting_block_uncertainty':None,
            'interpretation':'paired supplied-data diagnostic; no power/skill/adoption claim','fits':0,'draws':0,'public_output':False}


def main():
    p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='command',required=True)
    f=sub.add_parser('forecast');f.add_argument('--input',type=Path,required=True);f.add_argument('--sha256',required=True);f.add_argument('--output',type=Path,required=True)
    e=sub.add_parser('evaluate');e.add_argument('--forecast',type=Path,required=True);e.add_argument('--forecast-sha256',required=True);e.add_argument('--truth',type=Path,required=True);e.add_argument('--truth-sha256',required=True);e.add_argument('--output',type=Path,required=True)
    args=p.parse_args()
    try:
        if args.command=='forecast':value=forecast(read(args.input,args.sha256),args.sha256)
        else:value=evaluate(read(args.forecast,args.forecast_sha256),read(args.truth,args.truth_sha256))
        write_new(args.output,value);print(json.dumps({'status':'COMPLETE','output':str(args.output),'sha256':hashlib.sha256(Path(args.output).read_bytes()).hexdigest()}));return 0
    except (ValueError,TypeError,KeyError,OSError) as exc:
        failure={'schema':SCHEMA,'phase':'blocked_attempt','status':'BLOCKED','reason':str(exc),'fits':0,'draws':0,'public_output':False}
        if not args.output.exists():
            try:write_new(args.output,failure)
            except OSError:pass
        print(json.dumps(failure));return 2

if __name__=='__main__':raise SystemExit(main())
