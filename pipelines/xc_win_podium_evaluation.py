"""Cheap offline Win/Podium losses for frozen chronological XC backtests.

No model, rating rebuild, history acquisition or publication. The existing
Testing Zone archive v1 remains unchanged: this is a functional scoring adapter,
not an approval system or a second model-execution framework.
"""
from __future__ import annotations
import argparse
from collections import defaultdict
from datetime import date
import hashlib
import json
import math
from pathlib import Path
from statistics import mean

from pipelines.testing_zone_schema import obj, pin, number, integer, require
from pipelines.testing_zone import rejected_input_sha
from pipelines.race_picks_market_report import archived_probability

SCHEMA = 'nordicnumbers.xc-win-podium-backtest-score/v1'
TARGETS = {'win': 1, 'podium': 3}
MAX_ROWS = 4096


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode()).hexdigest()


def identifier(value):
    import re
    require(type(value) is str and re.fullmatch(r'[A-Za-z0-9:_-]{1,100}', value) is not None, 'invalid identifier')


def optional_pin(value):
    if value is not None: pin(value)


def loss(p, y):
    """No probability clipping: an impossible observed label has infinite log loss."""
    number(p, 1); require(type(y) is int and y in (0,1), 'binary label required')
    impossible = (p == 0 and y == 1) or (p == 1 and y == 0)
    return (p-y)**2, None if impossible else -math.log(p) if y else -math.log1p(-p), impossible


def scores(rows):
    # All rows share the same target known mask; uniform denominator stays
    # the original N, never the size of this known-only array.
    if not rows: return None
    losses = [loss(p,y) for p,y in rows]
    bins=[]
    for i in range(10):
        chosen=[(p,y) for p,y in rows if min(int(p*10),9)==i]
        bins.append({'lower':i/10,'upper':(i+1)/10,'n':len(chosen),
                     'mean_probability':mean(p for p,y in chosen) if chosen else None,
                     'observed_frequency':mean(y for p,y in chosen) if chosen else None})
    infinities=sum(v[2] for v in losses)
    return {'brier':mean(v[0] for v in losses),
            'log_loss':None if infinities else mean(v[1] for v in losses),
            'log_loss_state':'positive_infinity' if infinities else 'finite',
            'infinite_log_rows':infinities,'calibration':bins}


def validate(attempt):
    obj(attempt, {'backtest_id','original_forecast_id','attempt_id','version_ordinal','track','event','field_policy',
        'provenance','prefix','probability_unit','positive_set_complete','truth_quality','forecasts','outcomes'})
    for key in ('backtest_id','attempt_id'):identifier(attempt[key])
    integer(attempt['version_ordinal'],10000)
    require(attempt['track'] in ('current_model_reconstructed','original_forecast_auxiliary','synthetic_functional'), 'invalid track')
    if attempt['track']=='original_forecast_auxiliary': identifier(attempt['original_forecast_id'])
    else: require(attempt['original_forecast_id'] is None, 'backtest is not an original published forecast')
    event=attempt['event'];obj(event,{'native_id','date','season','sex','format','stage','competition','weekend_id'})
    require(type(event['native_id']) is str and 1<=len(event['native_id'])<=20 and event['native_id'].isdigit(), 'native event ID required')
    require(type(event['date']) is str, 'canonical date required')
    d=date.fromisoformat(event['date']);require(event['date']==d.isoformat(),'canonical date required')
    require('2021-12-08'<=d.isoformat()<='2026-12-08','outside registered date bounds')
    integer(event['season'],3000);require(event['season']==d.year+(d.month>=7),'season must be ending year')
    require(event['sex'] in ('M','L') and event['format'] in ('sprint','interval','mass_start','unknown'), 'unsupported cohort')
    require(event['stage'] in ('final','qualification','unknown'),'invalid stage')
    require(event['competition'] in ('individual_WC','team','relay','championship','tour','unknown'),'invalid competition')
    identifier(event['weekend_id'])
    policy=attempt['field_policy'];obj(policy,{'kind','field_sha256'})
    require(policy['kind'] in ('official_entry_field','finisher_conditional'),'field policy must be frozen')
    pin(policy['field_sha256'])
    obj(attempt['provenance'],{'model_revision','model_source_sha256','config_sha256','prefix_sha256','rating_sha256','fit_receipt_sha256',
        'prediction_sha256','truth_sha256','identity_binding_sha256','study_plan_sha256'})
    revision=attempt['provenance']['model_revision']
    require(type(revision) is str and len(revision)==40 and all(c in '0123456789abcdef' for c in revision),'code revision required')
    for key,value in attempt['provenance'].items():
        if key!='model_revision':optional_pin(value)
    prefix=attempt['prefix'];obj(prefix,{'rule','max_date','rating_policy','rating_method','feature_scope','fit_scope','parameter_policy'})
    require(prefix['rule']=='dates_strictly_before_D' and date.fromisoformat(prefix['max_date'])<d,'current/future labels in input prefix')
    require(prefix['rating_policy']=='D_prefix_rebuilt' and prefix['feature_scope']==prefix['fit_scope']=='prefix_only', 'ratings/features/fits must use D prefix')
    require(prefix['rating_method'] in ('legacy_batch_K_on_D_prefix','strict_online_K_checkpoint'),'declared rating rebuild method required')
    require(prefix['parameter_policy']=='fixed_entire_study','parameters must be frozen for entire study')
    require(attempt['probability_unit'] in ('fraction','percent'),'explicit probability unit required')
    obj(attempt['positive_set_complete'],TARGETS)
    require(all(type(x) is bool for x in attempt['positive_set_complete'].values()),'positive completeness required')
    require(attempt['truth_quality'] in ('accepted_provisional','official_full_status'),'truth vintage required')
    forecasts=attempt['forecasts'];truth=attempt['outcomes']
    require(type(forecasts) is list and len(forecasts)<=MAX_ROWS and type(truth) is list and len(truth)<=MAX_ROWS,'bounded rows required')
    seen=set()
    for row in forecasts:
        obj(row,{'id','win','podium'});identifier(row['id']);require(row['id'] not in seen,'duplicate forecast identity');seen.add(row['id'])
        for target in TARGETS:
            if row[target] is not None:
                if attempt['probability_unit']=='percent':archived_probability('Win' if target=='win' else 'Podium',row[target])
                else:number(row[target],1)
    require(policy['field_sha256']==digest([r['id'] for r in forecasts]),'ordered field changed')
    seen=set()
    for row in truth:
        obj(row,{'id','source_event_id','source_stage','status','place','final_negative_binding_sha256'})
        identifier(row['id']);require(row['id'] not in seen,'duplicate truth identity');seen.add(row['id'])
        require(type(row['source_event_id']) is str and 1<=len(row['source_event_id'])<=20 and row['source_event_id'].isdigit(),'native truth event required')
        require(row['source_stage'] in ('final','qualification','unknown'),'unknown source stage type')
        require(row['status'] in ('CLASSIFIED','DNF','DNQ','DNS','DSQ','UNKNOWN'),'explicit status required')
        optional_pin(row['final_negative_binding_sha256'])
        if row['status']=='CLASSIFIED':
            integer(row['place'],MAX_ROWS);require(row['place']>0,'positive classified placing required')
        else: require(row['place'] is None,'terminal/unknown status cannot invent place')
        if row['source_stage']==event['stage'] and row['source_stage']!='unknown':
            require(row['source_event_id']==event['native_id'],'truth belongs to different native event')
    return attempt


def label(row, event, target, allow_provisional=False):
    if row is None or row['status']=='UNKNOWN':return None
    same=row['source_event_id']==event['native_id'] and row['source_stage']==event['stage']!='unknown'
    if allow_provisional and row['status']=='CLASSIFIED' and row['source_stage']=='unknown' and row['source_event_id']==event['native_id']:
        return int(row['place']<=TARGETS[target])
    if same:
        if row['status']=='CLASSIFIED':return int(row['place']<=TARGETS[target])
        if row['status'] in ('DNF','DNQ','DNS','DSQ'):return 0
    # A confirmed qualification DNQ can prove final-race nonqualification only
    # through an explicit bound Q->Final relation. Never assume raceid+1.
    if event['stage']=='final' and row['source_stage']=='qualification' and row['status']=='DNQ' and row['final_negative_binding_sha256']:
        return 0
    return None


def evaluate(attempt):
    """Pure scoring of supplied frozen rows; no model execution or data loading."""
    validate(attempt);event=attempt['event'];n=len(attempt['forecasts']);truth={r['id']:r for r in attempt['outcomes']}
    fractions={r['id']:{t:(archived_probability('Win' if t=='win' else 'Podium',r[t])
        if attempt['probability_unit']=='percent' else r[t]) for t in TARGETS} for r in attempt['forecasts']}
    provisional = (attempt['field_policy']['kind']=='finisher_conditional' and
        event['format'] in ('interval','mass_start') and event['stage'] in ('final','unknown') and
        attempt['truth_quality']=='accepted_provisional')
    target_label=lambda row,target:label(row,event,target,allow_provisional=provisional)
    reasons=[]
    if event['competition']!='individual_WC':reasons.append('outside_individual_WC_scope')
    if event['stage']!='final':reasons.append('not_a_bound_final_stage')
    if event['format']=='unknown':reasons.append('format_unresolved')
    if attempt['version_ordinal']!=0:reasons.append('later_version_diagnostic_only')
    if attempt['track']=='original_forecast_auxiliary':reasons.append('original_timing_not_certified_by_this_backtest_adapter')
    if any(value is None for value in attempt['provenance'].values()):reasons.append('incomplete_bound_provenance')
    if attempt['field_policy']['kind']=='finisher_conditional':reasons.append('finisher_conditional_not_full_entry_performance')
    favorite=None
    if fractions and all(p['win'] is not None for p in fractions.values()):
        favorite=min(fractions,key=lambda key:(-fractions[key]['win'],key))
    results={}
    for target,k in TARGETS.items():
        rows=[(p[target],target_label(truth.get(key),target)) for key,p in fractions.items()]
        paired=[(p,y) for p,y in rows if p is not None and y is not None]
        positives=[r for r in truth.values() if target_label(r,target)==1]
        positive_ids={r['id'] for r in positives}
        positive_places={r['place'] for r in positives}
        local=list(reasons)
        if not attempt['positive_set_complete'][target] or len(positives)!=k or positive_places!=set(range(1,k+1)):
            local.append('ties_or_incomplete_positive_set')
        if not positive_ids<=set(fractions):local.append('winner_or_podium_omitted_from_original_field')
        if len(paired)!=n or n<k:local.append('incomplete_forecast_or_outcome_field')
        unforecast=set(truth)-set(fractions)
        if unforecast:local.append('unforecast_truth_entrants')
        # Unknown stage/unsupported competition must not acquire numeric final
        # labels through incidental integer ranks. Keep attempt, NULL results.
        in_scope=event['competition']=='individual_WC' and (event['stage']=='final' or provisional) and event['format']!='unknown'
        diagnostic=scores(paired) if in_scope else None
        uniform=scores([(k/n,y) for p,y in paired]) if in_scope and n>=k else None
        winner_probs=[{'id':r['id'],'probability':fractions.get(r['id'],{}).get(target)} for r in positives]
        results[target]={'status':'completed' if diagnostic else 'unavailable','primary_full_entry_eligible':not local,
            'primary_exclusions':local,'diagnostic':diagnostic,'uniform_original_N':uniform,
            'coverage':{'original_N':n,'paired_known':len(paired),'unknown_or_unpredicted':n-len(paired),
                        'truth_positive_count':len(positives),'omitted_positives':len(positive_ids-set(fractions)),
                        'unforecast_truth_rows':len(unforecast)},
            'favorite':None if favorite is None else {'id':favorite,'probability':fractions[favorite][target],
                'outcome':target_label(truth.get(favorite),target),
                'tied_win_favorites':sum(p['win']==fractions[favorite]['win'] for p in fractions.values())},
            'actual_positive_probabilities':winner_probs,
            'positive_set_complete':attempt['positive_set_complete'][target],
            'actual_positive_mean_probability':mean(r['probability'] for r in winner_probs) if attempt['positive_set_complete'][target] and len(winner_probs)==k and positive_places==set(range(1,k+1)) and all(r['probability'] is not None for r in winner_probs) else None}
    return {'schema_version':SCHEMA,'backtest_id':attempt['backtest_id'],'original_forecast_id':attempt['original_forecast_id'],
        'attempt_id':attempt['attempt_id'],'version_ordinal':attempt['version_ordinal'],'track':attempt['track'],
        'status':'completed','event':event.copy(),'field_policy':attempt['field_policy'].copy(),
        'truth_quality':attempt['truth_quality'],'input_sha256':digest(attempt),'provenance':attempt['provenance'].copy(),
        'results':results,'adoption_eligible':False}


def evaluate_all(attempts):
    require(type(attempts) is list and len(attempts)<=4096,'bounded attempted event list required')
    reports=[];seen=set();event_versions=set();studies={};event_bindings={}
    for ordinal, attempt in enumerate(attempts):
        try:
            report=evaluate(attempt)
            require(report['attempt_id'] not in seen,'duplicate attempt id')
            study=(report['backtest_id'],report['track'])
            fixed=tuple(report['provenance'][key] for key in ('model_revision','model_source_sha256','config_sha256','study_plan_sha256'))+(attempt['prefix']['rating_method'],)
            require(study not in studies or studies[study]==fixed,'fixed study source/config changed')
            e=report['event'];native_key=study+(e['native_id'],)
            require(native_key not in event_bindings or event_bindings[native_key]==e,'native event metadata differs')
            version=native_key+(report['version_ordinal'],)
            require(version not in event_versions,'duplicate event version')
            studies[study]=fixed;event_bindings[native_key]=dict(e);event_versions.add(version);seen.add(report['attempt_id'])
        except (ValueError,TypeError,KeyError,ArithmeticError):
            report={'schema_version':SCHEMA,'status':'failed','reason':'input_or_scope_validation_failed',
                    'input_sha256':rejected_input_sha(attempt),'attempt_id':'rejected-'+str(ordinal)+'-'+rejected_input_sha(attempt)[:20],'results':None,'adoption_eligible':False}
        reports.append(report)
    return {'schema_version':SCHEMA,'attempted_events':len(reports),'attempts':reports,
            'summaries':summarize(reports),'uncertainty':{'status':'not_estimated','unit':'weekend blocks nested within season',
                'plan':'predeclare weekend block bootstrap/season sensitivity after pilot; athletes are not independent replicates'},
            'adoption_eligible':False}


def summarize(reports):
    groups=defaultdict(list)
    for report in reports:
        if report['status']!='completed':continue
        e=report['event']
        for target, result in report['results'].items():
            for role in ('diagnostic','primary_full_entry'):
                if result['diagnostic'] is None or role=='primary_full_entry' and not result['primary_full_entry_eligible']:continue
                key=(report['backtest_id'],report['track'],report['field_policy']['kind'],e['season'],e['sex'],e['format'],target,role,report['truth_quality'],e['stage'])
                groups[key].append((report,result))
    output=[]
    for key, pairs in sorted(groups.items()):
        metrics=[r['diagnostic'] for report,r in pairs];uniform=[r['uniform_original_N'] for report,r in pairs]
        favorites=[r['favorite'] for report,r in pairs if r['favorite'] and r['favorite']['probability'] is not None and r['favorite']['outcome'] is not None]
        bins=[]
        for i in range(10):
            chosen=[(m['calibration'][i],r['coverage']['paired_known']) for (report,r),m in zip(pairs,metrics)]
            mass=sum(b['n']/n for b,n in chosen)
            bins.append({'lower':i/10,'upper':(i+1)/10,'n':sum(b['n'] for b,n in chosen),'event_weight':mass/len(pairs),
                'mean_probability':sum(b['mean_probability']*b['n']/n for b,n in chosen if b['n'])/mass if mass else None,
                'observed_frequency':sum(b['observed_frequency']*b['n']/n for b,n in chosen if b['n'])/mass if mass else None})
        output.append({'backtest_id':key[0],'track':key[1],'field_policy':key[2],'season':key[3],'sex':key[4],'format':key[5],'target':key[6],'role':key[7],'truth_quality':key[8],'stage':key[9],
            'events':len(pairs),'weekend_blocks':len({p['event']['weekend_id'] for p,r in pairs}),
            'entrant_mean_then_equal_event_brier':mean(m['brier'] for m in metrics),
            'uniform_original_N_brier':mean(m['brier'] for m in uniform) if all(m is not None for m in uniform) else None,
            'log_loss':None if any(m['log_loss_state']!='finite' for m in metrics) else mean(m['log_loss'] for m in metrics),
            'log_loss_state':'positive_infinity' if any(m['log_loss_state']=='positive_infinity' for m in metrics) else 'finite',
            'infinite_log_rows':sum(m['infinite_log_rows'] for m in metrics),
            'paired_known_rows':sum(r['coverage']['paired_known'] for report,r in pairs),
            'unknown_or_unpredicted_rows':sum(r['coverage']['unknown_or_unpredicted'] for report,r in pairs),
            'calibration':bins,'favorite_events':len(favorites),'favorite_unknown_events':len(pairs)-len(favorites),
            'favorite_observed_frequency':mean(f['outcome'] for f in favorites) if favorites else None,
            'favorite_mean_probability':mean(f['probability'] for f in favorites) if favorites else None,
            'favorite_overconfidence':mean(f['probability']-f['outcome'] for f in favorites) if favorites else None})
    return output


def main(argv=None):
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--input',required=True,type=Path);parser.add_argument('--sha256',required=True)
    parser.add_argument('--output',required=True,type=Path);args=parser.parse_args(argv)
    pin(args.sha256)
    with args.input.open('rb') as handle:raw=handle.read(16*1024*1024+1)
    require(len(raw)<=16*1024*1024 and hashlib.sha256(raw).hexdigest()==args.sha256,'pinned bounded input required')
    def unique(items):
        out={}
        for key,value in items:require(key not in out,'duplicate JSON key');out[key]=value
        return out
    doc=json.loads(raw,object_pairs_hook=unique,parse_constant=lambda _:require(False,'nonfinite JSON'))
    result=evaluate_all(doc)
    with args.output.open('x') as handle:json.dump(result,handle,indent=2,allow_nan=False);handle.write('\n')
    return 1 if any(r['status']=='failed' for r in result['attempts']) else 0


if __name__=='__main__':raise SystemExit(main())
