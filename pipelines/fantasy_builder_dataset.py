"""Supplied, independently pinned per-event projection bundle -> builder v2.

Never calls a producer, estimates participation, fits, draws, matches identities,
or turns an unconditional/aggregate/classified-subset mean into a start mean.
"""
from copy import deepcopy
import csv
import hashlib
import json
import math
import io
from pathlib import Path

def require(ok,why):
    if not ok: raise ValueError(why)

def sha(path): return hashlib.sha256(Path(path).read_bytes()).hexdigest()
def finite(v): return type(v) in (int,float) and math.isfinite(v)
def empty(event_id,scope):
    return dict(event_id=event_id,applicability=scope,participation_state=None if scope!='applicable' else 'unknown',p_start=None,
        conditional_mean_points=None,unconditional_mean_points=None,
        uncertainty=dict(availability='unavailable',sd_points=None,interval=None,joint_ref=None))

def load_bundle(path,expected_sha256):
    """Normal caller provides an independently bound bundle pin, never self-pin."""
    path=Path(path);require(sha(path)==expected_sha256,'independent projection bundle pin differs')
    b=json.loads(path.read_text());require(b['schema_version']=='normal-weekend-builder-projections/v1','projection bundle version')
    require(b['units']=='legacy_surrogate','normal performance location is not official/game points')
    for pin in b['inputs'].values():
        rel=Path(pin['path']);require(not rel.is_absolute() and '..' not in rel.parts,'unsafe projection input path')
        p=path.parent/rel;require(p.is_file() and not p.is_symlink() and sha(p)==pin['sha256'],'projection input pin differs')
    require(set(['plan','phase','schedule','projections','producer','weekly_model'])<=set(b['inputs']),'closed producer/source input pins required')
    require(b['model']['source_sha256']==b['inputs']['weekly_model']['sha256'],'producer model source binding differs')
    plan=list(csv.DictReader(io.StringIO((path.parent/b['inputs']['plan']['path']).read_text())))
    from types import SimpleNamespace
    from pipelines.cross_country_weekend_race_export import load_authority, validate_modeled_schedule
    phase=load_authority(SimpleNamespace(logical_date=b['logical_date'],phase_authority=path.parent/b['inputs']['phase']['path'],phase_authority_sha256=b['inputs']['phase']['sha256']))
    validate_modeled_schedule(path.parent/b['inputs']['schedule']['path'],b['logical_date'],phase)
    require(phase['schema_version']=='nordicnumbers.xc-weekend-phase-plan/v1','accepted explicit phase plan required')
    require(b['logical_date']==phase['logical_date'],'phase logical date differs')
    events=[]
    for e in b['events']:
        candidates=[p for p in plan if p['sex']==e['eligible_sexes'][0] and p['final_native_id']==e['native_id']]
        require(len(e['eligible_sexes'])==1 and len(candidates)==1,'physical sex/race plan mapping')
        p=candidates[0]
        f=[f for f in phase['families'] if str(f['qualification_roster_native_id'])==p['source_race_id'] and f['race_date']==p['race_date'] and str(f['final_native_id'])==p['final_native_id'] and f['sex']==p['sex']]
        require(len(f)==1 and f[0]['model_compatible'] is True,'phase family unsupported/unbound')
        require(e['event_id']==f"CC:{p['sex']}:{p['race_date']}:{p['final_native_id']}" and e['race_index']==int(p['race_index']),'physical event key/index differs')
        require(f[0]['distance']==p['distance'] and f[0]['technique']==p['technique'],'phase route differs')
        label=('Sprint ' if p['distance']=='Sprint' else 'Distance ')+p['technique']
        require(e['format']==label,'phase format label differs')
        require(e['eligibility_authority_ref']==b['inputs']['phase']['sha256'] and e['eligibility_mapping_version']==phase['schema_version'],'event eligibility authority differs')
        events.append(e)
    require(len(events)==len(plan) and len({e['event_id'] for e in events})==len(events),'lost/duplicate plan events')
    rows=[]
    for r in csv.DictReader(io.StringIO((path.parent/b['inputs']['projections']['path']).read_text())):
        e=[e for e in events if e['eligible_sexes']==[r['sex']] and e['race_index']==int(r['race_index'])]
        require(len(e)==1,'projection race not in admitted plan')
        require(r['source_race_id']==next(p['source_race_id'] for p in plan if p['sex']==r['sex'] and int(p['race_index'])==int(r['race_index'])),'projection source native differs')
        require(r['final_native_id']==e[0]['native_id'] and r['units']=='legacy_surrogate' and r['mean_basis']=='CONDITIONAL_ON_START' and r['mean_definition']=='production_distribution_location_before_draw_clamp','producer units/conditioning/native differs')
        q=float(r['p_start']);mean=None if r['mean_points']=='' else float(r['mean_points'])
        require(finite(q) and 0<=q<=1 and (mean is None or (finite(mean) and mean>=0)),'invalid normal projection value')
        rows.append(dict(sex=r['sex'],canonical_athlete_id=r['canonical_athlete_id'],event_id=e[0]['event_id'],participation_state='estimated',p_start=q,
            conditional_mean_points=mean,unconditional_mean_points=None,uncertainty=empty('', 'unknown')['uncertainty']))
    return b,rows

def assemble(pool,bundle,rows):
    require(pool['schema_version']=='nordicnumbers.fantasy-builder-eligible-pool/v1','normal admitted pool required')
    require(bundle['prediction_input']==pool['prediction_source'],'projection/model workbook and runtime binding differs')
    require(bundle['units'] in {'legacy_surrogate','official_wc_points','fantasy_game_points'},'declared units')
    events=bundle['events'];event_index={e['event_id']:e for e in events};index={}
    for r in rows:
        key=(r['sex'],r['canonical_athlete_id'],r['event_id'])
        require(key not in index and r['event_id'] in event_index,'duplicate/extra producer event')
        require(r['sex'] in (event_index[r['event_id']]['eligible_sexes'] or []),'producer sex outside event')
        require(r.get('conditioning') not in {'CLASSIFIED_RESULT_SUBSET'},'classified-only mean is not a start mean')
        require(r['participation_state'] in {'unknown','estimated','confirmed_starter','confirmed_dns'},'participation state')
        q=r['p_start'];require(q is None or (finite(q) and 0<=q<=1),'source q')
        require((r['participation_state']!='unknown' or q is None) and (r['participation_state']!='estimated' or q is not None) and (r['participation_state']!='confirmed_starter' or q==1) and (r['participation_state']!='confirmed_dns' or q==0),'source state/q mismatch')
        for k in ['conditional_mean_points','unconditional_mean_points']:
            require(r[k] is None or (finite(r[k]) and r[k]>=0),'finite source mean')
        require(event_index[r['event_id']]['format'] in bundle['model']['supported_formats'] or (r['conditional_mean_points'] is None and r['unconditional_mean_points'] is None),'unsupported format cannot get means')
        index[key]=r
    actors=[]
    for a in pool['athletes']:
        out=deepcopy(a);out['projections']=[]
        for e in events:
            sexes=e['eligible_sexes'];scope='unknown' if sexes is None else ('applicable' if a['sex'] in sexes else 'not_applicable')
            projection=empty(e['event_id'],scope)
            if scope=='applicable' and a['identity_bridge']['state']=='verified':
                r=index.get((a['sex'],a['local_id'],e['event_id']))
                if r: projection.update({k:deepcopy(r[k]) for k in ['participation_state','p_start','conditional_mean_points','unconditional_mean_points','uncertainty']})
            out['projections'].append(projection)
        actors.append(out)
    payload = dict(schema_version='fantasy-team-builder/v2',fixture=bundle.get('fixture',False),dataset_id=bundle['dataset_id'],generated_at=bundle['generated_at'],units=bundle['units'],
        model=deepcopy(bundle['model']),rules=deepcopy(bundle['rules']),price_snapshot=deepcopy(bundle['price_snapshot']),
        pool=dict(completeness=pool['pool']['completeness'],eligible_priced_ids=deepcopy(pool['pool']['eligible_priced_ids']),authority_ref=pool['price_source']['sha256']),
        events=deepcopy(events),athletes=actors,joint_uncertainty=dict(availability='unavailable',scenario_set_id=None,producer_contract_version=None,scenario_body_sha256=None),
        source_pins=deepcopy(bundle['inputs']),display_resource_sha256=pool['display_resource_sha256'])
    return validate_dataset(payload)

def validate_dataset(p):
    """Strict common emitted shape; source acceptance stays upstream, not inferred."""
    from datetime import datetime
    import re
    def stamp(x):
        require(type(x) is str and datetime.fromisoformat(x.replace('Z','+00:00')).utcoffset() is not None,'timezone timestamp required')
    require(p['schema_version']=='fantasy-team-builder/v2','builder v2 required')
    require(type(p['dataset_id']) is str and p['dataset_id'],'dataset ID required');stamp(p['generated_at'])
    m=p['model'];require(type(m['version']) is str and m['version'] and re.fullmatch('[0-9a-f]{64}',m['source_sha256']) and type(m['supported_formats']) is list,'model provenance');stamp(m['forecast_asof'])
    rules=p['rules'];require(rules['version'] and rules['authority_ref'] and rules['season'],'rules authority');stamp(rules['selection_deadline_utc'])
    require(type(rules['budget_price_units']) is int and rules['budget_price_units']>=0,'budget units')
    for sex in ['M','L']:
        x=rules['roster_by_sex'][sex];require(type(x['max']) is int and x['max']>=0 and (x['exact'] is None or (type(x['exact']) is int and 0<=x['exact']<=x['max'])),'roster rule')
    require(p['price_snapshot']['authority_ref'] and p['price_snapshot']['version'],'price authority');stamp(p['price_snapshot']['asof'])
    ev={}
    for e in p['events']:
        require(e['event_id'] not in ev and type(e['event_id']) is str and e['event_id'],'unique physical event');ev[e['event_id']]=e
        sexes=e['eligible_sexes'];require(sexes is None or (type(sexes) is list and bool(sexes) and len(set(sexes))==len(sexes) and set(sexes)<=set(['M','L']) and e['eligibility_authority_ref'] and e['eligibility_mapping_version']),'event sex authority')
        require(e['startlist']['state'] in {'confirmed','partial','missing'} and e['startlist']['authority_ref'],'list authority');stamp(e['startlist']['asof'])
        if e['startlist']['refresh_after'] is not None:stamp(e['startlist']['refresh_after'])
    require(bool(ev),'events required')
    ids=[]
    for a in p['athletes']:
        require(type(a['game_id']) is str and a['game_id'] and a['game_id'] not in ids,'unique literal game ID');ids.append(a['game_id'])
        require(a['sex'] in {'M','L'} and type(a['price_units']) is int and a['price_units']>=0 and a['label'],'priced actor')
        require(a['identity_bridge']['state'] in {'verified','game_only','unresolved'},'admitted bridge')
        seen=set()
        for r in a['projections']:
            require(r['event_id'] in ev and r['event_id'] not in seen,'unique projection event');seen.add(r['event_id'])
            sexes=ev[r['event_id']]['eligible_sexes'];scope='unknown' if sexes is None else ('applicable' if a['sex'] in sexes else 'not_applicable')
            require(r['applicability']==scope,'applicability mismatch')
            if scope!='applicable':require(all(r[k] is None for k in ['participation_state','p_start','conditional_mean_points','unconditional_mean_points']),'outside-target means/q must remain null')
            else:
                require(r['participation_state'] in {'unknown','estimated','confirmed_dns','confirmed_starter'},'participation state')
                q=r['p_start'];require(q is None or finite(q) and 0<=q<=1,'q range')
                require(r['participation_state']!='unknown' or q is None,'unknown q null')
                require(r['participation_state']!='estimated' or q is not None,'estimated source q required')
                require(r['participation_state']!='confirmed_dns' or q==0,'DNS q0')
                require(r['participation_state']!='confirmed_starter' or q==1,'starter q1')
                for k in ['conditional_mean_points','unconditional_mean_points']:require(r[k] is None or finite(r[k]) and r[k]>=0,'finite nonnegative mean')
            require(r['uncertainty']==empty('', 'unknown')['uncertainty'],'no unsupported joint/marginal risk')
        require(seen==set(ev),'each priced actor every event')
    require(p['pool']['completeness']=='complete_eligible_priced' and len(set(p['pool']['eligible_priced_ids']))==len(ids) and set(ids)==set(p['pool']['eligible_priced_ids']),'complete pool equality')
    require(p['joint_uncertainty']==dict(availability='unavailable',scenario_set_id=None,producer_contract_version=None,scenario_body_sha256=None),'joint risk unavailable')
    return p

def assemble_supplied(pool,bundle,producer):
    """Consume exact B6 extract_supplied output; no bridge/conditioning inference."""
    require(producer['schema_version']=='b6-event-projections/v1','start-conditioned event projection API required; classified diagnostics are separate')
    require(producer['units']==bundle['units'] and producer['model']==bundle['model'] and producer['rules']==bundle['rules'],'projection producer model/units/rules differ')
    require(producer['source_pins']==bundle['producer_source_pins'],'supplied producer source binding differs')
    return assemble(pool,bundle,producer['rows'])
