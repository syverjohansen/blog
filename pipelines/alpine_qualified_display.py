"""Pure qualified Alpine display projection; no production validator is registered.

A registered, reviewed engine must validate original external cohort authority and
an independently pinned accepted activation receipt. Hashes alone grant neither.
No CLI, output writer, workflow integration, ratings math or source-only fallback.
"""
from dataclasses import dataclass
import hashlib
import json
import math
from pathlib import Path
from typing import Callable

from pipelines.alpine_race_observations import GROUPS

BUNDLE_SCHEMA = 'nordicnumbers.alpine-declared-cohort-bundle/v1'
DISPLAY_SCHEMA = 'nordicnumbers.alpine-qualified-display/v1'
STREAMS = ('Elo','Downhill_Elo','Super G_Elo','Giant Slalom_Elo','Slalom_Elo','Combined_Elo','Tech_Elo','Speed_Elo')
EVENT = ('event_id','source_namespace','source_event_id','stage','sex','date','season','race','discipline')

@dataclass(frozen=True)
class EngineBoundary:
    """Source-pinned validators supplied only by a future reviewed registration.

    validate_bundle is the corrected engine saved validator with independently
    supplied cohort_inputs. validate_activation must use the engine's accepted
    authority format and external pin; no such production format is added here.
    """
    source_code_sha256: str
    validate_bundle: Callable
    validate_activation: Callable

# Intentionally empty. PR194 final corrected fingerprint and activation interface
# are unadopted. Caller input cannot register code or select a module/path to run.
REGISTERED_ENGINES: dict[str, EngineBoundary] = {}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def canonical(value):
    return json.dumps(value,sort_keys=True,separators=(',',':'),ensure_ascii=False,allow_nan=False).encode()


def _pairs(pairs):
    result={}
    for key,value in pairs:
        require(key not in result,'Duplicate JSON key')
        result[key]=value
    return result


def parse(raw):
    return json.loads(raw,object_pairs_hook=_pairs,parse_constant=lambda s:require(False,'Nonfinite JSON'))


def sha(value):
    require(isinstance(value,str) and len(value)==64 and all(c in '0123456789abcdef' for c in value),'Invalid hash pin')
    return value


def identifier(value):
    require(type(value) in (int,str) and str(value).isascii() and str(value).isdigit() and int(value)>0,'Missing approved identity')
    return str(value)


def stamp(row, field):
    require(row[field]==digest(canonical({k:v for k,v in row.items() if k!=field})),'Invalid '+field)


def ratings(value):
    require(isinstance(value,dict) and set(value)==set(STREAMS),'Incomplete rating vector')
    require(all(type(v) in (int,float) and math.isfinite(v) for v in value.values()),'Nonfinite rating vector')
    return dict(value)


def file_rows(root, ref):
    require(set(ref)=={'path','sha256','rows'},'Unexpected bundle file descriptor')
    relative=Path(ref['path'])
    require(not relative.is_absolute() and relative.parts and all(p not in ('.','..') for p in relative.parts),'Unsafe bundle member')
    path=root/relative
    require(not path.is_symlink() and path.resolve().is_relative_to(root.resolve()),'Bundle member escapes root')
    raw=path.read_bytes();require(digest(raw)==sha(ref['sha256']),'Bundle member hash mismatch')
    rows=[parse(line) for line in raw.splitlines() if line.strip()]
    require(type(ref['rows']) is int and len(rows)==ref['rows'],'Bundle row count mismatch')
    return rows


def key(row):
    require(row['sex'] in ('M','L'),'Invalid sex')
    return row['event_id'],row['sex'],identifier(row['canonical_athlete_id'])


def unique(rows):
    indexed={}
    for row in rows:
        k=key(row);require(k not in indexed,'Duplicate event/athlete record');indexed[k]=row
    return indexed


def same_event(row,event):
    require(all(row[k]==event[k] for k in EVENT),'Event attribution mismatch')


def _project(manifest, docs, manifest_sha, activation_sha):
    """Private pure seam after BOTH independent validators; no authority inferred."""
    registry=docs['event_registry'];observations=docs['observations']
    transitions=unique(docs['rating_transitions']);performance=unique(docs['classified_performance'])
    obs=unique([r for r in observations if r['canonical_athlete_id'] is not None])
    require(len(registry)==manifest['expected']['events'],'Event registry count mismatch')
    events={};routes=set()
    for e in registry:
        require(e['source_namespace']=='FIS:AL' and e['stage']=='final','Unexpected native stage')
        require(e['event_id']==f"FIS:AL:race:{identifier(e['source_event_id'])}:final:{e['sex']}",'Native event mismatch')
        require(e['season']==manifest['cohort_season'],'Wrong cohort season')
        route=(e['sex'],e['season'],e['race'])
        require(e['event_id'] not in events and route not in routes,'Ambiguous native/local route')
        events[e['event_id']]=e;routes.add(route)
    require(all(r['event_id'] in events for r in observations),'Observation outside event registry')
    eligible={key(r) for r in observations if r['elo_eligible']}
    classified={key(r) for r in observations if r['placing_points_eligible']}
    require(set(transitions)==eligible,'Eligible field/transition set mismatch')
    require(set(performance)==classified,'Classified field/performance set mismatch')
    require(len(observations)==manifest['expected']['observations'] and len(eligible)==manifest['expected']['rating_eligible'] and len(classified)==manifest['expected']['classified_performance'],'Expected field counts mismatch')
    public_events=[];athletes={};last_states={};native=set();native_codes=set()
    for event in registry:
        event_rows=[r for r in observations if r['event_id']==event['event_id']]
        require(event_rows,'Empty event observations')
        rowset_sha=digest(canonical(event_rows));display=[];counts={}
        for r in event_rows:
            same_event(r,event);stamp(r,'observation_sha256')
            native_key=(r['event_id'],r['sex'],identifier(r['fis_competitor_id']))
            require(native_key not in native,'Duplicate native participant');native.add(native_key)
            code_key=(r['event_id'],r['sex'],identifier(r['fis_code']))
            require(code_key not in native_codes,'Duplicate native FIS code');native_codes.add(code_key)
            require(r['identity_map_sha256']==manifest['identity_map_sha256'],'Observation identity authority mismatch')
            require(r['source_sha256']==event['source_sha256'] and r['parser_sha256']==event['parser_sha256'],'Observation native source mismatch')
            status=r['result_status'];require(status in GROUPS,'Unknown status')
            require(type(r['elo_eligible']) is bool and r['elo_eligible']==(status!='DNS1'),'Invalid rating eligibility')
            require(type(r['placing_points_eligible']) is bool and r['placing_points_eligible']==(status=='FINISHED'),'Invalid performance eligibility')
            require((type(r['official_place']) is int and r['official_place']>0) if status=='FINISHED' else r['official_place'] is None,'Invented or missing official finish place')
            require(r['elo_group']==GROUPS[status],'Invalid source order group')
            counts[status]=counts.get(status,0)+1
            if status=='DNS1':
                require(r['elo_order'] is None,'DNS1 rating order');continue
            require(type(r['elo_order']) is int and r['elo_order']>0,'Missing rating order')
            k=key(r)
            t=transitions[k];same_event(t,event);stamp(t,'transition_sha256');stamp(t['post_state'],'state_sha256')
            require(all(t[x]==r[x] for x in ('fis_competitor_id','fis_code','result_status','elo_order','elo_group')),'Transition native/status mismatch')
            require(t['elo_eligible'] is True and t['observation_sha256']==r['observation_sha256'] and t['input_rowset_sha256']==rowset_sha,'Transition observation field mismatch')
            for field in ('identity_map_sha256','checkpoint_sha256','K_receipt_sha256'):
                require(t[field]==manifest[field],'Transition authority mismatch')
            require(t['code_sha256']==manifest['source_code_sha256'],'Transition code mismatch')
            pre=ratings(t['pre_ratings']);post=ratings(t['post_ratings']);state=t['post_state']
            require(t['post_state_sha256']==state['state_sha256'] and state['ratings']==post,'Post-state rating mismatch')
            require(identifier(state['canonical_athlete_id'])==k[2] and state['sex']==k[1],'Post-state identity mismatch')
            same_event(state['last_event'],event)
            actor=(k[1],k[2]);prior=last_states.get(actor)
            if prior:
                require(t['predecessor_state_sha256']==prior['state_sha256'] and pre==prior['ratings'] and event['date']>prior['last_event']['date'],'Broken display state chain')
            # Original checkpoint and all eight-stream numeric/K validation are
            # the mandatory corrected saved-validator's job, never recomputed.
            last_states[actor]=state
            row={name:r[name] for name in ('event_id','sex','fis_competitor_id','fis_code','name','nation','official_place','result_status','run1_status','run2_status','run1_time','run2_time','total_time','elo_order','elo_group','source_sha256','parser_sha256')}
            change = post['Elo'] - pre['Elo']
            require(math.isfinite(change), 'Nonfinite displayed rating change')
            row.update(skier=r['name'],id=int(k[2]),canonical_athlete_id=k[2],place=r['official_place'],previous_elo=pre['Elo'],new_elo=post['Elo'],change=change,pre_ratings=pre,post_ratings=post,rating_status='qualified_bundle',rating_receipt_sha256=t['transition_sha256'],bundle_manifest_sha256=manifest_sha)
            display.append(row)
            a=athletes.setdefault(actor,{'sex':k[1],'canonical_athlete_id':k[2],'rating_history':[],'official_results':[]})
            a['rating_history'].append(dict(row))
            if r['placing_points_eligible']:
                p=performance[k];same_event(p,event)
                require(p['official_place']==r['official_place'] and p['placing_points_eligible'] is True and p['observation_sha256']==r['observation_sha256'] and p['rating_transition_sha256']==t['transition_sha256'],'Classified performance join mismatch')
                require(p['pre_ratings']==pre and p['post_ratings']==post,'Performance ratings mismatch')
                legacy=p['legacy_row']
                require(str(legacy['Place'])==str(r['official_place']) and identifier(legacy['ID'])==k[2] and legacy['Sex']==k[1],'Performance source identity/place mismatch')
                # Do not publish legacy_row (can include private history fields),
                # invent points, or merge terminal starts into official results.
                a['official_results'].append({field:row[field] for field in ('event_id','sex','canonical_athlete_id','fis_competitor_id','fis_code','name','nation','official_place','result_status','rating_receipt_sha256')})
        display.sort(key=lambda r:(r['elo_order'],int(r['fis_competitor_id'])))
        public_events.append({'event':{f:event[f] for f in EVENT},'observation_count':len(event_rows),'public_count':len(display),'status_counts':counts,'rows':display})
    states={}
    for state in docs['latest_rating_state']:
        actor=(state['sex'],identifier(state['canonical_athlete_id']));require(actor not in states,'Duplicate latest state');stamp(state,'state_sha256');ratings(state['ratings']);states[actor]=state
    for actor,a in athletes.items():
        require(actor in states and states[actor]==last_states[actor],'Latest state differs from final transition')
        a['current_ratings']=dict(states[actor]['ratings']);a['state_sha256']=states[actor]['state_sha256']
    return {'schema_version':DISPLAY_SCHEMA,'bundle_manifest_sha256':manifest_sha,'activation_receipt_sha256':activation_sha,'cohort_authority_sha256':manifest['cohort_authority_sha256'],'cohort_season':manifest['cohort_season'],'events':public_events,'athletes':[athletes[k] for k in sorted(athletes)],'publication_performed':False}


def load_qualified_bundle(root: Path, expected_manifest_sha256: str, *, engine_id: str,
                          cohort_inputs: dict, activation_receipt: Path,
                          expected_activation_sha256: str):
    """Return a pure display candidate only after registered validators succeed.

    Engine IDs are source registrations, never caller-provided code paths. With
    no production registration this always fails before reading bundle members.
    """
    boundary=REGISTERED_ENGINES.get(engine_id)
    require(boundary is not None,'Qualified display runtime disabled: no reviewed engine/activation registration')
    root=Path(root);raw=(root/'manifest.json').read_bytes()
    require(digest(raw)==sha(expected_manifest_sha256),'Bundle manifest pin mismatch')
    selected=parse(raw)
    require(selected['schema_version']==BUNDLE_SCHEMA and selected['source_code_sha256']==sha(boundary.source_code_sha256),'Unregistered bundle schema/runtime')
    require(cohort_inputs,'Independent external cohort inputs required')
    receipt=Path(activation_receipt).read_bytes()
    require(digest(receipt)==sha(expected_activation_sha256),'Activation receipt pin mismatch')
    validated=boundary.validate_bundle(root,expected_manifest_sha256,cohort_inputs=cohort_inputs)
    require(validated==selected,'Saved validator consumed a different manifest')
    # No receipt schema is invented here. Only a reviewed engine registration
    # may interpret the actual accepted authority and match exact native scope.
    require(boundary.validate_activation(root,validated,cohort_inputs,receipt,expected_activation_sha256) is True,'No accepted activation for this exact bundle/scope')
    docs={name:file_rows(root,selected['files'][name]) for name in ('event_registry','observations','rating_transitions','classified_performance','latest_rating_state')}
    require((root/'manifest.json').read_bytes()==raw and Path(activation_receipt).read_bytes()==receipt,'Consumed authority changed')
    return _project(selected,docs,expected_manifest_sha256,expected_activation_sha256)
