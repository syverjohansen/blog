"""Supported-nine selection and dated display transport. Default admission is closed.

No source-only observation enrichment, rating calculation or current-state install.
The existing approval/engine registries remain the only registries.
"""
from pathlib import Path
import hashlib
import json
import math
import subprocess

from pipelines import alpine_qualified_display as d
from pipelines import alpine_qualified_selection as selection
from pipelines import alpine_nine_qualified as nine

SCHEMA = 'nordicnumbers.alpine-supported-nine-selection/v1'
TRANSPORT = 'nordicnumbers.alpine-qualified-snapshot-transport/v1'
AS_OF = '2026-11-29'
ROOT = 'elo/python/alpine/polars/qualified_display'
# A future separately reviewed source change must pin an issued receipt here AND
# admit that same SHA in the EXISTING selection.APPROVED_SELECTION_SHA256.
ACTIVE_SELECTION_SHA256 = '490c4a0f9483a0c42a7ed26ac061efdc9b6a1bb4f1f855115b7b8d1db35b56e0'
ENGINE_ID = 'alpine-supported-nine-2027'
COUNTS = (9,626,237,273)
ROW_FIELDS = set('event_id sex fis_competitor_id fis_code name nation official_place result_status run1_status run2_status run1_time run2_time total_time elo_order elo_group source_sha256 parser_sha256 skier id canonical_athlete_id place previous_elo new_elo change pre_ratings post_ratings rating_status rating_receipt_sha256 bundle_manifest_sha256'.split())
OFFICIAL_FIELDS = set('event_id sex canonical_athlete_id fis_competitor_id fis_code name nation official_place result_status rating_receipt_sha256'.split())
NOTICE = ('Corrected nine-event snapshot through 29 November 2026. Earlier history '
          'is conditional; later legacy history and current ratings have not been '
          'rebuilt from this snapshot. These series are shown separately.')
BINDINGS = {'bundle_manifest_sha256':'61ca88363c427330f1b2165eba0098e2e08db7cee37ad0cf17f6a668517e76b7',
 'original_plan_sha256':'ae2f5e017c2a6240bc2a0c0082737f851ea98fcd934d3d7bd0575d62de297216',
 'engine_runtime_sha256':nine.ENGINE_RUNTIME,'engine_file_sha256':nine.ENGINE_FILE,
 'wrapper_file_sha256':'c3acc55302a9fd0a929e06f2a6f45d75ec1e106a2d3298a614f90f4d95408cd9',
 'consumer_file_sha256':nine.DISPLAY_FILE,
 'original_proof_manifest_sha256':'8432bd2148f75441c1ad49fc0e3be69944957aca605fadafa36149604bd2ff20',
 'arithmetic_review_manifest_sha256':'2e79768afed7b631124e3d9d29954ab6a0d4297d55d6d24f7191d726395f1557',
 'identity_map_sha256':nine.SUPPORTED['identity_map_sha256'],
 'event_registry_sha256':nine.SUPPORTED['registry_sha256'],
 'checkpoint_sha256':'78207e87e60e99f1014cc3c988e364cea6535811a76663806eca4c4c4d398984',
 'K_receipt_sha256':'5d0f429e87b9819fe88940db25e2948a1c0cc01ef10a06086e77634ef6ee572c'}
FIELDS = set(BINDINGS) | {'schema_version','phase','projection_sha256','checkpoint_sha256',
 'K_receipt_sha256','event_scope','as_of','projection_components','data_install_authorized',
 'publication_authorized','model_execution_authorized','rating_replay_authorized'}


def receipt(raw, expected):
    d.require(expected == ACTIVE_SELECTION_SHA256 and expected in selection.APPROVED_SELECTION_SHA256,
              'No independently admitted supported-nine selection')
    d.require(d.digest(raw) == d.sha(expected), 'Selection receipt bytes differ')
    r=d.parse(raw)
    d.require(isinstance(r,dict) and set(r)==FIELDS and r['schema_version']==SCHEMA and
              r['phase']=='dated_qualified_projection' and r['as_of']==AS_OF,'Wrong legacy selection role')
    d.require(all(r[k]==v for k,v in BINDINGS.items()),'Wrong reviewed legacy proof/source binding')
    for k in ('projection_sha256','checkpoint_sha256','K_receipt_sha256'): d.sha(r[k])
    d.require(r['projection_components']==list(selection.COMPONENTS),'All four components required')
    d.require(all(r[k] is False for k in ('data_install_authorized','publication_authorized',
              'model_execution_authorized','rating_replay_authorized')),'Projection selection is not an operation release')
    d.require(isinstance(r['event_scope'],list) and len(r['event_scope'])==COUNTS[0] and all(set(e)==set(selection.SCOPE_FIELDS) for e in r['event_scope']),'Closed complete native scope required')
    return r


def validate_selection(root, manifest, original, raw, expected):
    """305 callback AFTER original proof, for this legacy scope only."""
    r=receipt(raw,expected)
    d.require(original['sha256']==r['original_plan_sha256'] and
              d.digest(Path(original['path']).read_bytes())==original['sha256'],'Independent original plan differs')
    d.require(manifest['schema_version']==nine.LEGACY_SCHEMA and
              d.digest((Path(root)/'manifest.json').read_bytes())==r['bundle_manifest_sha256'], 'Legacy bundle differs')
    for source,target in [('original_plan_sha256','plan_sha256'),('engine_runtime_sha256','source_code_sha256'),
                          ('identity_map_sha256','identity_map_sha256'),('event_registry_sha256','event_registry_sha256'),
                          ('checkpoint_sha256','checkpoint_sha256'),('K_receipt_sha256','K_receipt_sha256')]:
        d.require(r[source]==manifest[target],'Legacy selection binding differs: '+source)
    events=d.file_rows(Path(root),manifest['files']['event_registry'])
    d.require(r['event_scope']==[{k:e[k] for k in selection.SCOPE_FIELDS} for e in events], 'Selection native scope differs')
    return True


def compose(engine, original_plan):
    """Fixed composition; caller inputs cannot activate or choose an engine ID."""
    d.require(ACTIVE_SELECTION_SHA256 is not None and
              ACTIVE_SELECTION_SHA256 in selection.APPROVED_SELECTION_SHA256,'Runtime remains unregistered')
    d.require(original_plan['sha256']==BINDINGS['original_plan_sha256'],'Wrong original input registration')
    boundary=nine.supported_boundary(engine,original_plan=original_plan,validate_selection=validate_selection)
    d.require(ENGINE_ID not in d.REGISTERED_ENGINES,'Runtime already registered')
    d.REGISTERED_ENGINES[ENGINE_ID]=boundary


def inspect_projection(p, r):
    """Transport checks supplement the independently admitted exact byte digest.

    Original and numerical proof occurred before selection. Normal daily export
    does not replay originals or infer trust from a self-described bundle.
    """
    expected={'schema_version','bundle_manifest_sha256','activation_receipt_sha256','cohort_authority_sha256',
       'cohort_season','events','athletes','publication_performed','source_bundle_schema','original_input_plan_sha256',
       'scope','causal_prefix_certified','historical_parent_corrected'}
    d.require(set(p)==expected and p['schema_version']==d.DISPLAY_SCHEMA and p['source_bundle_schema']==nine.LEGACY_SCHEMA,
              'Wrong qualified projection format')
    d.require(p['activation_receipt_sha256'] is None and p['cohort_authority_sha256'] is None and
       p['publication_performed'] is False and p['causal_prefix_certified'] is False and
       p['historical_parent_corrected'] is False and p['cohort_season']==2027 and
       p['scope']=='exact_nine_through_2026-11-29_conditional','Unqualified snapshot authority/chronology')
    d.require(p['bundle_manifest_sha256']==r['bundle_manifest_sha256'] and
       p['original_input_plan_sha256']==r['original_plan_sha256'],'Projection input attribution differs')
    scope=[e['event'] for e in p['events']]
    d.require(len(scope)==COUNTS[0] and len({e['event_id'] for e in scope})==COUNTS[0] and
       [{k:e[k] for k in d.EVENT} for e in r['event_scope']]==scope and
       all(e['season']==2027 and e['date']<=AS_OF and e['stage']=='final' for e in scope),'Projection scope differs')
    rows={};official={};routes=set()
    for event in p['events']:
        d.require(set(event)=={'event','observation_count','public_count','status_counts','rows'} and set(event['event'])==set(d.EVENT),'Unexpected event fields')
        e=event['event'];evidence=next(x for x in r['event_scope'] if x['event_id']==e['event_id']);route=(e['sex'],e['season'],e['race']);d.require(route not in routes,'Duplicate route');routes.add(route)
        d.require(len(event['rows'])==event['public_count'] and event['public_count']==event['observation_count']-event['status_counts'].get('DNS1',0),'Public count mismatch')
        d.require(all(k in d.GROUPS and type(v) is int and v>=0 for k,v in event['status_counts'].items()) and sum(event['status_counts'].values())==event['observation_count'],'Invalid full status counts')
        counts={};native=set();codes=set()
        for row in event['rows']:
            d.require(set(row)==ROW_FIELDS,'Unexpected qualified row/private field')
            d.identifier(row['fis_competitor_id']);d.identifier(row['fis_code']);d.identifier(row['canonical_athlete_id'])
            k=(e['event_id'],e['sex'],str(row['canonical_athlete_id']))
            d.require(k not in rows and type(row['id']) is int and row['id']==int(k[2]) and row['rating_status']=='qualified_bundle','Duplicate or unresolved qualified identity')
            d.require(row['fis_competitor_id'] not in native and row['fis_code'] not in codes,'Duplicate native identity')
            native.add(row['fis_competitor_id']);codes.add(row['fis_code'])
            d.require(row['source_sha256']==evidence['source_sha256'] and row['parser_sha256']==evidence['parser_sha256'],'Native source/parser binding differs')
            d.require(row['event_id']==e['event_id'] and row['sex']==e['sex'] and row['bundle_manifest_sha256']==p['bundle_manifest_sha256'],'Qualified row event binding')
            status=row['result_status'];d.require(status in d.GROUPS and status!='DNS1' and row['elo_group']==d.GROUPS[status],'Public status/order differs')
            d.require(row['place']==row['official_place'] and ((type(row['place']) is int and row['place']>0) if status=='FINISHED' else row['place'] is None),'Invented official place')
            d.require(type(row['elo_order']) is int and row['elo_order']>0,'Missing separate rating order')
            d.ratings(row['pre_ratings']);d.ratings(row['post_ratings'])
            d.require(all(type(row[x]) in (int,float) and math.isfinite(row[x]) for x in ('previous_elo','new_elo','change')) and row['previous_elo']==row['pre_ratings']['Elo'] and row['new_elo']==row['post_ratings']['Elo'] and row['change']==row['new_elo']-row['previous_elo'],'Invalid qualified ratings')
            d.sha(row['rating_receipt_sha256']);rows[k]=row;counts[status]=counts.get(status,0)+1
            if status=='FINISHED':official[k]=row
        d.require(counts=={k:v for k,v in event['status_counts'].items() if k!='DNS1'},'Status counts differ')
    histories={};results={};actors=set()
    for athlete in p['athletes']:
        d.require(set(athlete)=={'sex','canonical_athlete_id','rating_history','official_results','current_ratings','state_sha256'},'Unexpected athlete/private fields')
        actor=(athlete['sex'],str(athlete['canonical_athlete_id']));d.require(actor not in actors,'Duplicate athlete');actors.add(actor)
        for row in athlete['rating_history']:
            k=(row['event_id'],*actor);d.require(k in rows and row==rows[k] and k not in histories,'Athlete/race history join differs');histories[k]=row
        for row in athlete['official_results']:
            d.require(set(row)==OFFICIAL_FIELDS,'Unexpected official result/private fields')
            k=(row['event_id'],*actor);d.require(k in official and k not in results and all(row[f]==official[k][f] for f in row),'Official result join differs');results[k]=row
        last=athlete['rating_history'][-1];d.require(athlete['current_ratings']==last['post_ratings'],'Snapshot state/history mismatch');d.ratings(athlete['current_ratings']);d.sha(athlete['state_sha256'])
    d.require(set(histories)==set(rows) and set(results)==set(official) and len(rows)==COUNTS[1] and len(official)==COUNTS[2] and len(actors)==COUNTS[3],'Incomplete four-component projection')
    return p


def load_tracked(ski_root, ski_sha):
    """Only three fixed Git-tracked derived members at the accepted Ski revision."""
    ski_root=Path(ski_root)
    d.require(len(ski_sha)==40 and all(c in '0123456789abcdef' for c in ski_sha),'Exact accepted Ski commit required')
    def tracked(name):
        path=ROOT+'/'+name
        expected=subprocess.check_output(['git','-C',str(ski_root),'show',ski_sha+':'+path])
        file=ski_root/path
        d.require(not file.is_symlink() and file.resolve().is_relative_to(ski_root.resolve()),'Unsafe tracked qualified member')
        actual=file.read_bytes();d.require(actual==expected,'Qualified input differs from accepted Ski Git bytes')
        return actual
    manifest=d.parse(tracked('manifest.json'))
    d.require(set(manifest)=={'schema_version','projection_sha256','selection_sha256'} and manifest['schema_version']==TRANSPORT,'Wrong derived transport')
    raw=tracked('selection.json');r=receipt(raw,manifest['selection_sha256'])
    projection=tracked('projection.json')
    d.require(d.digest(projection)==r['projection_sha256']==manifest['projection_sha256'],'Selected projection bytes differ')
    return inspect_projection(d.parse(projection),r)


def overlay(summaries,races,p,sex):
    by={s['race_number']:dict(s) for s in summaries}
    for view in p['events']:
        e=view['event']
        if e['sex']!=sex:continue
        old=by.get(e['race']);d.require(old is not None and old['date']==e['date'] and old['distance']==e['discipline'],'Qualified route conflicts with archive')
        previous={(int(row['id']),row['place']) for row in races.get(e['race'],[])}
        classified={(row['id'],row['official_place']) for row in view['rows'] if row['result_status']=='FINISHED'}
        d.require(previous==classified,'Qualified overlay would change an official place or canonical finisher link')
        # Preserve official podium labels, venue, category, race0 and unrelated events.
        old.update(event_id=e['event_id'],observation_count=view['observation_count'],public_count=view['public_count'],status_counts=view['status_counts'],observation_view='qualified-two-run',rating_status='qualified_bundle',qualified_snapshot_as_of=AS_OF,chronology_notice=NOTICE,selection_sha256=ACTIVE_SELECTION_SHA256)
        rows=[]
        for row in view['rows']: rows.append({**row,'qualified_snapshot_as_of':AS_OF,'chronology_notice':NOTICE,'selection_sha256':ACTIVE_SELECTION_SHA256})
        races[e['race']]=rows
    return [by[k] for k in sorted(by)],races


def snapshot_files(p):
    """All four components: archives handled by overlay; three athlete components
    remain one separate dated artifact. Never alter legacy/global latest state.
    """
    root='qualified/'+AS_OF
    scope=[e['event'] for e in p['events']]
    index={'as_of':AS_OF,'notice':NOTICE,'event_scope':scope,'athletes':{},'bundle_manifest_sha256':p['bundle_manifest_sha256']}
    files={}
    for athlete in p['athletes']:
        sex=athlete['sex'];ident=athlete['canonical_athlete_id'];rel=f'{sex}/{ident}.json'
        index['athletes'][sex+':'+ident]=rel
        files[root+'/'+rel]={'as_of':AS_OF,'notice':NOTICE,'event_scope':scope,**athlete,'latest_global_state':False}
    files[root+'/index.json']=index
    return files


def extend_index(index, p, sex):
    result=dict(index)
    for athlete in p['athletes']:
        if athlete['sex']==sex:
            result.setdefault(athlete['canonical_athlete_id'],athlete['rating_history'][-1]['skier'])
    return result


def extend_info(info,p,sex):
    result=list(info);known={r['id'] for r in result}
    for athlete in p['athletes']:
        ident=int(athlete['canonical_athlete_id'])
        if athlete['sex']==sex and ident not in known:
            row=athlete['rating_history'][-1]
            result.append({'id':ident,'skier':row['skier'],'sex':sex,'nation':row['nation'],'image':''})
    return result
