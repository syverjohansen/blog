"""Display-only names and evidence intake; no identity allocation or rating state.

Provider CSVs stay authoritative for provider facts. This separate resource is
owned only by the explicit name-edit command; provider upserts never write it.
"""
from __future__ import annotations
import argparse,copy,fcntl,hashlib,html,json,os,sys,tempfile,unicodedata
from collections import Counter
from pathlib import Path
import cross_country_athlete_registry as core

SCHEMA='nordicnumbers.athlete-display-names/v1'
ROLE='accepted_individual_updater'
SECTORS={'CC','AL','JP','NK','IBU'}
FIELDS={'sector','sex','local_id','source_role','display_name','active','source_names','previous_display_names','reason'}
PROVIDERS={'FIS':'fis_competitor_id','FLGR':'flgr_competitor_id','IBU':'ibu_id'}

def require(ok,message):
    if not ok:raise ValueError(message)

def text(value,*,limit=160):
    require(type(value) is str and value.strip()==value and bool(value) and len(value)<=limit,'nonblank bounded text without surrounding whitespace required')
    require(not any(unicodedata.category(c) in {'Cc','Cf','Cs'} for c in value),'control/format/surrogate characters forbidden')
    return value

def identity_key(sector,sex,local_id,source_role=None):
    require(sector in SECTORS and sex in {'M','L'},'explicit sector and known sex required')
    require(type(local_id) is str and local_id,'existing local identity required; provider keys are not local IDs')
    if sector=='IBU':
        require(source_role==ROLE,'IBU display/identity lookup requires accepted_individual_updater source role')
        canonical=core.resolve_local_id(local_id,sex=sex,sector=sector)
    else:
        require(source_role in (None,'canonical_local'),'unsupported local source role')
        source_role='canonical_local';canonical=core.resolve_local_id(local_id,sex=sex,sector=sector)
    return sector,sex,canonical,source_role

def validate_store(store):
    require(type(store) is dict and set(store)=={'schema_version','overrides'} and store['schema_version']==SCHEMA and type(store['overrides']) is list,'display override schema')
    seen=set()
    for row in store['overrides']:
        require(type(row) is dict and set(row)==FIELDS,'override fields')
        key=identity_key(row['sector'],row['sex'],row['local_id'],row['source_role']);require(key not in seen,'conflicting duplicate stable display key');seen.add(key)
        text(row['display_name']);text(row['reason'],limit=512);require(type(row['active']) is bool,'active must be Boolean')
        for field in ['source_names','previous_display_names']:
            require(type(row[field]) is list and all(type(v) is str and v and len(v)<=4096 for v in row[field]),'name provenance must be bounded raw strings, never typed alias objects')
            require(len(row[field])==len(set(row[field])),'duplicate retained names')
        for value in row['previous_display_names']:text(value)
    return store

def unique_json_pairs(pairs):
    result={}
    for key,value in pairs:
        require(key not in result,'duplicate JSON object key')
        result[key]=value
    return result

def load_store(path):
    if not Path(path).exists():return {'schema_version':SCHEMA,'overrides':[]}
    return validate_store(json.loads(Path(path).read_text(),object_pairs_hook=unique_json_pairs))

def render_store(store):return json.dumps(validate_store(store),ensure_ascii=False,indent=2,sort_keys=True)+'\n'

def source_names(row):
    names=[row.get(k,'') for k in ('display_name','fis_name','flgr_name')]
    other=row.get('other_names',[])
    if isinstance(other,str):other=json.loads(other or '[]')
    names.extend(x for x in other if isinstance(x,str))
    return list(dict.fromkeys(x for x in names if x))

def local_record(rows,key):
    sector,sex,local,role=key
    if sector=='IBU':
        matches=[r for r in rows if r.get('sector')=='IBU' and r.get('sex')==sex and r.get('canonical_athlete_id')==local and r.get('local_source_role')==role]
        require(len(matches)==1,'one existing source-qualified local registry record required')
        return matches[0]
    row=core.lookup(rows,sector=sector,sex=sex,canonical_athlete_id=local)
    require(row is not None and row.get('canonical_athlete_id'),'existing local record required; intake cannot allocate one')
    return row

def edit_name(store,rows,*,sector,sex,local_id,source_role=None,name=None,reason,clear=False):
    validate_store(store);key=identity_key(sector,sex,local_id,source_role);record=local_record(rows,key);text(reason,limit=512)
    if not clear:text(name)
    copied=json.loads(json.dumps(store));current=next((r for r in copied['overrides'] if identity_key(r['sector'],r['sex'],r['local_id'],r['source_role'])==key),None)
    if current is None:
        require(not clear,'no display override to clear')
        current=dict(zip(['sector','sex','local_id','source_role'],key),display_name=name,active=True,source_names=[],previous_display_names=[],reason=reason);copied['overrides'].append(current)
    if not clear and current['display_name']!=name:
        current['previous_display_names']=list(dict.fromkeys([*current['previous_display_names'],current['display_name']]))
        current['display_name']=name
    current['source_names']=list(dict.fromkeys([*current['source_names'],*source_names(record)]));current['active']=not clear;current['reason']=reason
    copied['overrides'].sort(key=lambda r:identity_key(r['sector'],r['sex'],r['local_id'],r['source_role']))
    return validate_store(copied)

class DisplayNames:
    """Validate/index once per export; no CSV or model read on each label lookup."""
    def __init__(self,store):
        validate_store(store)
        self.rows={identity_key(r['sector'],r['sex'],r['local_id'],r['source_role']):copy.deepcopy(r) for r in store['overrides']}
        self.version_sha256=hashlib.sha256(render_store(store).encode()).hexdigest()

def name_metadata(store,*,sector,sex,local_id,default_name,source_role=None):
    key=identity_key(sector,sex,local_id,source_role)
    index=store if isinstance(store,DisplayNames) else DisplayNames(store)
    match=index.rows.get(key)
    return {'key':list(key),'display_name':match['display_name'] if match and match['active'] else default_name,'display_resource_sha256':index.version_sha256,'name_source':'display_override' if match and match['active'] else 'supplied_accepted_record','source_name':default_name,'retained_names':list(dict.fromkeys([default_name,*((match['source_names']+match['previous_display_names']) if match else [])]))}

def overlay_actor(actor,store,*,sector,sex,local_id,source_role=None,name_field='skier',id_field='id',sex_field='sex'):
    require(name_field in {'skier','Skier','name','Name','label'} and name_field in actor and type(actor[name_field]) is str and actor[name_field],'explicit supported display field required')
    if local_id is None:
        require(actor.get(id_field) in (None,''),'game-only display cannot ignore an existing local key')
        return dict(actor)  # No native/game-ID inference: keep producer label verbatim.
    require(id_field in actor and type(actor[id_field]) in (str,int),'existing actor ID required')
    key=identity_key(sector,sex,local_id,source_role);actual=identity_key(sector,sex,str(actor[id_field]),source_role)
    require(actual==key and (sex_field not in actor or actor[sex_field]==sex),'actor/local/sex display conjunction conflict')
    output=dict(actor);output[name_field]=name_metadata(store,sector=sector,sex=sex,local_id=local_id,source_role=source_role,default_name=actor[name_field])['display_name']
    return output  # Keys, links, ratings and source record remain untouched.

def website_index(store):
    validate_store(store)
    return {'schema_version':SCHEMA,'display_resource_sha256':DisplayNames(store).version_sha256,'overrides':[{'key':list(identity_key(r['sector'],r['sex'],r['local_id'],r['source_role'])),'display_name':r['display_name'],'active':r['active'],'retained_names':list(dict.fromkeys(r['source_names']+r['previous_display_names']))} for r in store['overrides']]}

def default_registry_path(sector):
    require(sector in SECTORS,'unsupported sector')
    folder={'CC':'ski','AL':'alpine','JP':'skijump','NK':'nordic-combined','IBU':'biathlon'}[sector]
    return Path(__file__).resolve().parents[2]/folder/'polars/excel365/athlete_registry.csv'

def load_sector(path,sector):
    if sector=='IBU':
        try:import biathlon_athlete_registry as bio
        except ModuleNotFoundError:
            sys.path.insert(0,str(Path(__file__).resolve().parents[2]/'biathlon/polars'));import biathlon_athlete_registry as bio
        return bio.load_registry(path)
    return core.load_registry(Path(path),sector=sector)

def readiness_status(identity_status,facts=None):
    """Independent producer assertions; no state values or registry-derived eligibility."""
    states=[]
    if identity_status=='conflict':states.append('conflicting_identity')
    elif identity_status!='known_reviewed_local_link':states.append('unknown_identity')
    if facts is None:
        return {'states':states,'independent_checks':'unverified','participation_probability':None}
    require(type(facts) is dict and set(facts)=={'history','metadata','eligible','state','startlist','evidence'},'readiness report fields; no Elo/DOB/default values')
    require(all(facts[k] is None or type(facts[k]) is bool for k in ['history','metadata','eligible','state']),'readiness facts are Boolean/unknown only')
    require(facts['startlist'] in {'unknown','missing','partial','confirmed'},'explicit startlist state required')
    require(type(facts['evidence']) is list and facts['evidence'] and all(type(v) is str and v for v in facts['evidence']),'producer witness required for readiness claims')
    if identity_status=='known_reviewed_local_link':
        for field,label in [('history','known_identity_missing_history'),('metadata','known_identity_missing_metadata'),('state','known_identity_missing_state'),('eligible','ineligible')]:
            if facts[field] is False:states.append(label)
    if facts['startlist'] in {'missing','partial'}:states.append(facts['startlist']+'_startlist')
    return {'states':states,'independent_checks':dict(facts),'participation_probability':None}

def load_readiness(path,*,sector,source_role=None):
    if path is None:return {}
    report=json.loads(Path(path).read_text())
    require(set(report)=={'schema_version','records'} and report['schema_version']=='nordicnumbers.registry-readiness/v1' and type(report['records']) is list,'readiness report schema')
    result={}
    for row in report['records']:
        require(set(row)=={'sector','sex','local_id','source_role','facts'},'readiness record fields')
        require(row['sector']==sector,'readiness sector mismatch')
        key=identity_key(sector,row['sex'],row['local_id'],row['source_role'])
        if sector=='IBU':require(key[3]==source_role,'readiness source role mismatch')
        require(key[1:3] not in result,'duplicate readiness actor');readiness_status('known_reviewed_local_link',row['facts']);result[key[1:3]]=row['facts']
    return result

def intake_queue(rows,observations,*,sector,source_role=None,readiness=None):
    require(sector in SECTORS,'unsupported sector')
    if sector=='IBU':require(source_role==ROLE,'IBU intake source role is mandatory')
    core.validate_rows(rows)
    links,reverse=core._record_link_index(rows)  # Reuse the existing reviewed graph, never infer edges.
    primary={}
    for index,row in enumerate(rows):
        if row.get('sector','CC')!=sector:continue
        for provider,field in PROVIDERS.items():
            native=row.get(field)
            if native:
                require((provider,native) not in primary,'duplicate provider primary');primary[provider,native]=(index,row)
    groups={}
    for observation in observations:
        require(set(observation)=={'provider','native_id','sex','source_name','source_nation','source_year','provider_code','evidence'},'observation fields, no DOB/state payload')
        provider,native=observation['provider'],observation['native_id'];require(provider in PROVIDERS and ((sector=='IBU')==(provider=='IBU')),'provider sector namespace conflict')
        require((core.valid_ibu_native_id(native) if provider=='IBU' else type(native) is str and native.isdigit() and int(native)>0),'exact valid native key required')
        require(all(type(observation[k]) is str for k in ['sex','source_name','source_nation','source_year','provider_code']),'source metadata must be strings with unknowns blank')
        require(observation['sex'] in {'M','L',''},'source unknown sex must remain blank')
        if provider=='IBU':require(not observation['provider_code'],'IBU native is not a FIS code')
        require(type(observation['evidence']) is dict and set(observation['evidence'])=={'source','url','sha256','captured_at'} and all(type(v) is str for v in observation['evidence'].values()) and observation['evidence']['source'] and len(observation['evidence']['sha256'])==64 and all(c in '0123456789abcdef' for c in observation['evidence']['sha256']),'own source evidence required')
        key=provider,native;groups.setdefault(key,[]).append(observation)
    output=[]
    for (provider,native),obs in sorted(groups.items()):
        source=primary.get((provider,native));row=core._record_view(rows,links.get(source[0],source[0]),reverse) if source else None;issues=[]
        variants={tuple(o[k] for k in ('sex','source_name','source_nation','source_year','provider_code')) for o in obs}
        # Exact already-reviewed provider aliases are reused; no new alias or name match.
        allowed_codes={row.get('fis_code','')} if row else set()
        if provider=='FIS':
            for alias in core.FIS_SOURCE_ALIASES:
                if alias['sector']!=sector or alias['fis_competitor_id']!=native:continue
                if not any(o['provider_code']==alias['fis_code'] for o in obs):continue
                resolved=core.lookup(rows,sector=sector,sex=alias['sex'],fis_competitor_id=native,fis_code=alias['fis_code'])
                require(resolved is not None,'reviewed source alias target missing')
                if row is not None:require((row['sex'],row.get('canonical_athlete_id'))==(resolved['sex'],resolved.get('canonical_athlete_id')),'provider alias owner conflict')
                row=resolved;allowed_codes.add(alias['fis_code'])
        capture_values={}
        for o in obs:
            capture=(o['evidence']['source'],o['evidence']['sha256'],o['evidence']['captured_at'])
            value=tuple(o[k] for k in ('sex','source_name','source_nation','source_year','provider_code'))
            if capture in capture_values and capture_values[capture]!=value:issues.append('same_capture_native_conflict')
            capture_values[capture]=value
        if row and provider in {'FIS','FLGR'} and any(o['provider_code'] and o['provider_code'] not in allowed_codes for o in obs):issues.append('unreviewed_provider_code_conflict')
        if row and any(o['sex'] and row.get('sex') and o['sex']!=row['sex'] for o in obs):issues.append('source_sex_conflict')
        linked=bool(row and row.get('canonical_athlete_id'))
        if row and sector=='IBU' and linked and row.get('local_source_role')!=ROLE:issues.append('local_source_role_conflict')
        if issues:status='conflict';action='review_source_or_existing_link'
        elif linked:status='known_reviewed_local_link';action='check_metadata_eligibility_state_before_new_use'
        elif row:status='known_provider_only_unlinked';action='review_link_or_existing_creation_policy'
        else:status='untracked_provider';action='review_provider_capture_then_link_or_existing_creation_policy'
        output.append({'provider_key':[sector,provider,native],'status':status,'accepted_local_key':list(identity_key(sector,row['sex'],row['canonical_athlete_id'],source_role)) if linked else None,'local_key':list(identity_key(sector,row['sex'],row['canonical_athlete_id'],source_role)) if linked and not issues else None,'registry_name':row.get('display_name') if row else None,'observations':obs,'source_metadata_variant_count':len(variants),'conflicts':list(dict.fromkeys(issues)),'next_action':action,'prerequisites':{'identity':'existing_reviewed_link' if linked and not issues else 'review_required','metadata':'accepted_source_metadata_witness_required','eligibility':'independent_supported_event_and_participation_witness_required','state':'existing_accepted_state_or_explicit_reviewed_initializer_required'},'allocation_performed':False,'rating_or_A_promotion':False,'readiness':readiness_status(status,(readiness or {}).get((row.get('sex'),row.get('canonical_athlete_id'))) if linked else None)})
    return {'schema_version':'nordicnumbers.registry-intake/v1','sector':sector,'counts':dict(Counter(r['status'] for r in output)),'records':output,'automatic_name_links':False,'automatic_allocation':False,'coverage_note':'observed records against supplied registry only; no global provider absence/history claim'}

def atomic_json(path,value,expected_bytes):
    path=Path(path);path.parent.mkdir(parents=True,exist_ok=True)
    with path.with_name(path.name+'.lock').open('a+') as lock:
        fcntl.flock(lock,fcntl.LOCK_EX)
        observed=path.read_bytes() if path.exists() else None;require(observed==expected_bytes,'override changed concurrently; reload preview')
        with tempfile.NamedTemporaryFile('w',encoding='utf-8',dir=path.parent,delete=False) as handle:
            temporary=Path(handle.name);handle.write(render_store(value));handle.flush();os.fsync(handle.fileno())
        try:
            require((path.read_bytes() if path.exists() else None)==expected_bytes,'override changed before replacement')
            os.replace(temporary,path)
        finally:temporary.unlink(missing_ok=True)

def preview_html(metadata):
    cells=''.join('<tr><th>'+html.escape(k)+'</th><td>'+html.escape(json.dumps(v,ensure_ascii=True) if isinstance(v,list) else str(v))+'</td></tr>' for k,v in metadata.items())
    return '<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width"><title>Display name preview</title><style>body{font:1rem system-ui;max-width:54rem;margin:2rem auto;padding:0 1rem}th,td{text-align:left;padding:.65rem;border-bottom:1px solid #bbb;overflow-wrap:anywhere}table{border-collapse:collapse;width:100%}</style><h1>Display name preview</h1><p>Only the display label changes. Existing identity links and rating state are preserved.</p><table>'+cells+'</table></html>'

def main():
    p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='command',required=True)
    name=sub.add_parser('name');name.add_argument('--registry',type=Path);name.add_argument('--sector',choices=sorted(SECTORS),required=True);name.add_argument('--sex',choices=['M','L'],required=True);name.add_argument('--local-id',required=True);name.add_argument('--source-role');name.add_argument('--overrides',type=Path,default=Path(__file__).with_name('athlete_display_names.json'));name.add_argument('--display-name');name.add_argument('--clear',action='store_true');name.add_argument('--reason',default='manual display-only override');name.add_argument('--dry-run',action='store_true');name.add_argument('--preview-html',type=Path)
    queue=sub.add_parser('intake');queue.add_argument('--registry',type=Path);queue.add_argument('--sector',choices=sorted(SECTORS),required=True);queue.add_argument('--source-role');queue.add_argument('--observations',type=Path,required=True);queue.add_argument('--readiness',type=Path);queue.add_argument('--output',type=Path,required=True)
    a=p.parse_args();a.registry=a.registry or default_registry_path(a.sector);rows=load_sector(a.registry,a.sector)
    if a.command=='intake':
        require(not a.output.exists() and not a.output.is_symlink(),'intake output must be new; never overwrite source or history')
        observations=[json.loads(l) for l in a.observations.read_text().splitlines() if l.strip()];out=intake_queue(rows,observations,sector=a.sector,source_role=a.source_role,readiness=load_readiness(a.readiness,sector=a.sector,source_role=a.source_role));a.output.parent.mkdir(parents=True,exist_ok=True);a.output.write_text(json.dumps(out,ensure_ascii=False,indent=2)+'\n');print(json.dumps(out['counts']));return
    require(a.overrides.suffix=='.json' and a.overrides.resolve()!=a.registry.resolve(),'dedicated JSON override resource required')
    if a.preview_html:require(a.preview_html.suffix in {'.html','.htm'} and not a.preview_html.exists() and not a.preview_html.is_symlink() and a.preview_html.resolve()!=a.overrides.resolve(),'preview must be new HTML and separate from inputs')
    require(a.clear != bool(a.display_name),'choose exactly --display-name or --clear');old=a.overrides.read_bytes() if a.overrides.exists() else None;store=load_store(a.overrides)
    updated=edit_name(store,rows,sector=a.sector,sex=a.sex,local_id=a.local_id,source_role=a.source_role,name=a.display_name,reason=a.reason,clear=a.clear)
    record=local_record(rows,identity_key(a.sector,a.sex,a.local_id,a.source_role));preview=name_metadata(updated,sector=a.sector,sex=a.sex,local_id=a.local_id,source_role=a.source_role,default_name=record['display_name'])
    if not a.dry_run:atomic_json(a.overrides,updated,old)
    if a.preview_html:a.preview_html.parent.mkdir(parents=True,exist_ok=True);a.preview_html.write_text(preview_html(preview))
    print(json.dumps({'written':not a.dry_run,'preview':preview},ensure_ascii=False,indent=2))

if __name__=='__main__':main()
