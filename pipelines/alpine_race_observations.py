"""Read source-bound per-event observations for display; never compute ratings or points."""
import hashlib
import json
import re
from datetime import date
from urllib.parse import urlsplit, parse_qs
from pathlib import Path

SCHEMA = 'nordicnumbers.alpine-race-observations-manifest/v1'
GROUPS = {'FINISHED':1,'DNF2':2,'DNS2':2,'DSQ2':2,'DNQ':3,'DNF1':4,'DSQ1':4,'DNS1':None}
STATUSES = set(GROUPS)
EVENT_FIELDS = set('event_id source_namespace source_event_id stage sex date season race discipline city country source_url'.split())
ROW_FIELDS = (EVENT_FIELDS-{'city','country','source_url'}) | set('official_place result_status run1_status run2_status run1_time run2_time total_time run1_time_source fis_competitor_id fis_code name nation elo_eligible placing_points_eligible elo_order elo_group canonical_athlete_id source_sha256 parser_sha256'.split())


def require(value, message):
    if not value:
        raise ValueError(message)


def digest(value):
    require(isinstance(value,str) and re.fullmatch('[0-9a-f]{64}',value), 'Missing observation source digest')


def optional_int(value):
    if value in (None,''):
        return None
    require(not isinstance(value,bool) and str(value).isdigit() and int(value)>0, 'Invalid positive identity/order/place')
    return int(value)


def load_views(path: Path, expected_sha256: str, season: int):
    raw=path.read_bytes();digest(expected_sha256)
    require(hashlib.sha256(raw).hexdigest()==expected_sha256, 'Observation manifest digest mismatch')
    manifest=json.loads(raw)
    require(set(manifest)=={'schema_version','events','inputs'} and manifest.get('schema_version')==SCHEMA, 'Unsupported observation manifest')
    inputs=manifest['inputs']
    require(inputs=={'bundle_manifest_sha256':None,'activation_authority_sha256':None}, 'Source-only display cannot accept bundle/activation authority')
    result={};native_events=set();routes=set()
    for item in manifest['events']:
        require(set(item)=={'event','observations','observation_count','public_count','status_counts'}, 'Unexpected observation event fields')
        event=item['event'];require(set(event)==EVENT_FIELDS, 'Unexpected native event metadata')
        key=(event['sex'],event['season'],event['race'])
        require(event['sex'] in ('M','L') and type(event['season']) is int and type(event['race']) is int and event['race']>0, 'Invalid observation route')
        require(key not in routes and event['event_id'] not in native_events, 'Duplicate/ambiguous native event route')
        routes.add(key);native_events.add(event['event_id'])
        require(event['source_namespace']=='FIS:AL' and event['stage']=='final' and str(event['source_event_id']).isdigit(), 'Not an Alpine final')
        require(event['event_id']==f"FIS:AL:race:{event['source_event_id']}:final:{event['sex']}", 'Native event binding mismatch')
        for field in ('date','city','country','discipline','source_url'):
            require(isinstance(event[field],str) and 0<len(event[field])<=512, 'Invalid native event label')
        date.fromisoformat(event['date'])
        url=urlsplit(event['source_url']);query=parse_qs(url.query,keep_blank_values=True)
        require(url.scheme=='https' and url.netloc=='www.fis-ski.com' and url.path=='/DB/general/results.html' and not url.fragment and query.get('sectorcode')==['AL'] and query.get('raceid')==[str(event['source_event_id'])], 'Native event URL binding mismatch')
        if event['season']!=season:continue
        record=item['observations'];relative=Path(record['file'])
        require(relative.as_posix()==f"observations/{event['sex']}-{event['season']}-{event['race']}.jsonl", 'Observation file does not match its explicit route')
        require(not relative.is_absolute() and relative.parts and all(p not in ('.','..') for p in relative.parts), 'Unsafe observation file')
        source=path.parent/relative
        require(source.resolve().is_relative_to(path.parent.resolve()) and not source.is_symlink(), 'Observation file escapes its manifest')
        content=source.read_bytes();digest(record['sha256'])
        require(len(content)==record['bytes'] and hashlib.sha256(content).hexdigest()==record['sha256'], 'Observation bytes mismatch')
        rows=[json.loads(line) for line in content.splitlines() if line.strip()]
        require(rows and len(rows)==item['observation_count'], 'Observation count mismatch')
        event=dict(event)
        for field in ('source_sha256','parser_sha256'):
            digest(rows[0][field]);event[field]=rows[0][field]
        native=set();counts={};public=[]
        for row in rows:
            require(set(row)==ROW_FIELDS and row['canonical_athlete_id'] is None, 'Source observation contains identity/rating enrichment or unexpected fields')
            for field in ('event_id','source_namespace','source_event_id','stage','sex','date','season','race','source_sha256','parser_sha256'):
                require(row[field]==event[field], 'Observation event/source attribution mismatch: '+field)
            require(row['discipline']==event.get('discipline',event.get('distance')), 'Observation discipline mismatch')
            for field in ('name','nation','run1_status','run2_status'):
                require(isinstance(row[field],str) and 0<len(row[field])<=256, 'Invalid observation label')
            for field in ('run1_time','run2_time','total_time'):
                require(row[field] is None or isinstance(row[field],str) and len(row[field])<=64, 'Invalid observation time')
            for field in ('fis_competitor_id','fis_code'):
                require(isinstance(row[field],str) and row[field].isascii() and row[field].isdigit(), 'Native identities must retain source digit strings')
            for field in ('official_place','elo_order','elo_group'):
                require(row[field] is None or type(row[field]) is int, 'Place/order/group must be source integers or null')
            profile=optional_int(row['fis_competitor_id']);require(profile is not None and profile not in native, 'Missing/duplicate native participant')
            native.add(profile);code=optional_int(row['fis_code']);require(code is not None, 'Missing native FIS code')
            status=row['result_status'];require(status in STATUSES,'Unknown result status')
            counts[status]=counts.get(status,0)+1
            place=optional_int(row['official_place']);order=optional_int(row['elo_order']);group=optional_int(row['elo_group'])
            require((status=='FINISHED')==(place is not None), 'Terminal observations cannot receive invented official places')
            require(type(row['elo_eligible']) is bool and row['elo_eligible']==(status!='DNS1'), 'Invalid Elo eligibility')
            require(type(row['placing_points_eligible']) is bool and row['placing_points_eligible']==(status=='FINISHED'), 'Invalid placing-points eligibility')
            require((order is not None and group is not None) if row['elo_eligible'] else (order is None and group is None), 'Missing or invented rating order')
            require(group==GROUPS[status], 'Rating group differs from source status')
            if status=='DNS1':continue
            # No join to legacy classified Elo and no inference from private installation.
            public.append({'place':place,'official_place':place,'result_status':status,'elo_order':order,'elo_group':group,
                           'skier':row['name'],'nation':row['nation'],'id':optional_int(row['canonical_athlete_id']),
                           'fis_competitor_id':str(row['fis_competitor_id']),'fis_code':str(row['fis_code']),
                           'run1_status':row['run1_status'],'run2_status':row['run2_status'],
                           'run1_time':row['run1_time'] or None,'run2_time':row['run2_time'] or None,'total_time':row['total_time'] or None,
                           'elo_eligible':row['elo_eligible'],'placing_points_eligible':row['placing_points_eligible'],
                           'previous_elo':None,'new_elo':None,'change':None,'rating_status':'not_recorded','rating_receipt_sha256':None,
                           'event_id':event['event_id'],'source_namespace':event['source_namespace'],'source_event_id':event['source_event_id'],
                           'source_sha256':event['source_sha256'],'parser_sha256':event['parser_sha256']})
        require(counts==item['status_counts'] and len(public)==item['public_count'], 'Public/status count mismatch')
        public.sort(key=lambda row:(row['elo_order'],int(row['fis_competitor_id'])))
        result[(event['sex'],event['race'])]={'event':event,'rows':public,'observation_count':len(rows),'public_count':len(public),'status_counts':counts}
    return result


def overlay_archive(summaries, races, views, sex):
    """Keep archive numbering; bind by explicit native registry route, never names/date alone."""
    by_race={row['race_number']:row for row in summaries}
    for (event_sex,race),view in views.items():
        if event_sex!=sex:continue
        event=view['event'];old=by_race.get(race)
        if old:
            require(all(old[k]==event.get(v) for k,v in [('date','date'),('city','city'),('country','country')]), 'Observation route conflicts with accepted archive metadata')
            require(old['distance']==event.get('discipline',event.get('distance')), 'Observation route discipline conflicts with archive')
        podium=[]
        for place in (1,2,3):
            rows=[r for r in view['rows'] if r['official_place']==place]
            podium.append({'name':rows[0]['skier'],'nation':rows[0]['nation']} if rows else None)
        by_race[race]={'race_number':race,'date':event['date'],'city':event['city'],'country':event['country'],
                       'event':old['event'] if old else event.get('category','Not recorded'),
                       'distance':event.get('discipline',event.get('distance')),'podium':podium,
                       'event_id':event['event_id'],'observation_count':view['observation_count'],'public_count':view['public_count'],
                       'status_counts':view['status_counts'],'observation_view':'two-run','rating_status':'not_recorded'}
        races[race]=view['rows']
    return [by_race[key] for key in sorted(by_race)],races


def republish_archives(path, expected_sha256, output_root, seasons):
    """Explicit selected-season race pages only; never rewrite athlete/state artifacts."""
    from pipelines.alpine_site_data import _atomic_text
    for season in seasons:
        views=load_views(path,expected_sha256,season)
        for sex in ('M','L'):
            if not any(event_sex==sex for event_sex,race in views):continue
            root=output_root/sex/str(season);summary=root/'summary.json'
            old=json.loads(summary.read_bytes()) if summary.exists() else []
            summaries,races=overlay_archive(old,{},views,sex)
            _atomic_text(summary,json.dumps(summaries,ensure_ascii=True))
            for race,rows in races.items():_atomic_text(root/f'race_{race}.json',json.dumps(rows,ensure_ascii=True))


def main():
    import argparse
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--manifest',required=True,type=Path);p.add_argument('--sha256',required=True)
    p.add_argument('--output-root',required=True,type=Path);p.add_argument('--season',required=True,type=int,action='append')
    a=p.parse_args();republish_archives(a.manifest,a.sha256,a.output_root,a.season)

if __name__=='__main__':main()
