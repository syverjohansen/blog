"""Project bounded normal Alpine receipt/calendar evidence for recap reporting.

No result, phase, roster or format authority is inferred from job success. The
current no-op producer retains aggregate coverage, so these event rows remain
pending until the normal producer supplies per-event context. No dispatch/math.
"""
import csv
from datetime import date, datetime, timedelta
import hashlib
import io
import json
from pathlib import PurePosixPath
import re
import stat
from urllib.parse import parse_qs, urlparse
import zipfile

from pipelines.recap_event_coverage import event_coverage, stamp

REPORT = 'alpine-results-update/report.json'
SCHEDULE = 'alpine-schedule-update/candidate/races.csv'
MEMBERS = (REPORT, SCHEDULE)


class ProjectionUnavailable(ValueError):
    """Bounded optional evidence was not retained; never no-event authority."""


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def receipt_members(raw, artifact):
    require(digest(raw) == artifact['digest'].removeprefix('sha256:'), 'normal artifact digest differs')
    with zipfile.ZipFile(io.BytesIO(raw)) as archive:
        members = archive.infolist()
        require(len(members) <= 200 and len({m.filename for m in members}) == len(members), 'normal artifact member inventory differs')
        require(all(not PurePosixPath(m.filename).is_absolute() and '..' not in PurePosixPath(m.filename).parts
                    and stat.S_IFMT(m.external_attr >> 16) in (0, stat.S_IFREG, stat.S_IFDIR)
                    for m in members), 'unsafe normal artifact member')
        if not set(MEMBERS) <= set(archive.namelist()):
            raise ProjectionUnavailable('normal per-event source members not retained')
        if not all(archive.getinfo(n).file_size <= 1024*1024 for n in MEMBERS):
            raise ProjectionUnavailable('normal selected receipt exceeds bound')
        # Large patches/histories in the same archive are never read/extracted.
        selected = {name: archive.read(name) for name in MEMBERS}
        require(all(len(selected[name]) == archive.getinfo(name).file_size for name in MEMBERS), 'normal selected receipt length differs')
        return selected


def validate_origin(run, artifact):
    require(type(run.get('id')) is int and run['id'] > 0
            and re.fullmatch('[0-9a-f]{40}',run.get('head_sha',''))
            and type(artifact.get('id')) is int and artifact['id'] > 0
            and re.fullmatch('sha256:[0-9a-f]{64}',artifact.get('digest','')), 'normal run/artifact identity invalid')
    require(run.get('repository', {}).get('full_name') == 'syverjohansen/blog'
            and run.get('head_repository', {}).get('full_name') == 'syverjohansen/blog'
            and run.get('head_branch') == 'main'
            and run.get('path', '').split('@')[0] == '.github/workflows/alpine-site-data-update.yml'
            and run.get('status') == 'completed' and run.get('conclusion') == 'success',
            'normal Alpine origin not accepted')
    require(artifact.get('workflow_run', {}).get('id') == run['id']
            and artifact['workflow_run'].get('head_sha') == run['head_sha'], 'normal artifact run binding differs')


def normal_alpine_projection(*, members, run, artifact, accepted_schedule, accepted_ski_sha,
                             logical_date, clock):
    """Caller supplies authenticated normal run/archive plus accepted Git bytes."""
    week = date.fromisoformat(logical_date)
    require(week.weekday() == 0, 'Monday logical week required')
    require(re.fullmatch('[0-9a-f]{40}', accepted_ski_sha or ''), 'accepted Ski revision required')
    validate_origin(run, artifact)
    require(set(members) == set(MEMBERS), 'normal selected receipt scope differs')
    report = json.loads(members[REPORT])
    require(report.get('schema_version') == 'nordicnumbers.alpine-results-update/v1', 'unknown normal Alpine result schema')
    as_of = date.fromisoformat(report['as_of'])
    require(as_of <= stamp(clock).date(), 'normal receipt cutoff is in the future')
    require(isinstance(report.get('status'), str) and report['status'] not in ('failed','failure','error','blocked'), 'normal receipt contradicts successful run')
    if report['status'] != 'no_changes':
        raise ProjectionUnavailable('event projection adapter supports normal no_changes receipts only')
    require(artifact['name'] == f'alpine-daily-pipeline-{as_of}-{run["id"]}', 'normal artifact cutoff differs')
    for name in ('completed_schedule_races', 'missing_race_count'):
        require(type(report.get(name)) is int and report[name] >= 0, 'invalid normal aggregate counts')
    require(digest(members[SCHEDULE]) == digest(accepted_schedule), 'receipt schedule differs from accepted Ski source')
    reader = csv.DictReader(io.StringIO(accepted_schedule.decode('utf-8-sig')))
    require(reader.fieldnames and len(reader.fieldnames) == len(set(reader.fieldnames))
            and {'Date','Startlist','Sex','Distance'} <= set(reader.fieldnames), 'accepted event calendar schema missing')
    rows = []; seen = set()
    for row in reader:
        require(None not in row, 'ragged accepted event calendar')
        day = None
        for fmt in ('%m/%d/%Y', '%Y-%m-%d'):
            try: day = datetime.strptime(row['Date'], fmt).date(); break
            except ValueError: pass
        require(day is not None, 'invalid accepted event calendar date')
        if not week-timedelta(days=7) <= day < week:
            continue
        sex = row['Sex']; require(sex in ('M','L','Mixed'), 'unknown accepted event sex')
        url = urlparse(row['Startlist']); query = parse_qs(url.query, keep_blank_values=True)
        require(url.scheme == 'https' and url.netloc == 'www.fis-ski.com'
                and url.path == '/DB/general/results.html'
                and query.get('sectorcode') in (['AL'],['Al'],['aL'],['al'])
                and len(query.get('raceid', [])) == 1
                and re.fullmatch('[1-9][0-9]*', query['raceid'][0]), 'accepted event native href invalid')
        native = query['raceid'][0]
        event = {'sport':'alpine','sex':sex,'race_date':str(day),'source_native_id':native,
                 'final_native_id':None,'event_key':f'alpine:{sex}:{day}:source-{native}',
                 'schedule_sha256':digest(accepted_schedule),'phase_sha256':None}
        if row.get('Entity_Kind'):
            event['entity_kind'] = row['Entity_Kind']
        require(event['event_key'] not in seen, 'duplicate accepted event identity')
        seen.add(event['event_key'])
        coverage = event_coverage(event, logical_date=logical_date, clock=clock)
        if coverage['state'] == 'pending':
            coverage['reason'] = ('normal receipt does not reach event date' if day > as_of else
                                  'normal receipt retains aggregate coverage only; per-event phase/participation proof absent')
        rows.append({'event':event,'format_literal':row['Distance'],'normal_report_status':report.get('status'),
                     'receipt_through_event_date':day <= as_of,'weekly_recap':coverage})
    return {'schema_version':'nordicnumbers.recap-normal-event-projection/v1',
            'sport':'alpine','logical_date':logical_date,'receipt_as_of':str(as_of),
            'whole_week_cutoff_covered':as_of >= week-timedelta(days=1),
            'run_id':run['id'],'run_head_sha':run['head_sha'],'artifact_id':artifact['id'],
            'artifact_sha256':artifact['digest'].removeprefix('sha256:'),
            'normal_report_sha256':digest(members[REPORT]),'accepted_ski_sha':accepted_ski_sha,
            'accepted_schedule_sha256':digest(accepted_schedule),'events':rows,
            'event_complete_count':0,'scope':'event inventory plus normal aggregate receipt; no complete phase/participation proof',
            'no_event_claim':False,'execution_authority':False}
