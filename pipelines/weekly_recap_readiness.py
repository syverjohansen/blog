"""Gate normal weekly recap work; never dispatch, calculate or publish.

The early gate checks receipts and accepted Git metadata. The prepared gate
checks actual cutoff histories before allowing calculation. Published front
matter retains the input key and the normal generator's existing output seal.
"""
from __future__ import annotations
import argparse
import base64
from datetime import date, datetime, timedelta, timezone
import hashlib
import io
import json
import os
from pathlib import Path
import re
import stat
import subprocess
import zipfile

from pipelines.recap_event_coverage import weekly_contract

from pipelines.weekly_recap_publication import (
    SUPPORTED_SPORTS, detect_recap_sports, verify_results_receipts, model_sports, WeeklyRecapError, validate_sport_artifacts, RESULTS_RECEIPTS,
)

REPO = 'syverjohansen/blog'
SCHEMA = 'nordicnumbers.weekly-recap-readiness/v1'
UPSTREAM = {
    'Alpine automatic daily pipeline': 'alpine-site-data-update.yml',
    'Cross-country automatic daily pipeline': 'cross-country-site-data-update.yml',
    'Ski-jumping automatic results pipeline': 'ski-jumping-results-update.yml',
    'Biathlon automatic site-data pipeline': 'biathlon-site-data-update.yml',
}
NC = {'status': 'unsupported', 'reason': 'outside existing four-sport weekly publisher/model contract'}
SHA = re.compile(r'[0-9a-f]{64}')

def require(ok, message):
    if not ok: raise ValueError(message)

def digest(raw): return hashlib.sha256(raw).hexdigest()
def key(value): return digest(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode())
def write(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, indent=2, allow_nan=False)+'\n')

def logical_week(now, requested=''):
    require(now.tzinfo is not None, 'UTC clock authority missing')
    today = now.astimezone(timezone.utc).date()
    monday = today - timedelta(days=today.weekday())
    target = date.fromisoformat(requested) if requested else monday
    require(target.weekday() == 0 and target <= monday, 'logical date must be a current or historical Monday')
    return target

def trusted_event(event, name):
    if name in ('schedule', 'workflow_dispatch'): return True
    if name != 'workflow_run': return False
    run = event.get('workflow_run', {})
    return (run.get('head_repository', {}).get('full_name') == REPO
            and run.get('head_branch') == 'main' and run.get('name') in UPSTREAM
            and run.get('path', '').split('@', 1)[0] == '.github/workflows/'+UPSTREAM[run['name']]
            and run.get('status') == 'completed' and run.get('conclusion') == 'success')

def receipt_semantics(coverage):
    # Execution IDs/proof hashes remain in the retained report, not the content
    # key: a repeated no-op receipt cannot force another calculation.
    from pipelines.recap_identity_coverage import semantics
    return {sport: dict({k: row[k] for k in ('status', 'partial_reason', 'accepted_histories',
            'accepted_schedule_sha256', 'deferred_events') if k in row},
            **({'identity_coverage': semantics(row)} if 'identity_coverage' in row else {}))
            for sport, row in sorted(coverage.get('receipts', {}).items())}



def cutoff_receipt_semantics(coverage):
    # Whole-source history/schedule hashes belong in the early snapshot key.
    # Prepared byte hashes below already bind the actual cutoff inputs; later
    # source rows must not invalidate an unchanged calculation. All full source
    # authority remains in the normal input seal and results receipt verifier.
    from pipelines.recap_identity_coverage import semantics
    return {sport: dict({k: row[k] for k in ('status', 'partial_reason', 'deferred_events') if k in row},
            **({'identity_coverage': semantics(row)} if 'identity_coverage' in row else {}))
            for sport, row in sorted(coverage.get('receipts', {}).items())}


def authenticate_receipts(api, sports, coverage):
    authority={}
    for sport in sports:
        row=coverage.get('receipts',{}).get(sport,{})
        if row.get('status') not in ('success','partial'):continue
        match=re.fullmatch(r'https://github.com/syverjohansen/blog/actions/runs/([1-9][0-9]*)',row.get('run_url',''))
        require(match is not None,'result receipt has no canonical origin')
        run=api.get(f'repos/{REPO}/actions/runs/{match.group(1)}')
        migration=sport=='alpine' and row.get('status')=='partial' and row.get('partial_reason')=='migration_deferred'
        require(run.get('repository',{}).get('full_name')==REPO and run.get('head_repository',{}).get('full_name')==REPO
            and run.get('head_branch')=='main' and run.get('path','').split('@')[0]=='.github/workflows/'+RESULTS_RECEIPTS[sport][0]
            and run.get('status')=='completed' and run.get('conclusion')==('failure' if migration else 'success'),
            'result receipt is not a completed accepted default-branch producer')
        if row.get('attempt'):require(str(run.get('run_attempt'))==row['attempt'],'result receipt attempt changed')
        authority[sport]={k:run.get(k) for k in ('id','run_attempt','head_sha','path','status','conclusion')}
    return authority


def receipt_states(sports, coverage, prepared=None):
    states = {}
    for sport in sports:
        row = coverage.get('receipts', {}).get(sport, {})
        migration = (sport == 'alpine' and row.get('status') == 'partial'
                     and row.get('partial_reason') == 'migration_deferred')
        if row.get('status') != 'success' and not migration:
            states[sport] = {'status': 'blocked', 'reason': 'required receipt missing, pending, failed or unauthenticated'}
        elif prepared is None:
            states[sport] = {'status': 'declared_unavailable' if migration else 'blocked',
                'reason': 'authenticated migration; accepted subset still requires preparation' if migration else 'receipt present; usable cutoff history not yet checked',
                'receipt_ready': True, 'usable_history_checked': False}
        else:
            week = prepared['weekly_coverage'][sport]
            states[sport] = {'status': 'available' if week['status'] == 'available' else 'declared_unavailable',
                'reason': week.get('reason', 'usable accepted cutoff history verified'),
                'usable_history_checked': True, 'accepted_week_rows': week['accepted_rows']}
        if row.get('identity_coverage') is not None:
            from pipelines.recap_identity_coverage import validate
            states[sport]['identity_coverage'] = validate(row['identity_coverage'])
    return states

class GitHub:
    """Read-only, bounded API transport. No dispatch or provider calls."""
    def get(self, endpoint):
        return json.loads(subprocess.check_output(['gh', 'api', endpoint], timeout=45))
    def pages(self, endpoint, field, limit=300):
        out = []; total = None
        for page in range(1, 4):
            d = self.get(endpoint+('&' if '?' in endpoint else '?')+f'per_page=100&page={page}')
            n = d.get('total_count'); rows = d.get(field)
            require(type(n) is int and 0 <= n <= limit and isinstance(rows, list), 'pagination scope unavailable')
            if total is None: total = n
            require(total == n and len(rows) == min(100, total-len(out)), 'pagination changed or incomplete')
            out.extend(rows)
            if len(out) == total:
                require(len({r['id'] for r in out}) == total, 'duplicate API rows')
                return out
        raise ValueError('pagination bound exhausted')
    def content(self, repo, path, revision, metadata=False, optional=False):
        # 404 is the only optional-absence case; never treat an API/permission
        # failure or corrupt body as missing source/no_work.
        cmd=['gh','api',f'repos/{repo}/contents/{path}?ref={revision}']
        r=subprocess.run(cmd, capture_output=True, text=True, timeout=45)
        if r.returncode:
            if optional and 'HTTP 404' in r.stderr: return None
            raise ValueError('accepted source unavailable: '+path)
        d=json.loads(r.stdout)
        require(d.get('type') == 'file' and re.fullmatch('[0-9a-f]{40}', d.get('sha', '')), 'invalid accepted Git file')
        if metadata: return {'blob':d['sha'], 'bytes':d['size']}
        require(d.get('encoding') == 'base64' and d['size'] <= 1024*1024, 'bounded source bytes unavailable')
        b=base64.b64decode(d['content'], validate=False)
        require(len(b)==d['size'] and hashlib.sha1(b'blob '+str(len(b)).encode()+b'\0'+b).hexdigest()==d['sha'], 'Git byte binding differs')
        return b
    def artifact(self, run, week):
        names=self.pages(f'repos/{REPO}/actions/runs/{run["id"]}/artifacts', 'artifacts')
        matches=[a for a in names if re.fullmatch(r'weekly-recap-[0-9]{8}-'+str(run['id']),a['name'])]
        require(len(matches)==1, 'original output receipt missing or ambiguous')
        a=matches[0]
        require(a.get('expired') is False and a.get('workflow_run',{}).get('id')==run['id']
            and a['workflow_run'].get('head_sha')==run['head_sha'] and 0<a['size_in_bytes']<=8*1024*1024
            and re.fullmatch('sha256:[0-9a-f]{64}',a.get('digest','')), 'original artifact authority unavailable')
        b=subprocess.check_output(['gh','api',f'repos/{REPO}/actions/artifacts/{a["id"]}/zip'],timeout=90)
        require(len(b)<=8*1024*1024 and 'sha256:'+digest(b)==a['digest'], 'artifact transport binding')
        with zipfile.ZipFile(io.BytesIO(b)) as archive:
            members=archive.infolist()
            require(len(members)<=200 and len({i.filename for i in members})==len(members) and sum(i.file_size for i in members)<=32*1024*1024, 'archive bound')
            require(all(not Path(i.filename).is_absolute() and '..' not in Path(i.filename).parts and stat.S_IFMT(i.external_attr>>16) in (0,stat.S_IFREG,stat.S_IFDIR) for i in members), 'archive path/type')
            targets=[i for i in members if i.filename=='weekly-recap-json/input-report.json']
            require(len(targets)==1 and targets[0].file_size<=1024*1024, 'original input receipt')
            report=json.loads(archive.read(targets[0]));artifact_day=datetime.strptime(a['name'].split('-')[-2],'%Y%m%d').date()
            require(report.get('logical_date')==artifact_day.isoformat(),'artifact week binding')
            m=report.get('model_inputs', {})
            require(m.get('schema')=='nordicnumbers.weekly-recap-inputs/v2' and key(m.get('bindings'))==m.get('bindings_sha256'), 'original material seal')
            producer=m.get('producer', {})
            require(producer.get('repo')==REPO and producer.get('run_id')==str(run['id']) and producer.get('run_attempt')==str(run['run_attempt']) and producer.get('blog_revision')==run['head_sha'] and producer.get('mode')=='generation' and producer.get('ski_repo')=='syverjohansen/ski' and re.fullmatch('[0-9a-f]{40}',producer.get('ski_revision','')), 'original generation authority')
            seal=m.get('seal')
            if seal is None:return report
            require(isinstance(seal,dict) and seal.get('status')=='generated_validated', 'invalid generated seal')
            modeled=model_sports(report,tuple(report['intended_sports']))
            from pipelines.weekly_recap_standings import expected_artifacts
            availability=m['bindings'].get('optional_standings')
            if availability is not None:
                require(availability['logical_date']==artifact_day.isoformat(),'standings receipt week differs')
            expected=expected_artifacts(modeled,availability)
            require(set(seal.get('artifact_sha256',{}))==expected,'incomplete generated seal')
            for name,h in seal['artifact_sha256'].items():
                require(SHA.fullmatch(h) and name in expected, 'output seal scope')
                raw=archive.read('weekly-recap-json/'+name)
                require(digest(raw)==h, 'original output bytes differ')
                if name=='alpine/standings-availability.json':
                    require(json.loads(raw)==availability,'standings output receipt differs from bound input')
            return report

def snapshot(api, revision, sports):
    roles={}
    for sport in sports:
        prefix=f'elo/python/{SUPPORTED_SPORTS[sport]}/polars/'
        for name in ('races.csv','elevation.csv','fis_identity_aliases.csv','men_chrono.csv','ladies_chrono.csv'):
            relative=('relay/excel365/' if sport=='skijump' and name.endswith('_chrono.csv') else 'excel365/')+name
            roles[sport+'/'+name]=api.content('syverjohansen/ski',prefix+relative,revision,metadata=True,optional=name in ('elevation.csv','fis_identity_aliases.csv'))
    return roles

def marker(post):
    if post is None: return None
    text=post.decode()
    fields={k:v for k,v in re.findall(r'^(recap_[a-z_]+):\s*(\S+)\s*$',text,re.M)}
    if not fields:return {'untracked':True}
    return fields

def published(api, blog_revision, week, snapshot_key=None, input_key=None, expected_hashes=None):
    post=api.content(REPO,f'content/post/weekly-recap/{week:%Y%m%d}.md',blog_revision,optional=True)
    m=marker(post)
    if m is None:return False
    if m.get('untracked') and expected_hashes is None:return False
    if not m.get('untracked'):require(SHA.fullmatch(m.get('recap_snapshot_key','')) and SHA.fullmatch(m.get('recap_input_key','')),'published content key invalid')
    require(re.search(r'^draft:\s*false\s*$',post.decode(),re.M) and f'date: {week.isoformat()}' in post.decode(), 'publication week/draft differs')
    if expected_hashes is None:
        expected=m.get('recap_snapshot_key') if snapshot_key is not None else m.get('recap_input_key')
        if expected != (snapshot_key if snapshot_key is not None else input_key):return False
        hashes=json.loads(base64.b64decode(m['recap_output_seal'],validate=True))
    else:hashes=expected_hashes
    require(isinstance(hashes,dict) and hashes, 'published output seal missing')
    modeled={name.split('/')[0] for name in hashes}
    from pipelines.weekly_recap_standings import expected_artifacts, validate_availability
    availability=None
    if 'alpine/standings-availability.json' in hashes:
        raw=api.content(REPO,f'data/alpine/drafts/weekly-recap/{week:%Y%m%d}/standings-availability.json',blog_revision)
        require(digest(raw)==hashes['alpine/standings-availability.json'],'published standings coverage changed')
        availability=validate_availability(json.loads(raw))
        require(availability['logical_date']==week.isoformat(),'published standings week differs')
    expected=expected_artifacts(modeled,availability)
    require(set(hashes)==expected,'incomplete published output seal')
    refs=re.findall(r'\{\{<\s*([\w-]+)/datatable\s+"([^"]+)"\s*>\}\}',post.decode())
    required=[(s,f'{s}/drafts/weekly-recap/{week:%Y%m%d}/{g}_{k}') for s in sorted(modeled) for g in ('men','ladies') for k in ('elo_change','standings_predictions','magic_numbers') if f'{s}/{g}_{k}.json' in expected]
    require(refs==required,'published modeled table coverage differs')
    for name,h in hashes.items():
        require(SHA.fullmatch(h) and name in expected, 'published output scope')
        sport,file=name.split('/')
        raw=api.content(REPO,f'data/{sport}/drafts/weekly-recap/{week:%Y%m%d}/{file}',blog_revision)
        require(digest(raw)==h, 'accepted publication output changed')
    return True

def prepared_key(root, report):
    intended=tuple(report['intended_sports']);modeled=model_sports(report,intended,allow_empty=True)
    files={}
    for sport in modeled:
        for name in ('races.csv','elevation.csv','fis_identity_aliases.csv','men_chrono.csv','ladies_chrono.csv'):
            p=root/sport/name
            require(not p.is_symlink(), 'unsafe prepared file')
            if name in ('races.csv','men_chrono.csv','ladies_chrono.csv'):require(p.is_file(),'missing accepted cutoff input')
            files[sport+'/'+name]=digest(p.read_bytes()) if p.is_file() else None
    return key({'logical_date':report['logical_date'],'files':files,'receipts':cutoff_receipt_semantics(report['results_coverage']),
        'weekly':report['weekly_coverage'],'modeled':modeled})


def original_input_key(report):
    """Derive the same key from an authenticated pre-controller input seal."""
    modeled=model_sports(report,tuple(report['intended_sports']))
    bound=report['model_inputs']['bindings'];files={}
    for sport in modeled:
        for name in ('races.csv','elevation.csv','fis_identity_aliases.csv','men_chrono.csv','ladies_chrono.csv'):
            item=bound['data'][sport+'/'+name]
            files[sport+'/'+name]=item.get('sha256')
            require(files[sport+'/'+name] is None or SHA.fullmatch(files[sport+'/'+name]),'original input file hash')
    return key({'logical_date':report['logical_date'],'files':files,'receipts':cutoff_receipt_semantics(report['results_coverage']),
        'weekly':report['weekly_coverage'],'modeled':modeled})


def attempt_plan(records, input_key, coverage):
    same=[r for r in records if r.get('input_key')==input_key]
    # No unsealed failed calculation may be retried automatically. Publication
    # recovery is allowed only from the normal generator's actual output seal.
    for r in same:
        if r.get('generation_started'):
            if r.get('sealed') and r.get('coverage')==coverage:
                return {'action':'recover','reuse_run_id':str(r['run_id'])}
            return {'action':'blocked','reason':'calculation already attempted; sealed compatible recovery unavailable'}
    return {'action':'generate','reuse_run_id':''}

def attempts(api, week, current_run):
    discovery=(datetime.now(timezone.utc).date()-timedelta(days=7)).isoformat()
    runs=api.pages(f'repos/{REPO}/actions/workflows/weekly-recap.yml/runs?created=>={discovery}', 'workflow_runs')
    rows=[]
    for r in runs:
        if str(r['id'])==current_run:continue
        require(r.get('repository',{}).get('full_name')==REPO and r.get('path','').split('@')[0]=='.github/workflows/weekly-recap.yml' and 'head_branch' in r and r.get('head_repository',{}).get('full_name'), 'previous workflow scope unavailable')
        if r['head_branch']!='main' or r['head_repository']['full_name']!=REPO or r.get('event') not in ('schedule','workflow_dispatch','workflow_run'):continue
        jobs=api.pages(f'repos/{REPO}/actions/runs/{r["id"]}/attempts/{r["run_attempt"]}/jobs','jobs')
        steps=[s for job in jobs for s in job.get('steps',[])]
        started=any(s.get('name')=='Generate and validate per-sport recap artifacts' and s.get('started_at') and s.get('conclusion')!='skipped' for s in steps)
        if not started:continue
        # Durable phase-two receipt is tiny, in the existing output artifact's
        # input report; missing scope is a hold, never permission to calculate.
        report=api.artifact(r,week)
        if report.get('logical_date')!=week.isoformat():continue
        ready=report.get('recap_readiness',{})
        actual_key=original_input_key(report)
        if ready:require(ready.get('input_key')==actual_key,'prior readiness/input hash mismatch')
        seal=report['model_inputs'].get('seal')
        rows.append({'run_id':r['id'],'input_key':actual_key,'generation_started':True,
                     'sealed':isinstance(seal,dict),'hashes':seal['artifact_sha256'] if seal else None,'coverage':report['results_coverage']})
    return rows


def normal_event_projector(api, ski_revision, week, ski_root=None):
    """Observe Alpine calendars and published SJ intake without phase inference.

    Raw intake acceptance is separate from normal usable rated-history checks.
    Missing phase context stays pending; Mixed/team is never certified here.
    """
    from pipelines import recap_receipt_projection as projection
    def collect(sport, run, artifact):
        if sport == 'skijump' and ski_root is not None:
            from pipelines.recap_identity_coverage import normal_sj_coverage, validate_normal_origin
            require(type(artifact.get('size_in_bytes')) is int and
                    0 < artifact['size_in_bytes'] <= 64*1024*1024, 'normal intake artifact exceeds bound')
            validate_normal_origin(run, artifact, week)
            raw=subprocess.check_output(['gh','api',f'repos/{REPO}/actions/artifacts/{artifact["id"]}/zip'],timeout=90)
            require(len(raw)<=64*1024*1024,'normal intake transport exceeds bound')
            value=normal_sj_coverage(raw=raw,run=run,artifact=artifact,week=week,
                ski_repository=Path(ski_root).resolve().parents[1],ski_revision=ski_revision)
            return {'identity_coverage':value} if value is not None else None
        if sport != 'alpine':
            return None  # No per-event coverage claim for other sport adapters.
        projection.validate_origin(run, artifact)
        require(artifact.get('expired') is False and re.fullmatch('sha256:[0-9a-f]{64}',artifact.get('digest','')), 'normal event artifact authority unavailable')
        if not (type(artifact.get('size_in_bytes')) is int and 0 < artifact['size_in_bytes'] <= 64*1024*1024):
            return {'status':'pending','reason':'normal event artifact exceeds bounded reader','events':None,'no_event_claim':False}
        raw=subprocess.check_output(['gh','api',f'repos/{REPO}/actions/artifacts/{artifact["id"]}/zip'],timeout=90)
        require(len(raw)<=64*1024*1024,'normal event artifact transport exceeds bound')
        if ski_root is not None:
            from pipelines.recap_identity_coverage import normal_alpine_coverage
            identity=normal_alpine_coverage(raw=raw,run=run,artifact=artifact,week=week,
                ski_repository=Path(ski_root).resolve().parents[1],ski_revision=ski_revision)
            if identity is not None:
                return {'identity_coverage':identity}
        try:
            members=projection.receipt_members(raw, artifact)
        except projection.ProjectionUnavailable as exc:
            return {'status':'pending','reason':str(exc),'events':None,'no_event_claim':False}
        accepted=api.content('syverjohansen/ski','elo/python/alpine/polars/excel365/races.csv',ski_revision)
        try:
            return projection.normal_alpine_projection(members=members,run=run,artifact=artifact,
                accepted_schedule=accepted,accepted_ski_sha=ski_revision,logical_date=week.isoformat(),
                clock=datetime.now(timezone.utc).isoformat())
        except projection.ProjectionUnavailable as exc:
            return {'status':'pending','reason':str(exc),'events':None,'no_event_claim':False}
    return collect

def report_base(week):
    return {'schema_id':SCHEMA,'logical_date':week.isoformat(),'cutoff':str(week-timedelta(days=1)),
        'timezone':'UTC','product_coverage':weekly_contract(week),'excluded_sports':{'nordic-combined':NC},'market':'optional; no acquisition or odds prerequisite; existing qualified settled-field renderer only',
        'source_selection':'one immutable accepted Ski snapshot, never per-sport mixed commits'}

def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('phase',choices=('early','prepared','stamp'));p.add_argument('--preflight-only',action='store_true')
    for name in ('ski-root','prepared-root','input-report','results-report','report','post'):p.add_argument('--'+name,type=Path)
    for name in ('logical-date','ski-revision','blog-revision','run-id','reuse-run-id'):p.add_argument('--'+name,default='')
    a=p.parse_args();week=logical_week(datetime.now(timezone.utc),a.logical_date);out=report_base(week);api=GitHub()
    if a.phase!='stamp':
        require(re.fullmatch('[0-9a-f]{40}',a.ski_revision) and re.fullmatch('[0-9a-f]{40}',a.blog_revision),'exact accepted sources required')
        out.update(accepted_ski_revision=a.ski_revision,accepted_blog_revision=a.blog_revision)
    try:
        if a.phase=='early':
            event=json.loads(Path(os.environ['GITHUB_EVENT_PATH']).read_text())
            name=os.environ['GITHUB_EVENT_NAME']
            if name=='workflow_run':
                seed=event.get('workflow_run',{})
                if seed.get('head_repository',{}).get('full_name')==REPO and seed.get('head_branch')=='main' and seed.get('name') in UPSTREAM and type(seed.get('id')) is int:
                    observed=api.get(f'repos/{REPO}/actions/runs/{seed["id"]}')
                    require(all(observed.get(k)==seed.get(k) for k in ('id','head_sha','head_branch','name','conclusion')),'upstream event/run identity changed')
                    event={'workflow_run':observed}
            if not trusted_event(event,name):out.update(status='ignored_untrusted_event',action='stop')
            else:
                sports=tuple(s.content_name for s in detect_recap_sports(a.ski_root,week));out['intended_sports']=sports
                if not sports:out.update(status='no_work_verified_calendars',action='prepare' if a.preflight_only else 'stop')
                else:
                    try:verify_results_receipts(REPO,week,sports,a.results_report,event_projector=normal_event_projector(api,a.ski_revision,week,a.ski_root))
                    except RuntimeError:pass
                    coverage=json.loads(a.results_report.read_text());out['receipt_authority']=authenticate_receipts(api,sports,coverage);out['sports']=receipt_states(sports,coverage)
                    ready=all(r.get('receipt_ready') for r in out['sports'].values())
                    if not ready:out.update(status='blocked_results',action='stop')
                    else:
                        fingerprint=key({'week':week.isoformat(),'roles':snapshot(api,a.ski_revision,sports),'receipts':receipt_semantics(coverage)})
                        out['snapshot_key']=fingerprint
                        done=False if a.preflight_only else published(api,a.blog_revision,week,snapshot_key=fingerprint)
                        out.update(status='already_published_verified' if done else 'awaiting_usable_history_check',action='stop' if done else 'prepare')
        elif a.phase=='prepared':
            early=json.loads(a.report.read_text());report=json.loads(a.input_report.read_text());coverage=json.loads(a.results_report.read_text())
            require(report['results_coverage']==coverage and report['logical_date']==week.isoformat(),'prepared coverage mismatch')
            out['receipt_authority']=authenticate_receipts(api,report['intended_sports'],coverage)
            fingerprint=prepared_key(a.prepared_root,report);out.update(snapshot_key=early['snapshot_key'],input_key=fingerprint,sports=receipt_states(report['intended_sports'],coverage,report))
            if not model_sports(report,tuple(report['intended_sports']),allow_empty=True):
                out.update(status='declared_unavailable_identity_pending',action='stop')
            elif published(api,a.blog_revision,week,input_key=fingerprint):out.update(status='already_published_verified',action='stop')
            else:
                prior=attempts(api,week,a.run_id)
                current=api.content(REPO,f'content/post/weekly-recap/{week:%Y%m%d}.md',a.blog_revision,optional=True)
                current_marker=marker(current)
                base_valid=current is None
                if current_marker and not current_marker.get('untracked'):
                    base_valid=published(api,a.blog_revision,week,input_key=current_marker.get('recap_input_key'))
                legacy_same=False
                if current_marker and current_marker.get('untracked'):
                    for record in prior:
                        if record.get('sealed') and record.get('hashes'):
                            try:matches=published(api,a.blog_revision,week,expected_hashes=record['hashes'])
                            except ValueError:matches=False
                            base_valid=base_valid or matches
                            legacy_same=legacy_same or (matches and record['input_key']==fingerprint)
                require(base_valid,'existing recap has no matching accepted original seal; no automatic overwrite')
                if legacy_same:out.update(status='already_published_original_seal_verified',action='stop')
                else:
                    out.update(attempt_plan(prior,fingerprint,coverage))
                    out['status']='blocked_previous_calculation' if out['action']=='blocked' else 'ready_'+out['action']
            if a.reuse_run_id:require(out.get('reuse_run_id')==a.reuse_run_id,'requested recovery differs from authenticated plan')
            if out['action']=='recover':require(week==logical_week(datetime.now(timezone.utc)),'existing recovery supports current UTC week only')
            report['recap_readiness']={'input_key':fingerprint,'snapshot_key':early['snapshot_key']};write(a.input_report,report)
        else:
            report=json.loads(a.input_report.read_text());ready=report['recap_readiness'];m=report['model_inputs']
            require((isinstance(m.get('seal'),dict) and m['seal'].get('status')=='generated_validated') or (m['producer']['mode']=='comparison' and a.reuse_run_id),'unsealed publication')
            # Recovery validates/copies exact hashes before normal publication.
            hashes=m['seal']['artifact_sha256'] if m['seal'] else json.loads((a.input_report.parent/'recovery-report.json').read_text())['artifact_sha256']
            modeled=model_sports(report,tuple(report['intended_sports']))
            validated={f'{sport}/{path.name}':digest(path.read_bytes()) for sport in modeled for path in validate_sport_artifacts(a.input_report.parent,sport)}
            require(hashes==validated,'publication outputs differ from original normal seal')
            text=a.post.read_text();require(text.startswith('---\n'),'front matter missing')
            fields={'recap_input_key':ready['input_key'],'recap_snapshot_key':ready['snapshot_key'],'recap_output_seal':base64.b64encode(json.dumps(hashes,sort_keys=True,separators=(',',':')).encode()).decode()}
            require(not re.search(r'^recap_(input_key|snapshot_key|output_seal):',text,re.M),'duplicate publication stamp')
            a.post.write_text('---\n'+''.join(k+': '+v+'\n' for k,v in fields.items())+text[4:]);out.update(status='stamped_normal_output_seal',action='publish')
    except (ValueError,KeyError,TypeError,OSError,WeeklyRecapError,zipfile.BadZipFile,subprocess.SubprocessError) as exc:
        out.update(status='blocked_invalid_or_unavailable_evidence',action='stop',reason=str(exc))
    # Readiness success is not generated output, publication or a live GET.
    out['lifecycle'] = (
        'no_event' if out['status']=='no_work_verified_calendars' else
        'published' if out['status'] in ('already_published_verified','already_published_original_seal_verified') else
        'generated' if out['status']=='stamped_normal_output_seal' else 'not_generated')
    out['live_verified'] = False
    write(a.report,out)
    outputs={'should_prepare':str(out['action']=='prepare').lower(),'should_calculate':str(out['action'] in ('generate','recover')).lower(),'reuse_run_id':out.get('reuse_run_id',''),'logical_date':week.isoformat(),'status':out['status']}
    if os.environ.get('GITHUB_OUTPUT'):
        with open(os.environ['GITHUB_OUTPUT'],'a') as f:f.writelines(f'{k}={v}\n' for k,v in outputs.items())
    if os.environ.get('GITHUB_STEP_SUMMARY'):
        with open(os.environ['GITHUB_STEP_SUMMARY'],'a') as f:f.write('### Weekly recap readiness: '+out['status']+'\n\n'+json.dumps(out,indent=2)+'\n\nThis readiness result is not publication success.\n')
    print(json.dumps(out))
    # Genuine evidence corruption is red; a not-yet-ready dependency is retained
    # explicitly but is not a calculation failure or a fictitious no_work.
    return 1 if out['status'] in ('blocked_invalid_or_unavailable_evidence','blocked_previous_calculation') else 0

if __name__=='__main__':raise SystemExit(main())
