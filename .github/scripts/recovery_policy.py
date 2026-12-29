"""Failure-aware decisions and durable state; no dispatch or publication authority."""
from copy import deepcopy
from datetime import datetime, timezone
import hashlib
import json
import re

SCHEMA = 'nordicnumbers.release-recovery/v2'
MARKER = '<!-- daily-release-recovery-state:v2 -->'
STOP_CLASSES = {'runtime_defect', 'code_defect', 'schema_defect', 'identity_mismatch',
                'invalid_source', 'source_unavailable', 'schedule_history_boundary_pending', 'unknown_failure', 'result_observation_conflict'}
WAIT_CLASSES = {'not_final'}


def checked_attempts(rows):
    if not isinstance(rows, dict):
        raise ValueError('invalid persisted recovery attempts')
    for key, row in rows.items():
        if (not isinstance(key, str) or not isinstance(row, dict)
                or type(row.get('count')) is not int or row['count'] < 0):
            raise ValueError('invalid persisted recovery counter')
        if row.get('at'):
            datetime.fromisoformat(row['at'].replace('Z', '+00:00'))
    return rows


def load_state(document, day, legacy=None):
    """Migrate by max(count), never by resetting an exhausted legacy record."""
    if document is None:
        document = {'schema_id':SCHEMA, 'ledger':{}, 'holds':{}}
    if (document.get('schema_id') != SCHEMA or not isinstance(document.get('ledger'),dict)
            or not isinstance(document.get('holds'),dict)):
        raise ValueError('invalid durable recovery state')
    state=deepcopy(document); prefix=str(day)+'|'
    if not isinstance(state.setdefault('qualified_successes',{}),dict):
        raise ValueError('invalid persisted workflow qualifications')
    if state.get('alert_date') != str(day):
        state['alert_digest']=''
    state['alert_date']=str(day)
    checked_attempts(state['ledger'])
    state.update(date=str(day), attempts={k[len(prefix):]:deepcopy(v)
        for k,v in state['ledger'].items() if k.startswith(prefix)})
    if legacy is not None:
        if legacy.get('date') != str(day):
            raise ValueError('legacy recovery date differs')
        for key, row in checked_attempts(legacy.get('attempts')).items():
            if row['count'] > state['attempts'].get(key,{}).get('count',-1):
                state['attempts'][key]=deepcopy(row)
        state['alert_digest']=legacy.get('alert_digest',state.get('alert_digest',''))
    return state


def store_state(state, day):
    if state.get('date') != str(day):
        raise ValueError('recovery target date differs')
    result=deepcopy(state)
    for key, row in checked_attempts(state['attempts']).items():
        target=str(day)+'|'+key; old=result['ledger'].get(target,{})
        if row['count'] < old.get('count',0):
            raise ValueError('recovery counter cannot decrease')
        result['ledger'][target]=deepcopy(row)
    result.pop('attempts',None);result.pop('date',None);result.pop('_legacy_migration',None)
    if len(result['ledger']) > 512 or len(json.dumps(result).encode()) > 58000:
        raise ValueError('durable recovery state capacity reached; refusing eviction/reset')
    return result


def failure_class(fact):
    if fact.get('status') == 'not_final':
        return 'not_final' if (fact.get('evidence_authenticated') is True
                               and fact.get('context_matched') is True) else 'unknown_failure'
    if fact.get('status') == 'unavailable':
        return 'source_unavailable'
    if fact.get('status') in {None,'missing'}:
        return 'missing'
    value=fact.get('failure_class')
    if value == 'not_final' and fact.get('context_matched') is not True:
        return 'unknown_failure'
    if value in STOP_CLASSES | WAIT_CLASSES | {'transient_transport'} and fact.get('evidence_authenticated') is True:
        return value
    return 'unknown_failure'


def _ordering(value):
    """A terminal GitHub run/attempt bound; malformed/legacy metadata cannot clear."""
    if not isinstance(value,dict):
        return None
    run_id=value.get('run_id');attempt=value.get('run_attempt')
    if (not isinstance(run_id,str) or not re.fullmatch('[1-9][0-9]*',run_id)
            or type(attempt) is not int or attempt < 1):
        return None
    try:
        created=datetime.fromisoformat(value['created_at'].replace('Z','+00:00'))
        terminal=datetime.fromisoformat(value['completed_at'].replace('Z','+00:00'))
        if created.tzinfo is None or terminal.tzinfo is None or terminal < created:
            return None
    except (KeyError,TypeError,ValueError,AttributeError):
        return None
    return dict(run_id=run_id,run_attempt=attempt,
                created_at=created.astimezone(timezone.utc).isoformat(),
                completed_at=terminal.astimezone(timezone.utc).isoformat())


def _after(success, failure):
    success=_ordering(success);failure=_ordering(failure)
    if success is None or failure is None:
        return False
    if success['run_id']==failure['run_id']:
        return (success['run_attempt']>failure['run_attempt']
                and success['created_at']==failure['created_at']
                and success['completed_at']>failure['completed_at'])
    return (int(success['run_id'])>int(failure['run_id'])
            and success['created_at']>failure['completed_at'])


def observe_failure(state, workflow, fact):
    """Clear only ordered, exercised defects; old receipts never erase new holds."""
    order=(_ordering(fact) if fact.get('evidence_authenticated') is True
           and fact.get('terminal') is True and fact.get('workflow',workflow)==workflow else None)
    holds=state.setdefault('holds',{});old=holds.get(workflow)
    if fact.get('job_status',fact.get('status')) == 'success':
        # A new run/attempt must be provably after the held failure. A no-op,
        # older cutoff artifact or missing ordering remains unqualified.
        if (old and order and fact.get('evidence_authenticated') is True
                and old.get('failed_steps')
                and set(old['failed_steps']) <= set(fact.get('successful_steps',[]))
                and _after(order,old.get('ordering'))):
            state.setdefault('qualified_successes',{})[workflow]={
                'ordering':order,'qualified_steps':sorted(set(old['failed_steps'])),
                'run_url':fact.get('run_url'),'head_sha':fact.get('head_sha')}
            holds.pop(workflow)
        return
    category=failure_class(fact)
    if category not in STOP_CLASSES or category == 'source_unavailable':
        return
    failed=sorted(set(fact.get('failed_steps') or []))
    resolved=state.get('qualified_successes',{}).get(workflow,{})
    if (failed and order and _after(resolved.get('ordering'),order)
            and set(failed)<=set(resolved.get('qualified_steps',[]))):
        return  # An old cutoff artifact cannot resurrect an exercised resolution.
    fields=('run_url','head_sha','failed_steps','run_id','run_attempt','created_at','completed_at')
    material={k:fact.get(k) for k in fields}
    if old:
        failed=sorted(set(failed)|set(old.get('failed_steps') or []))
        previous=_ordering(old.get('ordering'))
        if previous is not None and order is not None:
            if (order['completed_at'],int(order['run_id']),order['run_attempt']) <= (previous['completed_at'],int(previous['run_id']),previous['run_attempt']):
                material={k:old.get(k) for k in fields};order=previous;category=old['failure_class']
        else:
            order=None  # Unknown chronology cannot be upgraded by guessing.
    material.update(failed_steps=failed,ordering=order,failure_class=category)
    fingerprint=hashlib.sha256(json.dumps(material,sort_keys=True).encode()).hexdigest()
    holds[workflow]=dict(material,fingerprint=fingerprint)


def decision(state, workflow, key, fact, policy):
    category=failure_class(fact)
    if category in WAIT_CLASSES:
        return 'waiting_for_results', category
    hold=state.get('holds',{}).get(workflow)
    if hold or category in STOP_CLASSES:
        return 'blocked', (hold or {}).get('failure_class',category)
    count=state.get('attempts',{}).get(key,{}).get('count',0)
    # An unobserved/uncertain first POST never permits a second blind dispatch.
    limit=policy['max_recoveries'] if category=='transient_transport' else 1
    if count >= limit:
        return 'blocked', 'automatic_recovery_exhausted'
    old=state.get('attempts',{}).get(key,{})
    if old.get('dispatch_state') in {'pending','accepted'}:
        # A cooldown or a new supervisor invocation is not proof that an
        # uncertain POST failed. Require a genuinely later matching run receipt.
        observed=fact.get('run_id')
        created=fact.get('created_at')
        fresh=(observed is not None and observed != old.get('preceding_run_id')
               and created is not None and old.get('at') is not None
               and datetime.fromisoformat(created.replace('Z','+00:00'))
                   > datetime.fromisoformat(old['at'].replace('Z','+00:00')))
        if not fresh:
            return 'blocked', 'awaiting_new_run_receipt'
    return 'retry', category


def product_outcome(*, required, committed, public, pending=False, blocked=False, failed=False,
                    already_published=False, live_verified=None):
    """Generated/committed/deployed/live are distinct; never infer a model from green."""
    if not required:
        outcome='no_event'
    elif committed:
        outcome='already_published' if already_published else 'published'
    elif blocked:
        outcome='blocked'
    elif failed:
        outcome='failed'
    else:
        outcome='waiting_for_results' if pending else 'pending'
    return {'outcome':outcome,'required':bool(required), 'stages':{
        'generated':None,'exported':None,'committed':bool(committed),
        'deployed':True if public else None,'live_verified':live_verified},
        'waiting_for_results':bool(pending and not committed)}


def alpine_pending_hint(raw, artifact):
    """Read only the existing normal root report, never history/model members.

    Positive pending hints restrict recovery. They do not authenticate provider
    finality, admission or a scientific component; exact producer binding is a
    separate adapter contract.
    """
    import io
    import re
    import stat
    import zipfile
    from pathlib import PurePosixPath
    expected=artifact.get('digest','')
    if (not re.fullmatch('sha256:[0-9a-f]{64}',expected)
            or hashlib.sha256(raw).hexdigest() != expected.removeprefix('sha256:')
            or len(raw) != artifact.get('size_in_bytes')):
        raise ValueError('normal Alpine artifact digest/length differs')
    with zipfile.ZipFile(io.BytesIO(raw)) as archive:
        infos=archive.infolist();names=[p.filename for p in infos]
        if len(names)>8192:
            return {'pending':True,'reason':'normal Alpine archive member bound exceeded'}
        if len(names)!=len(set(names)) or any(PurePosixPath(n).is_absolute() or '..' in PurePosixPath(n).parts or '\\' in n for n in names):
            raise ValueError('normal Alpine archive paths/duplicates invalid')
        name='alpine-results-update/report.json'
        if name not in names:
            return {'pending':True,'reason':'normal Alpine root report unavailable'}
        info=archive.getinfo(name)
        if info.file_size>512*1024:
            return {'pending':True,'reason':'normal Alpine root report exceeds bounded reader'}
        if info.flag_bits&1 or stat.S_IFMT(info.external_attr>>16) not in (0,stat.S_IFREG):
            raise ValueError('normal Alpine root report is not a plain file')
        body=archive.read(info);report=json.loads(body)
    if not isinstance(report,dict):
        raise ValueError('normal Alpine root report schema invalid')
    for key in ('provider_rating_pending','calendar_promotion_ready'):
        if key in report and type(report[key]) is not bool:
            raise ValueError('normal Alpine pending hint type invalid')
    if 'source_pending_race_count' in report and (type(report['source_pending_race_count']) is not int or report['source_pending_race_count']<0):
        raise ValueError('normal Alpine pending count invalid')
    source_conflict = report.get('status') == 'source_result_pending'
    if source_conflict and (report.get('schema_version') != 'nordicnumbers.alpine-results-update/v1'
            or report.get('failure_class') != 'result_observation_conflict'
            or not re.fullmatch('[0-9a-f]{64}', report.get('registry_intake_sha256', ''))):
        raise ValueError('normal Alpine source-result pending type differs')
    pending=(source_conflict or report.get('provider_rating_pending') is True
             or report.get('calendar_promotion_ready') is False
             or report.get('source_pending_race_count',0)>0
             or report.get('status')=='waiting_for_results')
    result = {'pending':pending,
            'reason':'source outcomes conflict; accepted complete source required' if source_conflict else
                'producer reports held inputs; qualified provider/context adapter required' if pending else None,
            'report_sha256':hashlib.sha256(body).hexdigest(),
            'artifact_sha256':expected.removeprefix('sha256:'),
            'hints':{key:report[key] for key in ('provider_rating_pending','calendar_promotion_ready','source_pending_race_count') if key in report}}
    if source_conflict:
        result['failure_class'] = 'result_observation_conflict'
    return result
