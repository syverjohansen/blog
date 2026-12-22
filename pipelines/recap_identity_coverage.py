"""Recap-only view of authenticated accepted raw intake, never rating authority."""
from datetime import date, timedelta
import json
import re
from pathlib import Path
import tempfile

SCHEMA = 'nordicnumbers.recap-identity-coverage/v1'
REASONS = {'identity_pending', 'canonical_metadata_pending',
           'canonical_consumer_namespace_pending', 'coupled_rating_season_pending'}


def require(ok, message):
    if not ok:
        raise ValueError(message)


def validate(value):
    require(isinstance(value, dict) and value.get('schema_version') == SCHEMA
            and value.get('raw_state') == 'accepted'
            and value.get('phase_context_certified') is False,
            'invalid accepted recap identity coverage')
    require(all(re.fullmatch('[0-9a-f]{64}', value.get(k, '')) for k in
                ('source_report_sha256','publication_sha256'))
            and re.fullmatch('[0-9a-f]{40}', value.get('accepted_ski_commit','')),
            'accepted intake provenance missing')
    require(type(value.get('reported_global_rated_rows')) is int
            and value['reported_global_rated_rows'] >= 0
            and isinstance(value.get('accepted_history_products'), list),
            'accepted rating product scope missing')
    day = date.fromisoformat(value['logical_date'])
    require(value['cutoff'] == str(day-timedelta(days=1)), 'identity coverage cutoff differs')
    events = value['events']
    require(isinstance(events, list) and len({e['source_event_key'] for e in events}) == len(events),
            'duplicate identity coverage event')
    for e in events:
        key = json.loads(e['source_event_key'])
        require(isinstance(key, list) and len(key) == 7 and key[0] == 'JP'
                and (key[1], key[2], key[6]) == (e['date'], e['sex'], e['source_native_id'])
                and key[5] == e['source_event_kind']
                and (key[5] != 'team' or e['support'] == 'unsupported'),
                'source identity coverage key/context differs')
        require(str(day-timedelta(days=7)) <= e['date'] < str(day)
                and e['sex'] in {'M', 'L', 'Mixed'}
                and e['support'] in {'pending', 'unsupported'}
                and (e['sex'] != 'Mixed' or e['support'] == 'unsupported')
                and type(e['raw_count']) is int and e['raw_count'] > 0
                and (e['withheld_reason'] in REASONS or e['withheld_reason'] is None),
                'invalid identity coverage event')
    return value


def pending(receipt):
    value = receipt.get('identity_coverage')
    if value is None:
        return None
    value = validate(value)
    return value if any(e['withheld_reason'] is not None for e in value['events']) else None


def semantics(receipt):
    value = receipt.get('identity_coverage')
    if value is None:
        return None
    value = validate(value)
    # Execution/global-queue/report hashes do not create numerical refreshes.
    # Actual cutoff histories are bound independently by the existing key/seal.
    return {'events': value['events']}


def project(observed, week):
    require(observed.get('role') == 'result_history_update_observation'
            and observed.get('accepted_ski_commit')
            and observed.get('publication_sha256')
            and type(observed.get('rated_accepted_rows')) is int,
            'candidate intake is not accepted recap coverage')
    start = str(week-timedelta(days=7))
    events = []
    for event in observed['events']:
        if not start <= event['race_date'] < str(week):
            continue
        require(event['raw_state'] == 'accepted' and event['complete_context'] is None,
                'intake observation cannot certify phase completeness')
        events.append({
            'source_event_key': event['source_event_key'], 'date': event['race_date'],
            'sex': event['sex'], 'source_native_id': event['source_native_id'],
            'support': event['support'], 'source_event_kind': event['source_event_kind'],
            'raw_count': event['raw_count'], 'withheld_reason': event['withheld_reason'],
        })
    result = dict(schema_version=SCHEMA, logical_date=str(week),
        cutoff=str(week-timedelta(days=1)), raw_state='accepted',
        phase_context_certified=False, events=sorted(events, key=lambda e:e['source_event_key']),
        source_report_sha256=observed['source_report_sha256'],
        publication_sha256=observed['publication_sha256'],
        accepted_ski_commit=observed['accepted_ski_commit'],
        reported_global_rated_rows=observed['rated_accepted_rows'],
        accepted_history_products=observed['reported_history_products'])
    return validate(result)


def validate_normal_origin(run, artifact, week):
    from pipelines import result_intake_transport as transport
    cutoff = str(week-timedelta(days=1))
    value = dict(schema_version=transport.SCHEMA, repository='syverjohansen/blog',
        run_id=str(run['id']), head_sha=run['head_sha'], workflow_path=transport.WORKFLOW,
        cutoff=cutoff, artifact_id=str(artifact['id']), artifact_name=artifact['name'],
        archive_sha256=artifact['digest'].removeprefix('sha256:'),
        publication_sha256=None, producer_contract_sha256=transport.CONTRACT)
    transport.selection(json.dumps(value), value['repository'])
    transport.validate_github(value, run, artifact)
    require(run.get('head_branch') == 'main', 'normal recap requires main producer')
    return value


def normal_sj_coverage(*, raw, run, artifact, week, ski_repository, ski_revision):
    """Reuse shared transport/observer on the exact normal-selected artifact."""
    from pipelines import result_intake_transport as transport
    from pipelines.result_intake_observation import observe_result_intake
    value = validate_normal_origin(run, artifact, week)
    cutoff = str(week-timedelta(days=1))
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory)/'normal.zip'; path.write_bytes(raw)
        members = transport.selected_members(path, value['archive_sha256'])
    if members is None:
        return None  # A no-gap normal success makes no new identity claim.
    observed = observe_result_intake(report_raw=members['report'],
        report_sha256=transport.digest(members['report']), expected_cutoff=cutoff,
        publication_raw=members['publication'], publication_sha256=transport.digest(members['publication']),
        ski_repository=ski_repository, accepted_ski_commit=ski_revision)
    return project(observed, week)
