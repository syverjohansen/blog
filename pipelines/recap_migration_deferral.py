"""Authenticate an explicit unchanged-input Alpine migration deferral, never a failure label."""
from __future__ import annotations
import base64
from datetime import date, timedelta
import hashlib
import json
from pathlib import Path, PurePosixPath
import re

from pipelines import results_identity_continuation as authority

POLICY = Path(__file__).resolve().parent / 'resources/recap-migration-source.json'
EFFECTS = {key: False for key in ('accepted_histories_modified', 'identity_mapping_performed',
           'rating_generation_performed', 'promotion_performed', 'publication_ready')}
SCHEMA = 'nordicnumbers.alpine-results-migration-deferral/v1'

def descriptor(item):
    if (not isinstance(item, dict) or type(item.get('bytes')) is not int or item['bytes'] < 1
            or not re.fullmatch('[0-9a-f]{64}', str(item.get('sha256', '')))):
        raise ValueError('invalid migration input descriptor')
    return item

def event_key(row):
    if (row.get('sex') not in {'M', 'L'} or type(row.get('season')) is not int
            or type(row.get('race')) is not int or row['race'] < 1):
        raise ValueError('invalid deferred event')
    return (row['sex'], row['season'], row['race'], date.fromisoformat(row['date']))

def acquisition(receipt, cutoff):
    block = receipt['acquisition']
    desc = descriptor(block['report'])
    raw = base64.b64decode(desc['content_base64'], validate=True)
    if desc.get('file') != 'acquisition/report.json' or len(raw) != desc['bytes'] or authority.digest(raw) != desc['sha256']:
        raise ValueError('migration acquisition report changed')
    report = json.loads(raw)
    if (report.get('schema_version') != 'nordicnumbers.alpine-results-backfill/v1'
            or report.get('as_of') != str(cutoff) or report.get('identity_status') != 'unmapped'
            or report.get('requires_rating_performance_view_migration') is not True
            or report.get('rating_publication_ready') is not False):
        raise ValueError('not a complete explicit migration acquisition')
    members = {}
    for member in block['members']:
        descriptor(member)
        path = PurePosixPath(member['file'])
        if (path.is_absolute() or '..' in path.parts or str(path) != member['file']
                or not member['file'].startswith('acquisition/') or member['file'] in members):
            raise ValueError('invalid/duplicate migration member')
        members[member['file']] = member
    races = report['races']
    if type(report.get('acquired_race_count')) is not int or report['acquired_race_count'] != len(races) or not races:
        raise ValueError('incomplete migration race report')
    keys, count = {}, 0
    for race in races:
        key = event_key(race)
        if key in keys or key[-1] > cutoff or type(race.get('result_rows')) is not int or race['result_rows'] < 0:
            raise ValueError('duplicate or invalid acquired race')
        keys[key] = race
        count += race['result_rows']
        raw_member = members.get('acquisition/' + race['source_file'], {})
        if raw_member.get('sha256') != race['source_sha256'] or 'acquisition/' + race['output_file'] not in members:
            raise ValueError('migration raw/source/output binding mismatch')
    if type(report.get('acquired_result_rows')) is not int or report['acquired_result_rows'] != count or 'acquisition/results.csv' not in members:
        raise ValueError('migration result count/closure mismatch')
    expanded, seen_views = [], set()
    for view in report['two_run_observation_views']:
        event = view['event']; key = event_key(event)
        if key in seen_views or key not in keys or members.get('acquisition/' + view['file']) is None:
            raise ValueError('migration view source/closure mismatch')
        seen_views.add(key)
        if event.get('distance') not in {'Slalom', 'Giant Slalom'}:
            raise ValueError('unsupported deferred event discipline')
        if event['results_url'] != keys[key]['source_url']:
            raise ValueError('migration view URL mismatch')
        counts = [view[k] for k in ('elo_eligible_rows', 'classified_performance_rows', 'participation_rows')]
        if any(type(v) is not int or v < 0 for v in counts) or counts[1] != keys[key]['result_rows'] or counts[2] < counts[0]:
            raise ValueError('migration view counts mismatch')
        statuses = view['status_counts']
        if (not isinstance(statuses, dict) or not statuses
                or set(statuses) - {'FINISHED','DNF1','DNS1','DSQ1','DNF2','DNS2','DSQ2','DNQ'}
                or any(type(v) is not int or v < 0 for v in statuses.values())
                or sum(statuses.values()) != counts[2] or statuses.get('FINISHED', 0) != counts[1]
                or counts[0] != counts[2] - statuses.get('DNS1', 0) or counts[0] < counts[1]):
            raise ValueError('migration view status partition mismatch')
        if counts[0] > counts[1]:
            expanded.append(event)
    expected_members = {'acquisition/results.csv'}
    expected_members.update('acquisition/' + r[k] for r in races for k in ('source_file', 'output_file'))
    expected_members.update('acquisition/' + v['file'] for v in report['two_run_observation_views'])
    if set(members) != expected_members:
        raise ValueError('migration acquisition member closure mismatch')
    if not expanded or expanded != block['deferred_events'] or len({event_key(e) for e in expanded}) != len(expanded):
        raise ValueError('migration expanded/deferred event mismatch')
    if not any(cutoff-timedelta(days=6) <= event_key(e)[-1] <= cutoff for e in expanded):
        raise ValueError('migration deferral has no affected recap-week event')
    return expanded

def verify_migration_deferral(repository, run, logical_date):
    attempt = str(run['run_attempt'])
    receipt = authority._artifact_json(repository, run, f"migration-deferral-{run['id']}-{attempt}", 'migration-deferral.json')
    cutoff = logical_date - timedelta(days=1)
    if (receipt.get('schema_version') != SCHEMA or receipt.get('status') != 'migration_deferred'
            or receipt.get('reason_code') != 'two_run_rating_performance_view_migration_required'
            or receipt.get('as_of') != str(cutoff) or receipt.get('effects') != EFFECTS
            or any(value is not False for value in receipt['effects'].values())
            or receipt.get('recap_scope') != 'accepted_results_only_not_complete_week'):
        raise ValueError('not an explicit current-week migration deferral')
    execution = receipt['execution']
    expected_workflow = '.github/workflows/alpine-site-data-update.yml'
    if (execution.get('repository') != repository or str(execution.get('run_id')) != str(run['id'])
            or str(execution.get('run_attempt')) != attempt or execution.get('workflow_sha') != run['head_sha']
            or execution.get('workflow_ref') != f"{repository}/{expected_workflow}@refs/heads/{run['head_branch']}"
            or run.get('status') != 'completed' or run.get('conclusion') != 'failure'):
        raise ValueError('migration execution/run scope mismatch')
    origin = dict(authority._controller_hashes('alpine', 'update'), repository=repository,
                  run_id=str(run['id']), attempt=attempt, controller_sha=run['head_sha'])
    verified_run = authority._authenticate_origin(repository, 'alpine', 'update', origin,
                                                  expected_run=run['id'], expected_attempt=attempt)
    if any(verified_run.get(k) != run.get(k) for k in ('id', 'run_attempt', 'head_sha', 'status', 'conclusion')):
        raise ValueError('migration upstream attempt changed')
    # Workflow pins the caller-owned sealer; authenticate its exact Git bytes too.
    for path in ('pipelines/recap_migration_deferral.py', 'pipelines/resources/recap-migration-source.json'):
        source_blob = authority._api_json(repository, f"contents/{path}?ref={run['head_sha']}")
        local = Path(__file__).resolve().parents[1] / path
        if source_blob.get('encoding') != 'base64' or base64.b64decode(source_blob['content']) != local.read_bytes():
            raise ValueError('migration caller source differs')
    source = receipt['source']; policy = json.loads(POLICY.read_text())
    if (source.get('repository') != 'syverjohansen/ski' or not re.fullmatch('[0-9a-f]{40}', source.get('revision', ''))
            or source.get('modules') != policy['modules'] or not source['modules']):
        raise ValueError('unreviewed migration producer source')
    for name, expected in source['modules'].items():
        blob = authority._api_json(source['repository'], f"contents/elo/python/alpine/polars/{name}?ref={source['revision']}")
        if blob.get('encoding') != 'base64' or authority.digest(base64.b64decode(blob['content'])) != expected:
            raise ValueError('migration producer Git bytes mismatch')
    expanded = acquisition(receipt, cutoff)
    accepted = receipt['accepted_inputs']
    if set(accepted) != {'men_chrono', 'ladies_chrono'}:
        raise ValueError('migration accepted input scope mismatch')
    histories = {gender: descriptor(accepted[gender + '_chrono']) for gender in ('men', 'ladies')}
    schedule = descriptor(receipt['inputs']['schedule'])
    return {'status': 'partial', 'partial_reason': 'migration_deferred',
            'run_url': run['html_url'], 'run_id': str(run['id']), 'attempt': attempt,
            'accepted_histories': histories, 'accepted_schedule_sha256': schedule['sha256'],
            'deferred_events': expanded, 'source': source,
            'proof_sha256': hashlib.sha256(json.dumps(receipt, sort_keys=True).encode()).hexdigest()}

def seal_runtime(receipt_path, ski_root, as_of, output):
    """Caller-owned attestation: inspect pinned runtime bytes; never execute Ski code."""
    import os
    import subprocess
    if output.exists() or output.is_symlink():
        raise ValueError("migration sealed receipt already exists")
    raw = authority.regular(receipt_path, authority.MAX_PROOF_BYTES)
    receipt = json.loads(raw)
    update = json.loads(authority.regular(receipt_path.parent / 'report.json'))
    if (update.get('status') != 'blocked_two_run_view_migration' or update.get('deferral_evidence_error')
            or update.get('migration_deferral') != {'file': 'migration-deferral.json', 'bytes': len(raw), 'sha256': authority.digest(raw)}):
        raise ValueError('migration updater report/receipt binding mismatch')
    execution = {key: os.environ[env] for key, env in (
        ('repository', 'GITHUB_REPOSITORY'), ('workflow_ref', 'GITHUB_WORKFLOW_REF'),
        ('workflow_sha', 'GITHUB_SHA'), ('run_id', 'GITHUB_RUN_ID'), ('run_attempt', 'GITHUB_RUN_ATTEMPT'))}
    revision = subprocess.check_output(['git', '-C', str(ski_root), 'rev-parse', 'HEAD'], text=True).strip()
    policy = json.loads(POLICY.read_text())
    if (receipt.get('schema_version') != SCHEMA or receipt.get('status') != 'migration_deferred'
            or receipt.get('reason_code') != 'two_run_rating_performance_view_migration_required'
            or receipt.get('as_of') != str(as_of) or receipt.get('execution') != execution
            or receipt.get('effects') != EFFECTS or any(v is not False for v in receipt['effects'].values())
            or receipt.get('recap_scope') != 'accepted_results_only_not_complete_week'
            or receipt.get('source') != {'repository': 'syverjohansen/ski', 'revision': revision, 'modules': policy['modules']}
            or not policy['modules']):
        raise ValueError('migration runtime/source scope mismatch')
    root = ski_root / 'elo/python/alpine/polars'
    for name, expected in policy['modules'].items():
        if authority.digest(authority.regular(root / name)) != expected:
            raise ValueError('migration runtime producer bytes mismatch')
    for gender in ('men', 'ladies'):
        item = descriptor(receipt['accepted_inputs'][gender + '_chrono'])
        actual = authority.regular(root / f'excel365/{gender}_chrono.csv', 512*1024*1024)
        if len(actual) != item['bytes'] or authority.digest(actual) != item['sha256']:
            raise ValueError('migration runtime accepted history differs')
    actual = authority.regular(root / 'excel365/races.csv')
    item = descriptor(receipt['inputs']['schedule'])
    if len(actual) != item['bytes'] or authority.digest(actual) != item['sha256']:
        raise ValueError('migration runtime accepted schedule differs')
    acquisition(receipt, as_of)
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_bytes(raw)

if __name__ == '__main__':
    import argparse
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--receipt', required=True, type=Path)
    parser.add_argument('--ski-root', required=True, type=Path)
    parser.add_argument('--as-of', required=True, type=date.fromisoformat)
    parser.add_argument('--output', required=True, type=Path)
    args = parser.parse_args()
    seal_runtime(args.receipt, args.ski_root, args.as_of, args.output)
