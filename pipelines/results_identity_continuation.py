"""Continue forecasting from pristine accepted data only for typed identity holds.

This helper never ingests results, guesses identities, runs models or dispatches.
"""
from __future__ import annotations

import argparse
import base64
import stat
import zipfile
import csv
from datetime import UTC, date, datetime, timedelta
import hashlib
import io
import json
import os
from pathlib import Path
import re
import subprocess

HISTORY_DIR = {'alpine': 'excel365', 'nordic-combined': 'relay/excel365'}
MAX_FILE = 64 * 1024 * 1024


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def regular(path, cap=MAX_FILE):
    if path.is_symlink() or not path.is_file() or path.stat().st_size > cap:
        raise ValueError('missing/nonregular/oversize evidence: ' + path.name)
    return path.read_bytes()


def load(path):
    return json.loads(regular(path, 2 * 1024 * 1024))


def git(root, *args):
    env = {k: v for k, v in os.environ.items() if not k.startswith('GIT_')}
    env.update(GIT_ALLOW_PROTOCOL='', GIT_NO_LAZY_FETCH='1', GIT_NO_REPLACE_OBJECTS='1',
               GIT_TERMINAL_PROMPT='0', GIT_PROTOCOL_FROM_USER='0', GIT_ASKPASS='',
               GIT_CONFIG_NOSYSTEM='1', GIT_CONFIG_GLOBAL=os.devnull)
    return subprocess.check_output(['git', '-C', str(root), *args], env=env, timeout=15).decode().strip()


def source_bytes(root, commit, relative):
    entry = git(root, 'ls-tree', commit, '--', relative)
    mode, kind, blob, path = entry.split(maxsplit=3)
    if mode != '100644' or kind != 'blob' or path != relative:
        raise ValueError('accepted source is not a regular Git blob')
    raw = regular(root / relative)
    if hashlib.sha1(f'blob {len(raw)}\0'.encode() + raw).hexdigest() != blob:
        raise ValueError('accepted source differs from pinned Git commit')
    return raw


def history_day(value):
    parsed = date.fromisoformat(value[:10])
    if len(value) > 10:
        if value[10] not in {' ', 'T'}:
            raise ValueError('invalid history Date suffix')
        datetime.fromisoformat(value)
    return parsed


def snapshot(*, sport, ski_root, ski_commit, logical_date, as_of):
    if not re.fullmatch('[0-9a-f]{40}', ski_commit) or git(ski_root, 'rev-parse', 'HEAD') != ski_commit:
        raise ValueError('accepted checkout commit mismatch')
    if as_of not in {logical_date - timedelta(days=1), logical_date}:
        raise ValueError('historical/future updater cannot dispatch today')
    base = f'elo/python/{sport}/polars/'
    histories = {}
    total = 0
    for gender in ('men', 'ladies'):
        raw = source_bytes(ski_root, ski_commit, base + HISTORY_DIR[sport] + f'/{gender}_chrono.csv')
        total += len(raw)
        rows = csv.DictReader(io.StringIO(raw.decode('utf-8-sig')))
        if not rows.fieldnames or len(rows.fieldnames) != len(set(rows.fieldnames)) or not {'Date', 'ID'} <= set(rows.fieldnames):
            raise ValueError('accepted history schema')
        count, latest = 0, None
        for row in rows:
            day = history_day(row['Date'])
            if None in row or not row['ID'] or day >= logical_date:
                raise ValueError('accepted history invalid or not strictly pretarget')
            latest = max(latest, day) if latest else day
            count += 1
        if not count:
            raise ValueError('empty accepted history')
        histories[gender] = {'sha256': digest(raw), 'rows': count, 'latest_date': str(latest)}
    if total > 128 * 1024 * 1024:
        raise ValueError('accepted history byte cap')
    raw = source_bytes(ski_root, ski_commit, base + 'excel365/races.csv')
    today = 0
    for row in csv.DictReader(io.StringIO(raw.decode('utf-8-sig'))):
        try:
            day = datetime.strptime(row['Date'], '%m/%d/%Y').date()
        except ValueError:
            day = date.fromisoformat(row['Date'])
        today += day == logical_date and row['Sex'] in {'M', 'L'}
    if not today:
        raise ValueError('no accepted schedule event for today')
    return {'schema_id': 'nordicnumbers.accepted-forecast-fallback/v1', 'status': 'validated_pretarget',
            'sport': sport, 'ski_commit': ski_commit, 'logical_date': str(logical_date), 'as_of': str(as_of),
            'origin_run_id': os.environ.get('GITHUB_RUN_ID'), 'origin_attempt': os.environ.get('GITHUB_RUN_ATTEMPT'),
            'histories': histories, 'today_event_count': today, 'schedule_sha256': digest(raw)}


def decide(*, sport, snapshot_path, snapshot_sha256, expected_ski_commit, results_root, failed_stage):
    raw = regular(snapshot_path, 2 * 1024 * 1024)
    if digest(raw) != snapshot_sha256:
        raise ValueError('accepted snapshot changed')
    saved = json.loads(raw)
    if (saved.get('schema_id') != 'nordicnumbers.accepted-forecast-fallback/v1'
            or saved.get('status') != 'validated_pretarget' or saved.get('sport') != sport
            or saved.get('ski_commit') != expected_ski_commit
            or not re.fullmatch('[0-9]+', os.environ.get('GITHUB_RUN_ID', ''))
            or saved.get('origin_run_id') != os.environ.get('GITHUB_RUN_ID')
            or saved.get('origin_attempt') != os.environ.get('GITHUB_RUN_ATTEMPT')):
        raise ValueError('accepted snapshot scope/origin')
    day = date.fromisoformat(saved['logical_date'])
    if set(saved['histories']) != {'men', 'ladies'} or type(saved['today_event_count']) is not int or saved['today_event_count'] < 1:
        raise ValueError('accepted snapshot incomplete')
    for item in saved['histories'].values():
        if type(item['rows']) is not int or item['rows'] < 1 or date.fromisoformat(item['latest_date']) >= day:
            raise ValueError('accepted snapshot not pretarget')
    acquisition = load(results_root / 'acquisition/report.json')
    if acquisition.get('as_of') != saved['as_of'] or acquisition.get('identity_status') != 'unmapped' or type(acquisition.get('acquired_result_rows')) is not int or acquisition['acquired_result_rows'] < 1:
        raise ValueError('result acquisition not complete')
    if sport == 'alpine':
        if failed_stage != 'results_candidate' or acquisition.get('schema_version') != 'nordicnumbers.alpine-results-backfill/v1' or acquisition.get('requires_rating_performance_view_migration') is not False or acquisition.get('rating_publication_ready') is not True:
            raise ValueError('not an Alpine identity-only failure')
        update = load(results_root / 'report.json')
        if update.get('status') != 'failed' or not update.get('error', '').startswith('IdentityError:'):
            raise ValueError('not an identity updater failure')
        folder, raw_results = results_root / 'identity', results_root / 'acquisition/results.csv'
        identity = load(folder / 'report.json')
        reviews = identity.get('review_required', [])
        if identity.get('schema_version') != 'nordicnumbers.alpine-results-identity/v1' or identity.get('status') != 'blocked' or type(identity.get('unresolved_rows')) is not int or identity['unresolved_rows'] < 1 or identity['unresolved_rows'] != len(reviews) or (folder / 'mapped_results.csv').exists():
            raise ValueError('identity quarantine incomplete')
        for row in reviews:
            reason = row.get('reason', '')
            if not re.search(r': (missing|ambiguous) identity for [ML]/[0-9]+ ', reason):
                raise ValueError('identity conflict/corruption is not an unknown-person warning')
    else:
        if failed_stage != 'results_batch' or acquisition.get('schema_version') != 'nordicnumbers.nordic-combined-results-acquisition/v1' or type(acquisition.get('unresolved_race_count')) is not int or acquisition.get('unresolved_race_count') != 0 or acquisition.get('replay_eligible') is not True or acquisition.get('accepted_histories_modified') is not False:
            raise ValueError('not a complete NC acquisition')
        batch = load(results_root / 'batch/report.json')
        if batch.get('status') != 'blocked' or batch.get('input_sha256') != digest(regular(results_root / 'acquisition/results.csv')):
            raise ValueError('NC batch/source mismatch')
        accepted = batch.get('accepted')
        if not isinstance(accepted, list) or len(accepted) >= 64:
            raise ValueError('invalid NC batch prefix')
        folder = results_root / f'batch/event-{len(accepted)+1:03d}/identity'
        raw_results = folder.parent / 'acquired/results.csv'
        identity = load(folder / 'identity_report.json')
        with (folder / 'unresolved_identities.csv').open(newline='', encoding='utf-8-sig') as handle:
            reviews = list(csv.DictReader(handle))
        if identity.get('schema_version') != 'nordicnumbers.nordic-combined-results-identity/v1' or identity.get('status') != 'blocked' or identity.get('accepted_histories_modified') is not False or identity.get('replay_eligible') is not False or type(identity.get('unresolved_fis_athletes')) is not int or identity.get('unresolved_fis_athletes') != len(reviews) or not reviews or (folder.parent / 'replay').exists():
            raise ValueError('not an NC identity-only quarantine')
        if any(row.get('reason') not in {'missing', 'ambiguous'} for row in reviews):
            raise ValueError('NC mapping conflict is not an unknown-person warning')
    if identity.get('input_sha256') != digest(regular(raw_results)):
        raise ValueError('identity evidence input changed')
    for row in reviews:
        if row.get('sex', row.get('event_sex')) not in {'M', 'L'} or not re.fullmatch('[0-9]+', row.get('fis_competitor_id', '')) or not re.fullmatch('[0-9]+', row.get('fis_code', '')) or not row.get('fis_name'):
            raise ValueError('invalid unresolved native identity')
    return {'schema_id': 'nordicnumbers.identity-quarantine-continuation/v1', 'eligible': True,
            'reason': 'identity_quarantined_use_pinned_accepted_history', 'sport': sport,
            'logical_date': saved['logical_date'], 'ski_ref': expected_ski_commit,
            'histories': saved['histories'], 'unresolved_count': len(reviews),
            'accepted_snapshot_sha256': snapshot_sha256,
            'identity_report_sha256': digest(regular(folder / ('report.json' if sport == 'alpine' else 'identity_report.json'))),
            'warning': 'Newest results remain quarantined; accepted history may omit recent results. No new identity or prior is created.'}


# Small run-scope/proof artifacts contain summaries only, never history rows.
PREDICTION_WORKFLOWS = {'alpine': 'alpine-production-shadow.yml', 'nordic-combined': 'nordic-combined-prediction-shadow.yml'}
UPDATE_WORKFLOWS = {'alpine': 'alpine-site-data-update.yml', 'nordic-combined': 'nordic-combined-results-update.yml'}
MAX_PAGES = 20
MAX_PROOF_BYTES = 128 * 1024


def _repository(value):
    if not re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+', value):
        raise ValueError('invalid repository')
    return value


def _api_json(repository, suffix):
    return json.loads(subprocess.check_output(['gh', 'api', f'repos/{_repository(repository)}/{suffix}'], timeout=30))


def _pages(repository, endpoint, key):
    """Exhaust pagination, including all statuses; a capped/unknown listing is not absence."""
    total = None
    consumed = 0
    for page in range(1, MAX_PAGES + 1):
        data = _api_json(repository, f'{endpoint}{"&" if "?" in endpoint else "?"}per_page=100&page={page}')
        rows = data.get(key)
        advertised = data.get('total_count')
        if (not isinstance(rows, list) or type(advertised) is not int or advertised < 0
                or (total is not None and advertised != total)):
            raise ValueError('incomplete GitHub listing')
        total = advertised
        expected = min(100, total - consumed)
        if expected < 0 or len(rows) != expected:
            raise ValueError('truncated GitHub listing')
        consumed += len(rows)
        yield from rows
        if consumed == total:
            return
    raise ValueError('GitHub listing scope exceeds bounded pagination')


def _controller_hashes(sport, role):
    workflow = (UPDATE_WORKFLOWS if role == 'update' else PREDICTION_WORKFLOWS)[sport]
    root = Path(__file__).resolve().parents[1]
    return {'helper_sha256': digest(regular(Path(__file__))),
            'workflow_sha256': digest(regular(root / '.github/workflows' / workflow)),
            'workflow_path': '.github/workflows/' + workflow}


def _origin(sport, role):
    origin = dict(_controller_hashes(sport, role), repository=_repository(os.environ['GITHUB_REPOSITORY']),
                  run_id=os.environ['GITHUB_RUN_ID'], attempt=os.environ['GITHUB_RUN_ATTEMPT'],
                  controller_sha=os.environ['GITHUB_SHA'])
    if (not re.fullmatch('[0-9]+', origin['run_id']) or not re.fullmatch('[1-9][0-9]*', origin['attempt'])
            or not re.fullmatch('[0-9a-f]{40}', origin['controller_sha'])):
        raise ValueError('invalid run origin')
    return origin


def record_scope(*, sport, logical_date, ski_commit):
    if not re.fullmatch('[0-9a-f]{40}', ski_commit):
        raise ValueError('invalid scoped Ski commit')
    inputs = json.loads(os.environ['FORECAST_INPUTS_JSON'])
    if not isinstance(inputs, dict) or len(json.dumps(inputs)) > 8192:
        raise ValueError('invalid workflow inputs')
    if re.fullmatch('[0-9a-f]{40}', str(inputs.get('ski_ref', ''))) and inputs['ski_ref'] != ski_commit:
        raise ValueError('resolved Ski commit differs from explicit input')
    if inputs.get('logical_date') and inputs['logical_date'] != str(logical_date):
        raise ValueError('resolved forecast date differs from explicit input')
    return {'schema_id': 'nordicnumbers.forecast-invocation/v1', 'sport': sport,
            'logical_date': str(logical_date), 'ski_ref': ski_commit,
            'inputs': inputs, 'origin': _origin(sport, 'prediction')}


def seal_quarantine(*, sport, snapshot_path, decision_path):
    snapshot_raw, decision_raw = regular(snapshot_path), regular(decision_path)
    saved, decision = json.loads(snapshot_raw), json.loads(decision_raw)
    origin = _origin(sport, 'update')
    if (decision.get('schema_id') != 'nordicnumbers.identity-quarantine-continuation/v1'
            or decision.get('eligible') is not True or decision.get('sport') != sport
            or saved.get('origin_run_id') != origin['run_id'] or saved.get('origin_attempt') != origin['attempt']
            or decision.get('logical_date') != saved.get('logical_date')
            or decision.get('ski_ref') != saved.get('ski_commit')
            or decision.get('histories') != saved.get('histories')
            or decision.get('accepted_snapshot_sha256') != digest(snapshot_raw)):
        raise ValueError('quarantine receipt/snapshot mismatch')
    return {'schema_id': 'nordicnumbers.retained-identity-quarantine/v1', 'sport': sport, 'origin': origin,
            'snapshot': {'sha256': digest(snapshot_raw), 'base64': base64.b64encode(snapshot_raw).decode()},
            'decision': {'sha256': digest(decision_raw), 'base64': base64.b64encode(decision_raw).decode()}}


def _authenticate_origin(repository, sport, role, origin, *, expected_run=None, expected_attempt=None):
    if origin.get('repository') != repository or (expected_run is not None and origin.get('run_id') != str(expected_run)) or (expected_attempt is not None and origin.get('attempt') != str(expected_attempt)):
        raise ValueError('evidence origin scope mismatch')
    if (not re.fullmatch('[0-9]+', str(origin.get('run_id', '')))
            or not re.fullmatch('[1-9][0-9]*', str(origin.get('attempt', '')))):
        raise ValueError('invalid evidence run/attempt')
    if not re.fullmatch('[0-9a-f]{40}', str(origin.get('controller_sha', ''))):
        raise ValueError('invalid controller commit')
    expected = _controller_hashes(sport, role)
    if any(origin.get(key) != value for key, value in expected.items()):
        raise ValueError('unreviewed controller source')
    workflow = _api_json(repository, 'actions/workflows/' + expected['workflow_path'].split('/')[-1])
    run = _api_json(repository, f'actions/runs/{origin["run_id"]}/attempts/{origin["attempt"]}')
    if (type(workflow.get('id')) is not int or workflow['id'] < 1
            or workflow.get('path') != expected['workflow_path'] or run.get('workflow_id') != workflow.get('id')
            or str(run.get('id')) != origin['run_id'] or str(run.get('run_attempt')) != origin['attempt']
            or run.get('path', '').split('@')[0] != expected['workflow_path']
            or run.get('repository', {}).get('full_name') != repository
            or run.get('head_repository', {}).get('full_name') != repository
            or run.get('head_sha') != origin.get('controller_sha')
            or run.get('event') not in {'workflow_dispatch', 'schedule'}
            or run.get('status') not in {'requested', 'waiting', 'pending', 'queued', 'in_progress', 'completed'}):
        raise ValueError('upstream workflow/run/attempt provenance mismatch')
    for path, key in [('pipelines/results_identity_continuation.py', 'helper_sha256'),
                      (expected['workflow_path'], 'workflow_sha256')]:
        source = _api_json(repository, f'contents/{path}?ref={run["head_sha"]}')
        if source.get('encoding') != 'base64' or digest(base64.b64decode(source['content'], validate=False)) != origin[key]:
            raise ValueError('upstream controller Git source mismatch')
    return run


def _artifact_json(repository, run, name, filename):
    artifacts = [a for a in _pages(repository, f'actions/runs/{run["id"]}/artifacts', 'artifacts') if a.get('name') == name]
    if len(artifacts) != 1:
        raise ValueError('missing/ambiguous retained scope artifact')
    artifact = artifacts[0]
    if (type(artifact.get('id')) is not int or artifact['id'] < 1
            or artifact.get('expired') is not False or type(artifact.get('size_in_bytes')) is not int
            or not 0 < artifact['size_in_bytes'] <= MAX_PROOF_BYTES
            or artifact.get('workflow_run', {}).get('id') != run['id']
            or artifact.get('workflow_run', {}).get('head_sha') != run['head_sha']
            or not re.fullmatch(r'sha256:[0-9a-f]{64}', artifact.get('digest', ''))):
        raise ValueError('invalid retained artifact provenance')
    raw = subprocess.check_output(['gh', 'api', f'repos/{repository}/actions/artifacts/{artifact["id"]}/zip'], timeout=30)
    if len(raw) > MAX_PROOF_BYTES or 'sha256:' + digest(raw) != artifact['digest']:
        raise ValueError('retained artifact digest/size mismatch')
    with zipfile.ZipFile(io.BytesIO(raw)) as archive:
        members = archive.infolist()
        if len(members) != 1 or members[0].filename != filename or members[0].file_size > MAX_PROOF_BYTES:
            raise ValueError('unexpected retained proof archive members')
        mode = members[0].external_attr >> 16
        if mode and stat.S_IFMT(mode) not in {0, stat.S_IFREG}:
            raise ValueError('nonregular retained proof')
        return json.loads(archive.read(filename))


def _run_scope(repository, sport, row, attempt):
    if (type(row.get('id')) is not int or type(row.get('run_attempt')) is not int
            or row['run_attempt'] < 1 or not re.fullmatch('[0-9a-f]{40}', row.get('head_sha', ''))):
        raise ValueError('invalid forecast attempt metadata')
    scope = _artifact_json(repository, row, f'forecast-scope-{row["id"]}-{attempt}', 'forecast-scope.json')
    if (scope.get('schema_id') != 'nordicnumbers.forecast-invocation/v1' or scope.get('sport') != sport
            or not isinstance(scope.get('inputs'), dict) or not re.fullmatch('[0-9a-f]{40}', scope.get('ski_ref', ''))):
        raise ValueError('forecast scope/input evidence missing')
    day = str(date.fromisoformat(scope['logical_date']))
    if re.fullmatch('[0-9a-f]{40}', str(scope['inputs'].get('ski_ref', ''))) and scope['inputs']['ski_ref'] != scope['ski_ref']:
        raise ValueError('forecast scope/input Ski mismatch')
    if scope['inputs'].get('logical_date') and scope['inputs']['logical_date'] != day:
        raise ValueError('forecast scope/input date mismatch')
    _authenticate_origin(repository, sport, 'prediction', scope.get('origin', {}), expected_run=row['id'], expected_attempt=attempt)
    return day


def dispatch_readiness(repository, sport, logical_date):
    """Read actual attempt scopes across all statuses; unknown evidence is a HOLD."""
    _repository(repository)
    target = str(date.fromisoformat(logical_date))
    workflow = PREDICTION_WORKFLOWS[sport]
    try:
        for row in _pages(repository, f'actions/workflows/{workflow}/runs', 'workflow_runs'):
            if type(row.get('run_attempt')) is not int or not 1 <= row['run_attempt'] <= 50:
                raise ValueError('unknown forecast attempts')
            for attempt in range(1, row['run_attempt'] + 1):
                if _run_scope(repository, sport, row, attempt) == target:
                    return False, 'forecast_already_attempted_for_logical_date'
    except (ValueError, KeyError, subprocess.CalledProcessError, OSError, zipfile.BadZipFile) as exc:
        return False, 'forecast_scope_unknown_no_dispatch:' + type(exc).__name__
    endpoint = f'repos/{repository}/contents/race-picks/fragments/{date.fromisoformat(target):%Y%m%d}/{sport}.md?ref=main'
    found = subprocess.run(['gh', 'api', endpoint], capture_output=True, text=True, timeout=30)
    if found.returncode == 0:
        return False, 'forecast_fragment_already_published'
    if 'HTTP 404' not in found.stderr:
        raise ValueError('cannot establish published forecast state')
    return True, 'all_attempt_scopes_exhausted_no_target_or_fragment'


def verify_quarantine(repository, sport, run_id, attempt, logical_date, ski_commit):
    if (not re.fullmatch('[0-9]+', run_id) or not re.fullmatch('[1-9][0-9]*', attempt)
            or not re.fullmatch('[0-9a-f]{40}', ski_commit)):
        raise ValueError('invalid upstream warning scope')
    run = _api_json(repository, f'actions/runs/{run_id}/attempts/{attempt}')
    proof = _artifact_json(repository, run, f'identity-quarantine-{run_id}-{attempt}', 'continuation-proof.json')
    if proof.get('schema_id') != 'nordicnumbers.retained-identity-quarantine/v1' or proof.get('sport') != sport:
        raise ValueError('invalid upstream quarantine proof')
    _authenticate_origin(repository, sport, 'update', proof.get('origin', {}), expected_run=run_id, expected_attempt=attempt)
    values = {}
    for role in ('snapshot', 'decision'):
        item = proof[role]
        raw = base64.b64decode(item['base64'], validate=True)
        if len(raw) > MAX_PROOF_BYTES or digest(raw) != item['sha256']:
            raise ValueError('upstream quarantine receipt hash mismatch')
        values[role] = json.loads(raw)
    saved, decision = values['snapshot'], values['decision']
    if (saved.get('schema_id') != 'nordicnumbers.accepted-forecast-fallback/v1'
            or saved.get('status') != 'validated_pretarget' or saved.get('sport') != sport
            or saved.get('logical_date') != logical_date or saved.get('ski_commit') != ski_commit
            or saved.get('origin_run_id') != run_id or saved.get('origin_attempt') != attempt
            or decision.get('schema_id') != 'nordicnumbers.identity-quarantine-continuation/v1'
            or decision.get('eligible') is not True or decision.get('sport') != sport
            or decision.get('reason') != 'identity_quarantined_use_pinned_accepted_history'
            or decision.get('logical_date') != logical_date or decision.get('ski_ref') != ski_commit
            or decision.get('histories') != saved.get('histories')
            or decision.get('accepted_snapshot_sha256') != proof['snapshot']['sha256']
            or not re.fullmatch('[0-9a-f]{64}', decision.get('identity_report_sha256', ''))
            or type(decision.get('unresolved_count')) is not int or decision['unresolved_count'] < 1):
        raise ValueError('upstream quarantine sport/date/original Ski snapshot mismatch')
    target = date.fromisoformat(logical_date)
    if (date.fromisoformat(saved['as_of']) not in {target - timedelta(days=1), target}
            or type(saved.get('today_event_count')) is not int or saved['today_event_count'] < 1
            or not re.fullmatch('[0-9a-f]{64}', saved.get('schedule_sha256', ''))):
        raise ValueError('invalid original accepted schedule/cutoff')
    if set(saved.get('histories', {})) != {'men', 'ladies'}:
        raise ValueError('missing original accepted histories')
    for row in saved['histories'].values():
        if (type(row.get('rows')) is not int or row['rows'] < 1
                or not re.fullmatch('[0-9a-f]{64}', row.get('sha256', ''))
                or date.fromisoformat(row['latest_date']) >= date.fromisoformat(logical_date)):
            raise ValueError('upstream accepted history is not pretarget')
    return proof


def annotate(fragment, sport, run_id, ski_commit, *, attempt, logical_date, repository):
    verify_quarantine(repository, sport, run_id, attempt, logical_date, ski_commit)
    heading = '## ' + ('Alpine' if sport == 'alpine' else 'Nordic Combined')
    text = fragment.read_text()
    note = ('> **Results-update warning:** Latest results ingestion quarantined unresolved identities. '
            f'This forecast uses previously accepted histories pinned at `{ski_commit}`, which may omit recent results. '
            f'Unresolved results remain quarantined for review and were not ingested by this continuation. '
            f'[Source update and retained evidence](https://github.com/{repository}/actions/runs/{run_id}/attempts/{attempt}).')
    if text.count(heading + '\n') != 1:
        raise ValueError('missing unique sport heading')
    if note not in text:
        fragment.write_text(text.replace(heading + '\n', heading + '\n\n' + note + '\n', 1))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest='command', required=True)
    for name in ('snapshot', 'decide', 'annotate', 'record-scope', 'seal-quarantine', 'verify-quarantine'):
        s = sub.add_parser(name);s.add_argument('--sport', choices=HISTORY_DIR, required=True)
        if name != 'annotate':s.add_argument('--output', type=Path, required=True)
        if name == 'snapshot':
            s.add_argument('--ski-root', type=Path, required=True);s.add_argument('--ski-commit', required=True)
            s.add_argument('--logical-date', type=date.fromisoformat, required=True);s.add_argument('--as-of', type=date.fromisoformat, required=True)
        elif name == 'decide':
            s.add_argument('--snapshot-path', type=Path, required=True);s.add_argument('--snapshot-sha256', required=True)
            s.add_argument('--expected-ski-commit', required=True);s.add_argument('--results-root', type=Path, required=True)
            s.add_argument('--failed-stage', required=True);s.add_argument('--github-output', type=Path)
            s.add_argument('--check-dispatch', action='store_true')
        elif name == 'record-scope':
            s.add_argument('--logical-date', type=date.fromisoformat, required=True);s.add_argument('--ski-commit', required=True)
        elif name == 'seal-quarantine':
            s.add_argument('--snapshot-path', type=Path, required=True);s.add_argument('--decision-path', type=Path, required=True)
        else:
            s.add_argument('--attempt', required=True);s.add_argument('--logical-date', required=True);s.add_argument('--repository', required=True)
            if name == 'annotate':s.add_argument('--fragment', type=Path, required=True)
            s.add_argument('--run-id', required=True);s.add_argument('--ski-commit', required=True)
    a = vars(p.parse_args());command=a.pop('command')
    if command == 'annotate':annotate(**a);return
    output=a.pop('output')
    if command == 'verify-quarantine':
        try:
            proof = verify_quarantine(**a)
            report = {'schema_id': 'nordicnumbers.uploaded-quarantine-verification/v1',
                      'status': 'verified', 'sport': a['sport'], 'run_id': a['run_id'],
                      'attempt': a['attempt'], 'logical_date': a['logical_date'], 'ski_commit': a['ski_commit'],
                      'proof_sha256': digest(json.dumps(proof, sort_keys=True).encode())}
        except Exception as exc:
            report = {'status': 'blocked', 'error': type(exc).__name__ + ': ' + str(exc)}
        output.parent.mkdir(parents=True, exist_ok=True)
        output.write_text(json.dumps(report, indent=2)+'\n')
        if report['status'] != 'verified':raise SystemExit(2)
        return
    if command in {'record-scope', 'seal-quarantine'}:
        report = record_scope(**a) if command == 'record-scope' else seal_quarantine(**a)
        output.parent.mkdir(parents=True, exist_ok=True);output.write_text(json.dumps(report, indent=2)+'\n');return
    ghoutput=a.pop('github_output',None);check_dispatch=a.pop('check_dispatch',False)
    try:
        report = snapshot(**a) if command == 'snapshot' else decide(**a)
        if command == 'decide' and check_dispatch:
            if report['logical_date'] != str(datetime.now(UTC).date()):
                raise ValueError('continuation date is not today UTC')
            ready, reason = dispatch_readiness(os.environ['GITHUB_REPOSITORY'], report['sport'], report['logical_date'])
            report.update(eligible=ready, dispatch_observation=reason)
    except Exception as exc:report={'eligible':False,'status':'blocked','error':f'{type(exc).__name__}: {exc}'}
    output.parent.mkdir(parents=True, exist_ok=True);output.write_text(json.dumps(report,indent=2)+'\n')
    if ghoutput:
        with ghoutput.open('a') as handle:
            handle.write('eligible='+str(report.get('eligible',False)).lower()+'\n')
            if report.get('eligible') is True:
                handle.write('logical_date='+report['logical_date']+'\n')
    if command == 'snapshot' and report.get('status') != 'validated_pretarget':raise SystemExit(2)

if __name__ == '__main__':main()
