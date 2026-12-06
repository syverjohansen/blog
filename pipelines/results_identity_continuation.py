"""Continue forecasting from pristine accepted data only for typed identity holds.

This helper never ingests results, guesses identities, runs models or dispatches.
"""
from __future__ import annotations

import argparse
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
            'identity_report_sha256': digest(regular(folder / ('report.json' if sport == 'alpine' else 'identity_report.json'))),
            'warning': 'Newest results remain quarantined; accepted history may omit recent results. No new identity or prior is created.'}


def dispatch_readiness(repository, sport, logical_date):
    """Fail closed unless no matching forecast is active, queued or already published."""
    if not re.fullmatch(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", repository):
        raise ValueError("invalid repository")
    workflow = {"alpine": "alpine-production-shadow.yml", "nordic-combined": "nordic-combined-prediction-shadow.yml"}[sport]
    for status in ("in_progress", "queued"):
        rows = subprocess.check_output(
            ["gh", "api", f"repos/{repository}/actions/workflows/{workflow}/runs?status={status}&per_page=100"],
            timeout=30)
        if json.loads(rows)["workflow_runs"]:
            return False, "forecast_already_active_or_queued"
    recent = json.loads(subprocess.check_output(
        ["gh", "api", f"repos/{repository}/actions/workflows/{workflow}/runs?per_page=20"], timeout=30))
    if any(row["created_at"][:10] == logical_date for row in recent["workflow_runs"]):
        return False, "forecast_already_attempted_today_no_blind_retry"
    endpoint = f"repos/{repository}/contents/race-picks/fragments/{date.fromisoformat(logical_date):%Y%m%d}/{sport}.md?ref=main"
    found = subprocess.run(["gh", "api", endpoint], capture_output=True, text=True, timeout=30)
    if found.returncode == 0:
        return False, "forecast_fragment_already_published"
    if "HTTP 404" not in found.stderr:
        raise ValueError("cannot establish published forecast state")
    return True, "no_forecast_or_fragment_observed"


def annotate(fragment, sport, run_id, ski_commit):
    if not re.fullmatch('[0-9]+', run_id) or not re.fullmatch('[0-9a-f]{40}', ski_commit):
        raise ValueError('invalid upstream warning reference')
    heading = '## ' + ('Alpine' if sport == 'alpine' else 'Nordic Combined')
    text = fragment.read_text()
    note = ('> **Results-update warning:** Latest results ingestion quarantined unresolved identities. '
            f'This forecast uses previously accepted histories pinned at `{ski_commit}`, which may omit recent results. '
            f'Unresolved results remain quarantined for review and were not ingested by this continuation. '
            f'[Source update and retained evidence](https://github.com/syverjohansen/blog/actions/runs/{run_id}).')
    if text.count(heading + '\n') != 1:
        raise ValueError('missing unique sport heading')
    if note not in text:
        fragment.write_text(text.replace(heading + '\n', heading + '\n\n' + note + '\n', 1))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest='command', required=True)
    for name in ('snapshot', 'decide', 'annotate'):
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
        else:
            s.add_argument('--fragment', type=Path, required=True);s.add_argument('--run-id', required=True);s.add_argument('--ski-commit', required=True)
    a = vars(p.parse_args());command=a.pop('command')
    if command == 'annotate':annotate(**a);return
    output=a.pop('output');ghoutput=a.pop('github_output',None);check_dispatch=a.pop('check_dispatch',False)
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
        with ghoutput.open('a') as handle:handle.write('eligible='+str(report.get('eligible',False)).lower()+'\n')
    if command == 'snapshot' and report.get('status') != 'validated_pretarget':raise SystemExit(2)

if __name__ == '__main__':main()
