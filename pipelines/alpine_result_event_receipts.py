"""Read-only accepted-observation projection into the normal Alpine report.

No rating/parser execution, source acquisition, phase approval or history writes.
The current participation format lacks per-event phase/parser/acceptance-time
proof. Its observations can supply counts and raw-byte digests, never completeness.
"""
from __future__ import annotations
import argparse
import csv
from datetime import date, datetime
import hashlib
import io
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
from urllib.parse import parse_qs, urlparse

PREFIX = 'elo/python/alpine/polars/excel365/'
OBS = PREFIX + 'alpine_participation_observations.jsonl'
STATE = PREFIX + 'alpine_participation_state.json'
SCHEMA = 'nordicnumbers.alpine-event-receipt-inputs/v1'
MAX_METADATA = 16 * 1024 * 1024
MAX_LINE = 1024 * 1024


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def sha(value):
    return isinstance(value, str) and re.fullmatch('[0-9a-f]{64}', value) is not None


def parse(raw):
    def pairs(values):
        result = {}
        for key, value in values:
            require(key not in result, 'duplicate JSON field')
            result[key] = value
        return result
    return json.loads(raw, object_pairs_hook=pairs,
                      parse_constant=lambda _: (_ for _ in ()).throw(ValueError('nonfinite JSON')))


def read(path):
    path = Path(path)
    require(not path.is_symlink() and path.is_file(), 'missing/nonregular metadata input')
    require(path.stat().st_size <= MAX_METADATA, 'metadata input cap')
    raw = path.read_bytes()
    require(len(raw) <= MAX_METADATA, 'metadata input grew beyond cap')
    return raw


def git(root, *args):
    env = {**os.environ, 'GIT_NO_LAZY_FETCH': '1', 'GIT_NO_REPLACE_OBJECTS': '1',
           'GIT_ALLOW_PROTOCOL': '', 'GIT_TERMINAL_PROMPT': '0'}
    return subprocess.check_output(['git', '--no-replace-objects', '-C', str(root),
        '-c', 'protocol.allow=never', *args], env=env, stderr=subprocess.PIPE).decode().strip()


def revision(root, value):
    require(isinstance(value, str) and re.fullmatch('[0-9a-f]{40}', value), 'exact accepted Git revision required')
    require(git(root, 'rev-parse', value + '^{commit}') == value, 'accepted revision unavailable')


def role(root, rev, relative):
    line = git(root, 'ls-tree', rev, '--', relative)
    if not line:
        return None
    values = line.split()
    require(len(values) == 4 and values[:2] == ['100644', 'blob'] and values[3] == relative,
            'nonregular accepted observation metadata role')
    return values[2]


def regular(root, relative):
    root = Path(root).resolve()
    path = root / relative
    require(path.resolve() == path and not path.is_symlink(), 'unsafe source path')
    return path


def native(url):
    parsed = urlparse(url)
    query = parse_qs(parsed.query, keep_blank_values=True)
    ids = query.get('raceid', [])
    if (parsed.scheme != 'https' or parsed.netloc != 'www.fis-ski.com'
            or parsed.path != '/DB/general/results.html' or parsed.fragment
            or len(ids) != 1 or not re.fullmatch('[0-9]+', ids[0])):
        return None
    if 'sectorcode' in query and query['sectorcode'] != ['AL']:
        return None
    return ids[0]


def calendar(raw, cutoff):
    result = []
    seen = set()
    for row in csv.DictReader(io.StringIO(raw.decode('utf-8-sig'))):
        require(None not in row, 'invalid schedule record')
        day = datetime.strptime(row['Date'], '%m/%d/%Y').date()
        if day > cutoff:
            continue
        sex = row.get('Sex', '')
        source = native(row.get('Startlist', ''))
        key = f'alpine:{sex}:{day}:source-{source}' if source else None
        if key:
            require(key not in seen, 'duplicate native schedule event')
            seen.add(key)
        distance = row.get('Distance', '')
        kind = 'individual' if sex in {'M', 'L'} and distance in {'Downhill', 'Super G', 'SuperG', 'Slalom', 'Giant Slalom'} else None
        result.append({'sport': 'alpine', 'sex': sex, 'race_date': day.isoformat(),
                       'source_native_id': source, 'final_native_id': None,
                       'event_key': key, 'entity_kind': kind, 'discipline': distance,
                       'phase_sha256': None})
    return result


def fresh(path, document):
    path = Path(path)
    require(not path.exists() and not path.is_symlink(), 'fresh metadata output required')
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open('x') as handle:
        json.dump(document, handle, sort_keys=True, indent=2, allow_nan=False)
        handle.write('\n')


def capture(*, ski_root, input_revision, schedule, as_of, binding):
    root = Path(ski_root).resolve()
    revision(root, input_revision)
    require(git(root, 'rev-parse', 'HEAD') == input_revision, 'original accepted checkout differs')
    path = regular(root, PREFIX + 'races.csv')
    require(Path(schedule).resolve() == path, 'normal consumed schedule role required')
    raw = read(path)
    document = {'schema_version': SCHEMA, 'input_revision': input_revision,
                'as_of': date.fromisoformat(as_of).isoformat(), 'schedule_sha256': digest(raw),
                'events': calendar(raw, date.fromisoformat(as_of)),
                'roles': {OBS: role(root, input_revision, OBS), STATE: role(root, input_revision, STATE)}}
    fresh(binding, document)
    return document


def load_binding(path):
    raw = read(path)
    document = parse(raw)
    require(document.get('schema_version') == SCHEMA and set(document['roles']) == {OBS, STATE}, 'event input binding schema')
    require(sha(document.get('schedule_sha256')) and isinstance(document.get('events'), list), 'invalid event input binding')
    date.fromisoformat(document['as_of'])
    return raw, document


def verify_schedule(*, ski_root, binding):
    _, document = load_binding(binding)
    raw = read(regular(ski_root, PREFIX + 'races.csv'))
    require(digest(raw) == document['schedule_sha256'], 'consumed schedule changed after updater')
    require(calendar(raw, date.fromisoformat(document['as_of'])) == document['events'], 'bound event context differs')
    return document


def verify_calendar_boundary(*,ski_root,binding,report):
    """Allow only a sealed, explicit historical calendar-admission hold.

    The consumed source calendar stays bound; restored accepted ordinals are a
    different role and cannot be passed off as the consumed source observation.
    """
    _,document=load_binding(binding)
    summary=parse(read(report))
    if summary.get('calendar_promotion_ready',True):
        return verify_schedule(ski_root=ski_root,binding=binding)
    require(summary.get('provider_readiness')=='provider-readiness/report.json', 'closed readiness report member required')
    path=Path(report).resolve().parent/'provider-readiness/report.json'
    raw=read(path)
    require(digest(raw)==summary.get('provider_readiness_sha256'),'readiness report digest differs')
    evidence=parse(raw)
    require(evidence.get('schema_version')=='nordicnumbers.provider-result-readiness/v1'
            and evidence.get('accepted_input_revision')==document['input_revision']
            and evidence.get('as_of')==document['as_of'] and evidence.get('fatal') is False
            and evidence.get('calendar_promotion_ready') is False,
            'readiness calendar authority differs')
    c=evidence['calendar']
    require(c['observed_file']=='observed_schedule.csv' and c['accepted_file']=='accepted_schedule.csv'
            and c['accepted_weekends_file']=='accepted_weekends.csv','closed calendar evidence roles required')
    observed=read(path.parent/c['observed_file'])
    require(digest(observed)==c['observed_sha256']==document['schedule_sha256']
            and calendar(observed,date.fromisoformat(document['as_of']))==document['events'],
            'original consumed calendar observation changed')
    for name,filename in [('races.csv','accepted_schedule.csv'),('weekends.csv','accepted_weekends.csv')]:
        item=c['roles'][name];relative=PREFIX+name
        baseline=read(path.parent/filename)
        require(item['path']==relative and role(ski_root,document['input_revision'],relative)==item['git_blob']
                and digest(baseline)==item['sha256']
                and hashlib.sha1(b'blob '+str(len(baseline)).encode()+b'\0'+baseline).hexdigest()==item['git_blob']
                and read(regular(ski_root,relative))==baseline,
                'accepted calendar prefix authority/restoration differs')
    return document

def provider_continuation_clear(*,report,as_of,input_revision):
    """Negative provider/coupling guard for the existing identity-only fallback.

    A true result is not identity, state, forecast or phase authorization: every
    existing identity-continuation classification/seal/verification still runs.
    """
    summary=parse(read(report))
    require(isinstance(summary,dict) and summary.get('schema_version')=='nordicnumbers.alpine-results-update/v1'
            and summary.get('as_of')==as_of and summary.get('provider_readiness')=='provider-readiness/report.json',
            'bound provider evidence missing for identity continuation')
    source=Path(report).resolve().parent/'provider-readiness/report.json';raw=read(source)
    require(digest(raw)==summary.get('provider_readiness_sha256'),'provider continuation digest differs')
    evidence=parse(raw)
    require(evidence.get('schema_version')=='nordicnumbers.provider-result-readiness/v1'
            and evidence.get('accepted_input_revision')==input_revision and evidence.get('as_of')==as_of,
            'provider continuation source/cutoff differs')
    require(evidence.get('fatal') is False and evidence.get('rating_pending') is False
            and evidence.get('calendar_promotion_ready') is True
            and type(evidence.get('rating_withheld_events')) is int
            and evidence.get('rating_withheld_events')==0 and evidence.get('outcome')=='ready',
            'provider or coupled calendar/rating boundary is pending')
    return True

def project(*, ski_root, input_revision, published_revision, binding, report):
    root = Path(ski_root).resolve()
    binding_raw, document = load_binding(binding)
    require(document['input_revision'] == input_revision, 'original input binding differs')
    revision(root, input_revision)
    revision(root, published_revision)
    require(git(root, 'rev-parse', 'HEAD') == published_revision, 'published checkout differs')
    git(root, 'merge-base', '--is-ancestor', input_revision, published_revision)
    for relative, expected in document['roles'].items():
        require(role(root, input_revision, relative) == expected, 'original role binding differs')
    require(not Path(report).is_symlink(), 'unsafe report symlink')
    report = Path(report).resolve()
    require(root not in report.parents, 'report output must be outside accepted Ski tree')
    report_raw = read(report)
    summary = parse(report_raw)
    require(summary.get('schema_version') == 'nordicnumbers.alpine-results-update/v1'
            and summary.get('as_of') == document['as_of'], 'normal updater report/cutoff differs')
    require(summary.get('status') in {'no_changes', 'candidate', 'identity_pending', 'waiting_for_results'}, 'successful normal report required')
    verify_calendar_boundary(ski_root=root,binding=binding,report=report)
    require('event_results' not in summary and 'event_results_provenance' not in summary, 'event report already projected')
    events = document['events']
    require(type(summary.get('completed_schedule_races')) is int and summary['completed_schedule_races'] == len(events), 'normal completed schedule count differs')
    expected = {(e['sex'], e['race_date'], e['source_native_id']): e for e in events if e['source_native_id']}
    groups = {}
    whole = None
    source_reason = None
    obs_blob = document['roles'][OBS]
    cp_blob = document['roles'][STATE]
    same_roles = all(role(root, published_revision, name) == blob for name, blob in document['roles'].items())
    if not same_roles:
        source_reason = 'original_observation_or_checkpoint_role_changed'
    elif obs_blob is None or cp_blob is None:
        source_reason = 'accepted_observations_or_checkpoint_unavailable'
    else:
        # The normal updater already validated the checkpoint. Bind its exact
        # accepted bytes and observation digest; never interpret states/ratings.
        raw = read(regular(root, STATE))
        require(hashlib.sha1(b'blob ' + str(len(raw)).encode() + b'\0' + raw).hexdigest() == cp_blob, 'checkpoint bytes differ from accepted role')
        checkpoint = parse(raw)
        require(checkpoint.get('schema') == 'nordicnumbers.alpine-participation-state/v1', 'checkpoint metadata schema')
        expected_sha = checkpoint.get('accepted_outputs', {}).get(Path(OBS).name)
        require(sha(expected_sha), 'checkpoint lacks observation digest')
        path = regular(root, OBS)
        require(path.is_file() and path.stat().st_size <= MAX_METADATA, 'observation metadata cap/missing')
        size = path.stat().st_size
        blob_hash = hashlib.sha1(b'blob ' + str(size).encode() + b'\0')
        full_hash = hashlib.sha256()
        seen = set()
        with path.open('rb') as handle:
            before = os.fstat(handle.fileno())
            total = 0
            while True:
                line = handle.readline(MAX_LINE + 1)
                if not line:
                    break
                total += len(line)
                require(total <= MAX_METADATA and len(line) <= MAX_LINE and line.endswith(b'\n'), 'invalid/oversized/unterminated observation line')
                blob_hash.update(line)
                full_hash.update(line)
                row = parse(line)
                key = (row.get('sex'), row.get('date'), row.get('source_event_id'))
                require(key in expected, 'extra/future/unknown observation event')
                require(row.get('source_namespace') == 'FIS:AL' and row.get('stage') == 'final'
                        and row.get('event_id') == 'FIS:AL:' + key[2], 'observation native/phase identity differs')
                require(key[0] in {'M', 'L'} and expected[key]['entity_kind'] == 'individual', 'unsupported observation entity')
                actor = row.get('fis_competitor_id')
                require(isinstance(actor, str) and actor and (key, actor) not in seen, 'duplicate/missing provider observation')
                seen.add((key, actor))
                require(sha(row.get('source_sha256')), 'missing official source hash')
                group = groups.setdefault(key, {'hash': hashlib.sha256(), 'count': 0, 'source': row['source_sha256']})
                require(group['source'] == row['source_sha256'], 'conflicting event source hashes')
                group['hash'].update(line)
                group['count'] += 1  # Includes DNS1 and every retained nonclassified row.
            after = os.fstat(handle.fileno())
        require((before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns) == (after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns), 'observation source changed during projection')
        current = path.stat()
        require((before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns) == (current.st_dev, current.st_ino, current.st_size, current.st_mtime_ns), 'observation path changed during projection')
        require(total == size and blob_hash.hexdigest() == obs_blob and full_hash.hexdigest() == expected_sha, 'accepted observation bytes/hash differ')
        whole = full_hash.hexdigest()
    records = []
    for item in events:
        event = dict(item, schedule_sha256=document['schedule_sha256'])
        key = (item['sex'], item['race_date'], item['source_native_id'])
        group = groups.get(key)
        reasons = [source_reason] if source_reason else []
        if item['sex'] not in {'M', 'L'} or item['entity_kind'] != 'individual':
            reasons.append('unsupported_entity_or_sex')
        if item['source_native_id'] is None:
            reasons.append('source_native_unavailable')
        if group:
            event['final_native_id'] = item['source_native_id']
            event['event_key'] = f"alpine:{item['sex']}:{item['race_date']}:{item['source_native_id']}"
        else:
            reasons.append('accepted_event_observations_unavailable')
        # Current accepted observations do not establish these authorities.
        # Do not promote a policy label, producer hash, count or commit time.
        reasons.extend(['accepted_parser_binding_unavailable', 'accepted_phase_binding_unavailable', 'source_qualified_acceptance_time_unavailable'])
        records.append({'event': event, 'result': {
            'state': 'blocked' if 'unsupported_entity_or_sex' in reasons or item['source_native_id'] is None else 'pending', 'event_key': event['event_key'],
            'projection_sha256': group['hash'].hexdigest() if group else None,
            'observations': group['count'] if group else None, 'complete_context': False,
            'source_sha256': group['source'] if group else None, 'parser_sha256': None,
            'accepted_ski_sha': input_revision, 'accepted_at': None,
            'pending_reasons': reasons}})
    summary['event_results'] = records
    summary['event_results_provenance'] = {'schema_version': 'nordicnumbers.alpine-event-results/v1',
        'input_revision': input_revision, 'published_revision': published_revision,
        'input_binding_sha256': digest(binding_raw), 'input_binding': document, 'schedule_sha256': document['schedule_sha256'],
        'roles': document['roles'], 'observations_sha256': whole,
        'raw_observation_projection': True, 'completeness_inferred': False}
    rendered = (json.dumps(summary, indent=2, sort_keys=True, allow_nan=False) + '\n').encode()
    require(len(rendered) <= MAX_METADATA, 'event report output cap')
    require(read(report) == report_raw, 'normal report changed during projection')
    with tempfile.NamedTemporaryFile('wb', dir=report.parent, delete=False) as handle:
        temporary = Path(handle.name)
        handle.write(rendered)
    temporary.replace(report)
    return summary


def main():
    command = argparse.ArgumentParser(description=__doc__)
    command.add_argument('mode', choices=['capture', 'verify-schedule', 'project'])
    command.add_argument('--ski-root', required=True, type=Path)
    command.add_argument('--input-revision')
    command.add_argument('--published-revision')
    command.add_argument('--schedule', type=Path)
    command.add_argument('--as-of')
    command.add_argument('--binding', required=True, type=Path)
    command.add_argument('--report', type=Path)
    args = command.parse_args()
    if args.mode == 'capture':
        require(args.input_revision and args.schedule and args.as_of, 'capture arguments required')
        capture(ski_root=args.ski_root, input_revision=args.input_revision, schedule=args.schedule,
                as_of=args.as_of, binding=args.binding)
    elif args.mode == 'verify-schedule':
        verify_schedule(ski_root=args.ski_root, binding=args.binding)
    else:
        require(args.input_revision and args.published_revision and args.report, 'projection arguments required')
        project(ski_root=args.ski_root, input_revision=args.input_revision,
                published_revision=args.published_revision, binding=args.binding, report=args.report)


if __name__ == '__main__':
    main()
