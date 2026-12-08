"""Offline Testing Zone envelopes. No fitting, acquisition, publication or adoption.

The archive adapter copies existing summaries; the fantasy adapter is deliberately
synthetic-only until independently retained historical decision inputs exist.
"""
from __future__ import annotations

from copy import deepcopy
import hashlib
import json
import math
from pathlib import Path
from statistics import mean

from pipelines.cross_country_fantasy_contract import validate_team, BUDGET
from pipelines.cross_country_fantasy_optimizer import _normalized_rows, _optimize_objective

from pipelines.testing_zone_schema import (
    SCHEMA, LABEL, STATUSES, require, obj, token, number, utc, evidence, attempts,
    validate_envelope, validate_fixture_input, unavailable_arms,
    FAILED_REASON, HISTORY_REASON, PLANNED_REASON, SECTION_KEYS,
)



def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode()).hexdigest()


def descriptor(path, raw):
    return {'path': path, 'sha256': hashlib.sha256(raw).hexdigest()}


def implementation_source():
    return descriptor('pipelines/testing_zone.py', Path(__file__).read_bytes())


def decision_sources():
    return [descriptor('pipelines/' + name, Path(__file__).with_name(name).read_bytes())
            for name in ('testing_zone.py', 'testing_zone_schema.py', 'cross_country_fantasy_optimizer.py', 'cross_country_fantasy_contract.py')]


def rejected_input_sha(value):
    """Hash JSON-shaped rejected data without recursion or exposing its text.

    Nonfinite numbers have their explicit JSON-encoder tokens only in this
    rejection digest. They can never pass accepted-input validation.
    """
    result = hashlib.sha256()
    active = set()
    stack = [('value', value)]
    while stack:
        kind, item = stack.pop()
        if kind == 'raw':
            result.update(item.encode())
        elif kind == 'exit':
            active.remove(item)
        elif type(item) in (dict, list, tuple):
            identity = id(item)
            if identity in active:
                raise TypeError('cyclic Python input is not JSON')
            active.add(identity)
            if type(item) is dict:
                if not all(type(key) is str for key in item):
                    raise TypeError('JSON object keys must be strings')
                parts = [('raw', '{')]
                for index, key in enumerate(sorted(item)):
                    if index: parts.append(('raw', ','))
                    parts.extend([('raw', json.dumps(key)), ('raw', ':'), ('value', item[key])])
                parts.append(('raw', '}'))
            else:
                parts = [('raw', '[')]
                for index, child in enumerate(item):
                    if index: parts.append(('raw', ','))
                    parts.append(('value', child))
                parts.append(('raw', ']'))
            stack.append(('exit', identity))
            stack.extend(reversed(parts))
        elif item is None or type(item) in (str, int, float, bool):
            result.update(json.dumps(item, allow_nan=True).encode())
        else:
            raise TypeError('Python input is not JSON')
    return result.hexdigest()


def read_pinned(path, sha256):
    raw = Path(path).read_bytes()
    require(len(raw) <= 128 * 1024, 'summary exceeds bounded import size')
    require(hashlib.sha256(raw).hexdigest() == sha256, 'summary hash mismatch')
    def unique(items):
        obj = {}
        for key, value in items:
            require(key not in obj, 'duplicate JSON key')
            obj[key] = value
        return obj
    return json.loads(raw, object_pairs_hook=unique, parse_constant=lambda _: require(False, 'nonfinite JSON'))


def section(status, reason, metrics=None):
    require(status in STATUSES, 'invalid result status')
    require(status == 'completed' or metrics is None, 'unavailable metrics must be NULL')
    return {'status': status, 'reason': reason, 'metrics': metrics}


def _envelope(run_id, track, evidence, provenance, chronology, cohort, arms, attempts):
    require(track in {'race_probability', 'fantasy_xc'}, 'invalid track')
    require(isinstance(run_id, str) and run_id, 'run identity required')
    require(attempts and len({a['attempt_id'] for a in attempts}) == len(attempts), 'all uniquely identified attempts required')
    for a in attempts:
        require(a['status'] in STATUSES and isinstance(a['reason'], str), 'invalid attempt')
        require(len(a['source_sha256']) == 64 and all(c in '0123456789abcdef' for c in a['source_sha256']), 'attempt source hash required')
    return {'schema_version': SCHEMA, 'run_id': run_id, 'track': track,
            'status': 'not_run', 'evidence': deepcopy(evidence), 'provenance': deepcopy(provenance),
            'chronology': deepcopy(chronology), 'cohort': deepcopy(cohort), 'arms': deepcopy(arms),
            'attempts': deepcopy(attempts), 'coverage': {},
            'results': {key: section('not_run', 'not applicable to this track') for key in
                        ('athlete_points', 'team_decision', 'archived_diagnostic')},
            'adoption_eligible': False}


def import_covered_diagnostic(aggregate, *, run_id, provenance, attempts):
    """Import already computed event-macro metrics. Never reads or rescores rows."""
    require(aggregate['label'] == LABEL and aggregate['primary_fullfield_causal_market_adoption_eligible'] is False,
            'archive evidence class changed')
    rows = aggregate['coverage']
    require(len({r['event_id'] for r in rows}) == len(rows) and rows, 'unique archive events required')
    for row in rows:
        require(row['known_n'] + row['unknown_n'] == row['original_n'], 'archive coverage inconsistent')
    report = _envelope(run_id, 'race_probability',
        {'status': 'exposed_retrospective', 'label': LABEL,
         'limitations': ['not full-field, causal, market, heldout or improvement evidence',
                         'pre-start availability and information cutoff unverified',
                         'unknown targets remain NULL; original forecast N retained']},
        provenance, {'information_cutoff_at': None, 'split': 'exposed_retrospective', 'windows': None},
        {'id': 'covered-classified-fixed-nine', 'targets': ['win', 'podium']},
        {'baseline': {'id': 'original-field-uniform', 'label': '1/N Win; 3/N Podium, original N'},
         'candidate': {'id': 'archived-racepicks', 'label': 'Unchanged archived RacePicks'}}, attempts)
    report['status'] = 'completed'
    report['coverage'] = {'attempted_events': len(rows), 'forecast_rows': sum(r['original_n'] for r in rows),
        'known_outcomes': sum(r['known_n'] for r in rows), 'unknown_outcomes': sum(r['unknown_n'] for r in rows),
        'unforecast_truth_rows': sum(r['unforecast_truth_n'] for r in rows)}
    report['results']['archived_diagnostic'] = section('completed',
        'unchanged import: entry-mean Brier/ECE within event, equal-event mean within sport; no rescoring',
        {key: deepcopy(aggregate[key]) for key in ('sport_event_macro', 'sport_sex_event_macro')})
    return validate_envelope(report)


def finite(value):
    number(value)
    return value


def _evaluate_fixture(data, *, run_id):
    """Evaluate frozen means + normal teams on a synthetic weekend only.

    Outcomes are separately supplied scored weekend totals bound to a scoring
    specification, never used for eligibility, forecast values or selection.
    This is not an implementation of FantasyXC's external scoring rules.
    """
    input_sha = digest(data)
    attempts = [{'attempt_id': run_id, 'status': 'not_run', 'reason': PLANNED_REASON, 'source_sha256': implementation_source()['sha256']}]
    report = _envelope(run_id, 'fantasy_xc',
        {'status': data['evidence_status'], 'label': 'SYNTHETIC FUNCTIONAL TEST ONLY',
         'limitations': ['no historical performance or production improvement claim',
                         'scored outcomes must use the same frozen scoring rules as forecasts']},
        {'sources': [*data['sources'], *decision_sources()], 'inputs': [{'path': 'supplied-fixture', 'sha256': input_sha}]},
        data['chronology'], data['cohort'], data['arms'], attempts)
    rows = data['rows']
    report['coverage'] = {'attempted_events': 1, 'forecast_rows': len(rows), 'known_outcomes': 0,
                          'unknown_outcomes': len(rows), 'unforecast_truth_rows': 0}
    clock = data['chronology']
    require(clock['split'] == 'synthetic_test', 'fixture split required')
    windows = clock['windows']
    bounds = [utc(windows[k]) for k in ('train_end', 'selection_start', 'selection_end', 'calibration_start', 'calibration_end', 'test_start', 'test_end')]
    require(bounds[0] < bounds[1] <= bounds[2] < bounds[3] <= bounds[4] < bounds[5] <= bounds[6], 'chronological separation required')
    cutoff = utc(clock['information_cutoff_at'])
    require(bounds[5] <= cutoff < utc(data['event_start_at']) <= bounds[6], 'cutoff/start outside test')
    require(data['scoring']['target'] == 'already_scored_weekend_points', 'explicit point target required')
    require(data['scoring']['sha256'] == digest(data['scoring']['rules']), 'scoring rule hash mismatch')
    require(data['outcomes']['scoring_sha256'] == data['scoring']['sha256'], 'outcome scoring mismatch')
    for key in ('prices', 'roster', 'participation', 'forecasts'):
        receipt = data['captures'].get(key)
        if receipt is None:
            report['status'] = 'unavailable'
            for section_key in ('athlete_points', 'team_decision'):
                report['results'][section_key] = section('unavailable', 'missing frozen ' + key + ' capture')
            report['attempts'][0].update(status='unavailable', reason='missing frozen capture')
            return report
        require(utc(receipt['observed_at']) <= cutoff and receipt['sha256'] == digest(data[key]), 'capture late or changed')
    require(data['roster'] == [r['fis_code'] for r in rows] and len(set(data['roster'])) == len(rows), 'full ordered roster mismatch')
    require(set(data['prices']) == set(data['participation']) == set(data['forecasts']) == set(data['roster']), 'decision pool mismatch')
    actual = data['outcomes']['points']
    require(set(actual) <= set(data['roster']), 'outcome outside frozen pool')
    require(utc(data['outcomes']['observed_at']) >= utc(data['event_start_at']), 'outcome before event')
    known = {k: finite(v) for k, v in actual.items() if v is not None}
    report['coverage'].update(known_outcomes=len(known), unknown_outcomes=len(rows)-len(known))
    point_metrics, team_metrics = {}, {}
    for arm in ('baseline', 'candidate'):
        pool = []
        for raw in rows:
            code = raw['fis_code']
            require(set(raw) == {'fis_code', 'sex', 'canonical_athlete_id'}, 'unexpected fixture row fields')
            require(data['participation'][code] is True, 'fixture must declare eligible participation prospectively')
            forecasts = data['forecasts'][code]
            require(set(forecasts) == {'baseline', 'candidate'}, 'both frozen arms required')
            value = finite(forecasts[arm])
            pool.append({**raw, 'canonical_name': code, 'canonical_nation': 'SYN', 'price': data['prices'][code],
                'total_points': value, 'total_safe': value, 'total_upside': value,
                'sprint_points': 0, 'distance_points': value, 'sprint_races_count': 0, 'distance_races_count': 1})
        errors = [data['forecasts'][k][arm] - v for k, v in known.items()]
        point_metrics[arm] = {'mae': mean(abs(e) for e in errors) if errors else None,
                              'rmse': math.sqrt(mean(e*e for e in errors)) if errors else None}
        team, predicted, cost = _optimize_objective(_normalized_rows({'rows': pool}), objective='normal')
        validate_team(objective='normal', team_rows=team)
        codes = [r['fis_code'] for r in team]
        team_metrics[arm] = {'predicted_points': float(predicted),
            'realized_points': sum(known[c] for c in codes) if all(c in known for c in codes) else None,
            'selected_known': sum(c in known for c in codes), 'selected_unknown': sum(c not in known for c in codes),
            'cost': cost, 'roster_size': len(codes), 'selected_fis_codes': codes,
            'selected_sexes': [r['sex'] for r in team]}
    point_metrics.update(weighting='paired_known_athlete_mean', paired_rows=len(known), unknown_rows=len(rows)-len(known))
    team_metrics.update(objective='normal', constraints={'budget': BUDGET, 'men': 8, 'ladies': 8})
    report['results']['athlete_points'] = section('completed' if known else 'unavailable', 'unknown outcomes excluded with coverage retained', point_metrics if known else None)
    report['results']['team_decision'] = section('completed', 'frozen forecasts only; missing selected outcome makes team total NULL', team_metrics)
    report['status'] = 'completed'
    report['attempts'][0].update(status='completed', reason='synthetic offline evaluation completed')
    return report


def static_receipt(kind, *, input_sha, attempt_id, previous=(), ledger_sha=None):
    """No caller metadata is copied, including malformed chronology or arms."""
    status = 'failed' if kind == 'rejected_input' else 'unavailable'
    reason = FAILED_REASON if status == 'failed' else HISTORY_REASON
    provenance = {'sources': decision_sources(), 'inputs': [
        {'path': 'rejected-supplied-fixture' if status == 'failed' else 'supplied-fixture', 'sha256': input_sha}]}
    if ledger_sha is not None:
        provenance['inputs'].append({'path': 'rejected-attempt-ledger', 'sha256': ledger_sha})
    current = {'attempt_id': attempt_id, 'status': status,
               'reason': FAILED_REASON if status == 'failed' else 'historical evidence unavailable',
               'source_sha256': implementation_source()['sha256']}
    report = _envelope(attempt_id, 'fantasy_xc', evidence(kind), provenance,
        {'information_cutoff_at': None, 'split': kind, 'windows': None},
        {'id': kind, 'event_id': 'unvalidated'}, unavailable_arms(), [*previous, current])
    report['status'] = status
    report['coverage'] = dict.fromkeys(('attempted_events', 'forecast_rows', 'known_outcomes', 'unknown_outcomes', 'unforecast_truth_rows'), 0)
    for key in ('athlete_points', 'team_decision'):
        report['results'][key] = section(status, reason)
    return validate_envelope(report)


def fantasy_fixture(data, *, run_id, previous_attempts=()):
    """All expected JSON-shape errors return a closed digest-only failure receipt."""
    # JSON-compatible values, including null/scalars and nonfinite rejected
    # numbers, can be retained as a digest. Non-JSON Python objects are outside
    # this API and raise TypeError; they are never copied into an envelope.
    input_sha = rejected_input_sha(data)
    previous = []
    ledger_sha = None
    try:
        require(type(previous_attempts) in (list, tuple), 'attempt ledger required')
        if previous_attempts:
            require(len(previous_attempts) < 64, 'attempt ledger full')
            attempts(list(previous_attempts))
            previous = deepcopy(list(previous_attempts))
    except (ValueError, TypeError, KeyError):
        ledger_sha = rejected_input_sha(previous_attempts)
    safe_id = 'rejected-' + digest([input_sha, ledger_sha, rejected_input_sha(run_id)])[:24]
    if safe_id in {a['attempt_id'] for a in previous}:
        prefix = safe_id
        for index in range(64):
            safe_id = prefix + '-' + str(index)
            if safe_id not in {a['attempt_id'] for a in previous}:
                break
    try:
        token(run_id)
        require(ledger_sha is None, 'invalid previous attempt ledger')
        require(run_id not in {a['attempt_id'] for a in previous}, 'duplicate current attempt')
        validate_fixture_input(data)
        if data['evidence_status'] != 'synthetic_functional':
            return static_receipt('historical_unavailable', input_sha=input_sha, attempt_id=run_id, previous=previous)
        report = _evaluate_fixture(data, run_id=run_id)
        report['attempts'] = [*previous, *report['attempts']]
        return validate_envelope(report)
    except (ValueError, TypeError, KeyError, ArithmeticError, RuntimeError):
        # Never reuse arbitrary caller metadata in this failure path. Valid
        # prior attempts survive; a malformed ledger is retained by digest.
        return static_receipt('rejected_input', input_sha=input_sha,
                              attempt_id=safe_id, previous=previous, ledger_sha=ledger_sha)


def planned_fixture(data, *, run_id):
    """Canonical UI planned state; validates inputs but does no optimization."""
    token(run_id); validate_fixture_input(data)
    require(data['evidence_status'] == 'synthetic_functional', 'synthetic plan only')
    report = _envelope(run_id, 'fantasy_xc', evidence('synthetic_functional'),
        {'sources': [*data['sources'], *decision_sources()],
         'inputs': [{'path': 'supplied-fixture', 'sha256': digest(data)}]},
        data['chronology'], data['cohort'], data['arms'],
        [{'attempt_id': run_id, 'status': 'not_run', 'reason': PLANNED_REASON,
          'source_sha256': implementation_source()['sha256']}])
    report['coverage'] = {'attempted_events': 1, 'forecast_rows': len(data['rows']),
                         'known_outcomes': 0, 'unknown_outcomes': len(data['rows']), 'unforecast_truth_rows': 0}
    for key in ('athlete_points', 'team_decision'):
        report['results'][key] = section('not_run', PLANNED_REASON)
    return validate_envelope(report)


ARCHIVE_AGGREGATE_SHA = '3caeb870633fea7170cd6fce26c102147fd554e979f9a676333a89e2a2192a5b'
ARCHIVE_MANIFEST_SHA = '10d4bbb114fb316504d1fbf734f4fc1eab8a4e51bcf8ecc12fc9f1a8b47ee848'


def retained_nine_event_report(research_root):
    """Bounded import from the frozen approved summaries, no row ledger reads."""
    root = Path(research_root)
    resumed = root / 'model-covered-baseline-resumed-20261208'
    manifest = read_pinned(resumed / 'SHA256SUMS.json', ARCHIVE_MANIFEST_SHA)
    pins = {f['path']: f['sha256'] for f in manifest['files']}
    aggregate = read_pinned(resumed / 'aggregate.json', ARCHIVE_AGGREGATE_SHA)
    receipt = read_pinned(resumed / 'execution-receipt.json', pins['execution-receipt.json'])
    failed_path = root / 'model-covered-baseline-execution-20261208' / 'failure.json'
    failed_raw = failed_path.read_bytes()
    # This exact failed-attempt receipt is separately pinned in the adapter.
    require(hashlib.sha256(failed_raw).hexdigest() == ARCHIVE_FAILURE_SHA, 'failure receipt changed')
    failed = json.loads(failed_raw)
    require(failed['status'] == 'failed_no_retry' and receipt['status'] == 'completed_once', 'attempt status changed')
    refs = [{'path': 'covered-diagnostic/manifest', 'sha256': ARCHIVE_MANIFEST_SHA},
            {'path': 'covered-diagnostic/aggregate', 'sha256': ARCHIVE_AGGREGATE_SHA},
            {'path': 'covered-diagnostic/receipt', 'sha256': pins['execution-receipt.json']},
            {'path': 'covered-diagnostic/initial-failure', 'sha256': ARCHIVE_FAILURE_SHA}]
    attempts = [{'attempt_id': 'initial-guard-failure', 'status': 'failed',
                 'reason': failed['reason'], 'source_sha256': ARCHIVE_FAILURE_SHA},
                {'attempt_id': 'resumed-covered-diagnostic', 'status': 'completed',
                 'reason': 'retained completed_once receipt', 'source_sha256': pins['execution-receipt.json']}]
    report = import_covered_diagnostic(aggregate, run_id='covered-nine-20261208',
        provenance={'sources': refs, 'inputs': [
            {'path': name, 'sha256': pin} for name, pin in receipt['input_and_source_hashes_verified'].items()]}, attempts=attempts)
    require(report['coverage'] == {'attempted_events': 9, 'forecast_rows': 774, 'known_outcomes': 733,
            'unknown_outcomes': 41, 'unforecast_truth_rows': 34}, 'frozen cohort changed')
    return validate_envelope(report)

ARCHIVE_FAILURE_SHA = '42e608113a0cd35c617a66f5e530163f247de55d397358d07f018ad775799d77'
