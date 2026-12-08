"""Offline Testing Zone envelopes. No fitting, acquisition, publication or adoption.

The archive adapter copies existing summaries; the fantasy adapter is deliberately
synthetic-only until independently retained historical decision inputs exist.
"""
from __future__ import annotations

from copy import deepcopy
from datetime import datetime
import hashlib
import json
import math
from pathlib import Path
from statistics import mean

from pipelines.cross_country_fantasy_contract import validate_team, BUDGET
from pipelines.cross_country_fantasy_optimizer import _normalized_rows, _optimize_objective

SCHEMA = 'nordicnumbers.testing-zone/v1'
LABEL = 'EXPOSED_RETROSPECTIVE_COVERED_CLASSIFIED_DIAGNOSTIC_ONLY'
STATUSES = {'completed', 'unavailable', 'failed', 'not_run'}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode()).hexdigest()


def descriptor(path, raw):
    return {'path': path, 'sha256': hashlib.sha256(raw).hexdigest()}


def implementation_source():
    return descriptor('pipelines/testing_zone.py', Path(__file__).read_bytes())


def decision_sources():
    return [descriptor('pipelines/' + name, Path(__file__).with_name(name).read_bytes())
            for name in ('testing_zone.py', 'cross_country_fantasy_optimizer.py', 'cross_country_fantasy_contract.py')]


def rejected_input_sha(value):
    # Invalid nonfinite JSON numbers can still leave a rejection receipt. This
    # hash is never a canonical accepted-input hash and no scores are emitted.
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=True).encode()).hexdigest()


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


def envelope(run_id, track, evidence, provenance, chronology, cohort, arms, attempts):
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
    report = envelope(run_id, 'race_probability',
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
    return report


def utc(value):
    parsed = datetime.fromisoformat(value.replace('Z', '+00:00'))
    require(parsed.utcoffset() is not None, 'timezone required')
    return parsed


def finite(value):
    require(type(value) in (int, float) and math.isfinite(value) and value >= 0, 'finite nonnegative points required')
    return value


def _evaluate_fixture(data, *, run_id):
    """Evaluate frozen means + normal teams on a synthetic weekend only.

    Outcomes are separately supplied scored weekend totals bound to a scoring
    specification, never used for eligibility, forecast values or selection.
    This is not an implementation of FantasyXC's external scoring rules.
    """
    input_sha = digest(data)
    attempts = [{'attempt_id': run_id, 'status': 'not_run', 'reason': 'offline fixture evaluation', 'source_sha256': implementation_source()['sha256']}]
    report = envelope(run_id, 'fantasy_xc',
        {'status': data['evidence_status'], 'label': 'SYNTHETIC FUNCTIONAL TEST ONLY',
         'limitations': ['no historical performance or production improvement claim',
                         'scored outcomes must use the same frozen scoring rules as forecasts']},
        {'sources': [*data['sources'], *decision_sources()], 'inputs': [{'path': 'supplied-fixture', 'sha256': input_sha}]},
        data['chronology'], data['cohort'], data['arms'], attempts)
    rows = data['rows']
    report['coverage'] = {'attempted_events': 1, 'forecast_rows': len(rows), 'known_outcomes': 0,
                          'unknown_outcomes': len(rows), 'unforecast_truth_rows': 0}
    # No self-attested historical eligibility is promoted into evaluation.
    if data['evidence_status'] != 'synthetic_functional':
        report['status'] = 'unavailable'
        report['evidence'].update(status='historical_unavailable', label='HISTORICAL EVIDENCE NOT AUTHENTICATED')
        for key in ('athlete_points', 'team_decision'):
            report['results'][key] = section('unavailable', 'historical prices, roster, participation and retention not authenticated')
        report['attempts'][0].update(status='unavailable', reason='historical evidence unavailable')
        return report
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
            'cost': cost, 'roster_size': len(codes), 'selected_fis_codes': codes}
    point_metrics['weighting'] = 'paired_known_athlete_mean'
    team_metrics.update(objective='normal', constraints={'budget': BUDGET, 'men': 8, 'ladies': 8})
    report['results']['athlete_points'] = section('completed' if known else 'unavailable', 'unknown outcomes excluded with coverage retained', point_metrics if known else None)
    report['results']['team_decision'] = section('completed', 'frozen forecasts only; missing selected outcome makes team total NULL', team_metrics)
    report['status'] = 'completed'
    report['attempts'][0].update(status='completed', reason='synthetic offline evaluation completed')
    return report


def validate_envelope(report):
    """Validate the common display/result record; does not authenticate evidence."""
    require(set(report) == {'schema_version', 'run_id', 'track', 'status', 'evidence', 'provenance',
        'chronology', 'cohort', 'arms', 'attempts', 'coverage', 'results', 'adoption_eligible'}, 'unknown/missing envelope fields')
    require(report['schema_version'] == SCHEMA and report['adoption_eligible'] is False, 'version/adoption mismatch')
    require(report['status'] in STATUSES, 'invalid run status')
    require(report['evidence']['status'] in {'synthetic_functional', 'exposed_retrospective', 'historical_unavailable'}, 'unsupported evidence class')
    require(isinstance(report['cohort'].get('id'), str) and report['cohort']['id'], 'cohort identity required')
    require(report['attempts'][-1]['status'] == report['status'], 'latest attempt/run status mismatch')
    require(set(report['arms']) == {'baseline', 'candidate'}, 'two arms required')
    for arm in report['arms'].values():
        require(set(arm) == {'id', 'label'} and all(isinstance(v, str) and v for v in arm.values()), 'arm identity required')
    envelope(report['run_id'], report['track'], report['evidence'], report['provenance'],
             report['chronology'], report['cohort'], report['arms'], report['attempts'])
    for group in ('sources', 'inputs'):
        require(report['provenance'][group], 'source/input provenance required')
        for ref in report['provenance'][group]:
            require(set(ref) == {'path', 'sha256'} and isinstance(ref['path'], str), 'invalid provenance')
            pin = ref['sha256']
            require(isinstance(pin, str) and len(pin) == 64 and all(c in '0123456789abcdef' for c in pin), 'invalid provenance hash')
    require(set(report['results']) == {'athlete_points', 'team_decision', 'archived_diagnostic'}, 'invalid result sections')
    for value in report['results'].values():
        require(set(value) == {'status', 'reason', 'metrics'}, 'invalid result record')
        section(value['status'], value['reason'], value['metrics'])
    coverage = report['coverage']
    require(set(coverage) == {'attempted_events', 'forecast_rows', 'known_outcomes', 'unknown_outcomes', 'unforecast_truth_rows'}, 'coverage denominator required')
    require(all(type(n) is int and n >= 0 for n in coverage.values()), 'invalid coverage count')
    require(coverage['known_outcomes'] + coverage['unknown_outcomes'] == coverage['forecast_rows'], 'coverage mismatch')
    json.dumps(report, allow_nan=False)
    return report



def fantasy_fixture(data, *, run_id, previous_attempts=()):
    """Retain failed attempts as records, never a successful-only intersection."""
    try:
        report = _evaluate_fixture(data, run_id=run_id)
    except (ValueError, KeyError, TypeError, ArithmeticError, RuntimeError) as error:
        report = envelope(run_id, 'fantasy_xc',
            {'status': 'synthetic_functional', 'label': 'FAILED OFFLINE INPUT/DECISION VALIDATION',
             'limitations': ['no performance claim; failed attempt retained']},
            {'sources': [*data.get('sources', []), *decision_sources()], 'inputs': [{'path': 'rejected-supplied-fixture', 'sha256': rejected_input_sha(data)}]},
            data.get('chronology', {}), data.get('cohort', {}), data.get('arms', {}),
            [{'attempt_id': run_id, 'status': 'failed', 'reason': type(error).__name__, 'source_sha256': implementation_source()['sha256']}])
        report['status'] = 'failed'
        count = len(data.get('rows', []))
        report['coverage'] = {'attempted_events': 1, 'forecast_rows': count, 'known_outcomes': 0,
                              'unknown_outcomes': count, 'unforecast_truth_rows': 0}
        for key in ('athlete_points', 'team_decision'):
            report['results'][key] = section('failed', 'input/decision validation failed; inspect private attempt inputs')
    report['attempts'] = [*deepcopy(previous_attempts), *report['attempts']]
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
