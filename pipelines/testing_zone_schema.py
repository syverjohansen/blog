"""Closed, bounded display contract. Structural validation is not authentication."""
from __future__ import annotations
from datetime import datetime
import hashlib
import json
import math
import re

SCHEMA = 'nordicnumbers.testing-zone/v1'
LABEL = 'EXPOSED_RETROSPECTIVE_COVERED_CLASSIFIED_DIAGNOSTIC_ONLY'
STATUSES = {'completed', 'unavailable', 'failed', 'not_run'}
WINDOW_KEYS = ('train_end', 'selection_start', 'selection_end', 'calibration_start', 'calibration_end', 'test_start', 'test_end')
COVERAGE_KEYS = {'attempted_events', 'forecast_rows', 'known_outcomes', 'unknown_outcomes', 'unforecast_truth_rows'}
SECTION_KEYS = {'athlete_points', 'team_decision', 'archived_diagnostic'}
EVIDENCE = {
    'synthetic_functional': ('SYNTHETIC FUNCTIONAL TEST ONLY', [
        'no historical performance or production improvement claim',
        'scored outcomes must use the same frozen scoring rules as forecasts']),
    'exposed_retrospective': (LABEL, [
        'not full-field, causal, market, heldout or improvement evidence',
        'pre-start availability and information cutoff unverified',
        'unknown targets remain NULL; original forecast N retained']),
    'historical_unavailable': ('HISTORICAL EVIDENCE NOT AUTHENTICATED', [
        'historical prices, roster, participation and retention not authenticated']),
    'rejected_input': ('FAILED OFFLINE INPUT/DECISION VALIDATION', [
        'no performance claim; rejected input retained by digest only']),
}
NOT_APPLICABLE = 'not applicable to this track'
ARCHIVE_REASON = 'unchanged import: entry-mean Brier/ECE within event, equal-event mean within sport; no rescoring'
FAILED_REASON = 'input/decision validation failed; rejected input retained by digest only'
HISTORY_REASON = 'historical prices, roster, participation and retention not authenticated'
POINT_REASON = 'unknown outcomes excluded with coverage retained'
TEAM_REASON = 'frozen forecasts only; missing selected outcome makes team total NULL'
PLANNED_REASON = 'synthetic planned only'
ATTEMPT_REASONS = {
    'source_format_or_execution_guard_failed', 'retained completed_once receipt',
    'synthetic offline evaluation completed', 'historical evidence unavailable',
    'missing frozen capture', FAILED_REASON, PLANNED_REASON,
}
RESULT_REASONS = {NOT_APPLICABLE, ARCHIVE_REASON, FAILED_REASON, HISTORY_REASON,
                  POINT_REASON, TEAM_REASON, PLANNED_REASON} | {
    'missing frozen ' + key + ' capture' for key in ('prices', 'roster', 'participation', 'forecasts')}
FANTASY_SOURCE_PATHS = {'synthetic-rules-and-frozen-means', 'pipelines/testing_zone.py',
    'pipelines/testing_zone_schema.py', 'pipelines/cross_country_fantasy_optimizer.py',
    'pipelines/cross_country_fantasy_contract.py'}
FANTASY_INPUT_PATHS = {'supplied-fixture', 'rejected-supplied-fixture', 'rejected-attempt-ledger'}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def obj(value, keys):
    require(type(value) is dict and set(value) == set(keys), 'closed object required')


def seq(value, low=0, high=128):
    require(type(value) is list and low <= len(value) <= high, 'bounded list required')


def token(value):
    require(type(value) is str and re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9_-]{0,79}', value) is not None, 'safe identifier required')


def text(value):
    require(type(value) is str and re.fullmatch(r'[A-Za-z0-9][A-Za-z0-9 ._-]{0,119}', value) is not None, 'bounded display label required')


def pin(value):
    require(type(value) is str and re.fullmatch(r'[0-9a-f]{64}', value) is not None, 'SHA256 required')


def integer(value, maximum=1000000):
    require(type(value) is int and 0 <= value <= maximum, 'bounded nonnegative integer required')


def number(value, maximum=1e12, signed=False):
    require(type(value) in (int, float) and math.isfinite(value) and
            (-maximum if signed else 0) <= value <= maximum, 'bounded finite number required')


def digest(value):
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode()).hexdigest()


def utc(value):
    require(type(value) is str and len(value) <= 32 and
            re.fullmatch(r'\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(?:Z|\+00:00)', value) is not None, 'UTC timestamp required')
    return datetime.fromisoformat(value.replace('Z', '+00:00'))


def evidence(kind):
    label, limits = EVIDENCE[kind]
    return {'status': kind, 'label': label, 'limitations': list(limits)}


def chronology(value, kind):
    obj(value, {'information_cutoff_at', 'split', 'windows'})
    if kind != 'synthetic_functional':
        require(value == {'information_cutoff_at': None, 'split': kind, 'windows': None}, 'unknown chronology required')
        return
    require(value['split'] == 'synthetic_test', 'synthetic split required')
    obj(value['windows'], WINDOW_KEYS)
    b = [utc(value['windows'][key]) for key in WINDOW_KEYS]
    require(b[0] < b[1] <= b[2] < b[3] <= b[4] < b[5] <= b[6], 'chronological separation required')
    require(b[5] <= utc(value['information_cutoff_at']) < b[6], 'cutoff outside test window')


def arms(value, archive=False):
    obj(value, {'baseline', 'candidate'})
    if archive:
        require(value == ARCHIVE_ARMS, 'archive arm identity changed')
        return
    for arm in value.values():
        obj(arm, {'id', 'label'}); token(arm['id']); text(arm['label'])
    require(value['baseline']['id'] != value['candidate']['id'], 'distinct arms required')


def attempts(value):
    seq(value, 1, 64)
    ids = []
    for attempt in value:
        obj(attempt, {'attempt_id', 'status', 'reason', 'source_sha256'})
        token(attempt['attempt_id']); pin(attempt['source_sha256'])
        require(type(attempt['status']) is str and attempt['status'] in STATUSES, 'invalid attempt status')
        require(type(attempt['reason']) is str and attempt['reason'] in ATTEMPT_REASONS, 'static attempt reason required')
        compatible = {'completed': {'retained completed_once receipt', 'synthetic offline evaluation completed'},
            'unavailable': {'historical evidence unavailable', 'missing frozen capture'},
            'not_run': {PLANNED_REASON}, 'failed': {'source_format_or_execution_guard_failed', FAILED_REASON}}
        require(attempt['reason'] in compatible[attempt['status']], 'attempt reason/status mismatch')
        ids.append(attempt['attempt_id'])
    require(len(set(ids)) == len(ids), 'unique attempt identity required')


def refs(value, allowed):
    seq(value, 1, 16)
    seen = set()
    for ref in value:
        obj(ref, {'path', 'sha256'})
        require(type(ref['path']) is str and ref['path'] in allowed, 'approved logical reference required')
        require(ref['path'] not in seen, 'duplicate reference')
        seen.add(ref['path']); pin(ref['sha256'])


def coverage(value):
    obj(value, COVERAGE_KEYS)
    for n in value.values(): integer(n)
    require(value['known_outcomes'] + value['unknown_outcomes'] == value['forecast_rows'], 'coverage mismatch')


def archive_metrics(value):
    obj(value, {'sport_event_macro', 'sport_sex_event_macro'})
    groups = {'sport_event_macro': {'biathlon': 3, 'cross-country': 6},
              'sport_sex_event_macro': {'biathlon|ladies': 2, 'biathlon|men': 1,
                                       'cross-country|ladies': 3, 'cross-country|men': 3}}
    for key, group in groups.items():
        obj(value[key], group)
        for name, count in group.items():
            record = value[key][name]
            obj(record, {'attempted_events', 'label', 'targets'})
            integer(record['attempted_events'], 9)
            require(record['attempted_events'] == count and record['label'] == LABEL, 'archive group changed')
            obj(record['targets'], {'win', 'podium'})
            for metric in record['targets'].values():
                obj(metric, {'available_events', 'unavailable_events', 'model_brier', 'uniform_brier',
                    'model_minus_uniform', 'model_ece', 'uniform_ece'})
                integer(metric['available_events'], count); integer(metric['unavailable_events'], count)
                require(metric['available_events'] + metric['unavailable_events'] == count, 'paired event denominator mismatch')
                for field in ('model_brier', 'uniform_brier', 'model_ece', 'uniform_ece'): number(metric[field], 1)
                number(metric['model_minus_uniform'], 1, signed=True)
                require(math.isclose(metric['model_minus_uniform'], metric['model_brier']-metric['uniform_brier'], abs_tol=1e-15), 'archive delta inconsistent')
    require(digest(value) == ARCHIVE_METRICS_SHA, 'only unchanged approved archive metrics supported')


def point_metrics(value, cov):
    obj(value, {'baseline', 'candidate', 'weighting', 'paired_rows', 'unknown_rows'})
    require(value['weighting'] == 'paired_known_athlete_mean', 'point weighting changed')
    integer(value['paired_rows']); integer(value['unknown_rows'])
    require(value['paired_rows'] == cov['known_outcomes'] > 0 and value['unknown_rows'] == cov['unknown_outcomes'], 'paired athlete denominator mismatch')
    for arm in ('baseline', 'candidate'):
        obj(value[arm], {'mae', 'rmse'})
        number(value[arm]['mae']); number(value[arm]['rmse'])
        require(value[arm]['rmse'] + 1e-10 >= value[arm]['mae'], 'RMSE below MAE')


def team_metrics(value, cov):
    obj(value, {'baseline', 'candidate', 'objective', 'constraints'})
    obj(value['constraints'], {'budget', 'men', 'ladies'})
    for v in value['constraints'].values(): integer(v)
    require(value['objective'] == 'normal' and value['constraints'] == {'budget': 100000, 'men': 8, 'ladies': 8}, 'team constraints changed')
    for arm in ('baseline', 'candidate'):
        metric = value[arm]
        obj(metric, {'predicted_points', 'realized_points', 'selected_known', 'selected_unknown',
                     'cost', 'roster_size', 'selected_fis_codes', 'selected_sexes'})
        number(metric['predicted_points']); integer(metric['cost'], 100000)
        require(metric['cost'] >= 16, 'positive per-athlete team cost required')
        for field in ('selected_known', 'selected_unknown', 'roster_size'): integer(metric[field], 16)
        require(metric['roster_size'] == 16 and metric['selected_known'] + metric['selected_unknown'] == 16, 'selected counts inconsistent')
        require(metric['selected_known'] <= cov['known_outcomes'] and metric['selected_unknown'] <= cov['unknown_outcomes'], 'selected coverage inconsistent')
        codes = metric['selected_fis_codes']; sexes = metric['selected_sexes']
        seq(codes, 16, 16); seq(sexes, 16, 16)
        for code in codes: require(type(code) is str and re.fullmatch(r'[0-9]{1,12}', code) is not None, 'numeric identity required')
        require(len(set(codes)) == 16 and sexes.count('M') == sexes.count('L') == 8, 'unique 8+8 roster required')
        if metric['selected_unknown']:
            require(metric['realized_points'] is None, 'unknown selected outcome requires NULL total')
        else:
            number(metric['realized_points'])


def validate_envelope(report):
    obj(report, {'schema_version', 'run_id', 'track', 'status', 'evidence', 'provenance',
                 'chronology', 'cohort', 'arms', 'attempts', 'coverage', 'results', 'adoption_eligible'})
    require(report['schema_version'] == SCHEMA and report['adoption_eligible'] is False, 'version/adoption mismatch')
    token(report['run_id'])
    require(type(report['track']) is str and report['track'] in {'race_probability', 'fantasy_xc'}, 'invalid track')
    require(type(report['status']) is str and report['status'] in STATUSES, 'invalid status')
    obj(report['evidence'], {'status', 'label', 'limitations'})
    kind = report['evidence']['status']
    require(type(kind) is str and kind in EVIDENCE, 'invalid evidence class')
    require(report['evidence'] == evidence(kind), 'fixed evidence label/limitations required')
    chronology(report['chronology'], kind)
    obj(report['provenance'], {'sources', 'inputs'})
    attempts(report['attempts']); coverage(report['coverage'])
    require(report['attempts'][-1]['status'] == report['status'], 'latest attempt/run status mismatch')
    obj(report['results'], SECTION_KEYS)
    for result in report['results'].values():
        obj(result, {'status', 'reason', 'metrics'})
        require(type(result['status']) is str and result['status'] in STATUSES, 'invalid section status')
        require(type(result['reason']) is str and result['reason'] in RESULT_REASONS, 'static section reason required')
        require(result['status'] == 'completed' or result['metrics'] is None, 'unevaluated metrics must be NULL')
    if report['track'] == 'race_probability':
        require(kind == 'exposed_retrospective' and report['status'] == 'completed', 'approved retrospective archive only')
        require(report['run_id'] == 'covered-nine-20261208' and report['cohort'] == {'id': 'covered-classified-fixed-nine', 'targets': ['win', 'podium']}, 'archive cohort changed')
        require(report['provenance'] == ARCHIVE_PROVENANCE and report['attempts'] == ARCHIVE_ATTEMPTS and report['coverage'] == ARCHIVE_COVERAGE, 'archive evidence changed')
        # Equality above plus closed schemas below reject bool/numeric aliases.
        for group in ('sources', 'inputs'): refs(report['provenance'][group], {r['path'] for r in ARCHIVE_PROVENANCE[group]})
        arms(report['arms'], archive=True)
        for key in ('athlete_points', 'team_decision'):
            require(report['results'][key] == {'status': 'not_run', 'reason': NOT_APPLICABLE, 'metrics': None}, 'archive has unrelated results')
        result = report['results']['archived_diagnostic']
        require(result['status'] == 'completed' and result['reason'] == ARCHIVE_REASON, 'archive result changed')
        archive_metrics(result['metrics'])
        return report
    require(kind != 'exposed_retrospective', 'archive evidence cannot describe fantasy')
    obj(report['cohort'], {'id', 'event_id'}); token(report['cohort']['id']); token(report['cohort']['event_id'])
    arms(report['arms'])
    refs(report['provenance']['sources'], FANTASY_SOURCE_PATHS)
    refs(report['provenance']['inputs'], FANTASY_INPUT_PATHS)
    require(report['results']['archived_diagnostic'] == {'status': 'not_run', 'reason': NOT_APPLICABLE, 'metrics': None}, 'fantasy cannot carry archive results')
    points, team = (report['results'][key] for key in ('athlete_points', 'team_decision'))
    if kind in {'historical_unavailable', 'rejected_input'}:
        required = 'unavailable' if kind == 'historical_unavailable' else 'failed'
        reason = HISTORY_REASON if kind == 'historical_unavailable' else FAILED_REASON
        require(report['status'] == required and points == team == {'status': required, 'reason': reason, 'metrics': None}, 'unevaluated evidence cannot carry results')
        require(report['cohort'] == {'id': kind, 'event_id': 'unvalidated'} and report['arms'] == unavailable_arms(), 'static unevaluated metadata required')
        require(all(n == 0 for n in report['coverage'].values()), 'unvalidated coverage must be empty')
    elif report['status'] == 'completed':
        require(report['coverage']['attempted_events'] == 1 and 16 <= report['coverage']['forecast_rows'] <= 64 and report['coverage']['unforecast_truth_rows'] == 0, 'fixture population invalid')
        require(team['status'] == 'completed' and team['reason'] == TEAM_REASON, 'completed team required')
        team_metrics(team['metrics'], report['coverage'])
        require(points['reason'] == POINT_REASON, 'point scope required')
        if report['coverage']['known_outcomes']:
            require(points['status'] == 'completed', 'known points must be evaluated')
            point_metrics(points['metrics'], report['coverage'])
        else:
            require(points['status'] == 'unavailable' and points['metrics'] is None, 'unknown point metrics must be NULL')
    elif report['status'] == 'not_run':
        require(report['coverage']['attempted_events'] == 1 and 16 <= report['coverage']['forecast_rows'] <= 64 and report['coverage']['known_outcomes'] == report['coverage']['unforecast_truth_rows'] == 0, 'planned coverage required')
        require(points == team == {'status': 'not_run', 'reason': PLANNED_REASON, 'metrics': None}, 'planned results required')
    else:
        require(report['coverage']['attempted_events'] == 1 and 16 <= report['coverage']['forecast_rows'] <= 64 and report['coverage']['known_outcomes'] == report['coverage']['unforecast_truth_rows'] == 0, 'unevaluated coverage required')
        require(report['status'] == 'unavailable' and points['status'] == team['status'] == 'unavailable' and points['reason'] == team['reason'] and points['reason'].startswith('missing frozen '), 'missing capture only')
    json.dumps(report, allow_nan=False)
    return report


def unavailable_arms():
    return {'baseline': {'id': 'unvalidated-baseline', 'label': 'Unvalidated baseline'},
            'candidate': {'id': 'unvalidated-candidate', 'label': 'Unvalidated candidate'}}
ARCHIVE_METRICS_SHA = 'd6e5495885ee7586208c54364ee71254a91de99befae275fd6bdd21294cbdb6a'
ARCHIVE_PROVENANCE = {'sources': [{'path': 'covered-diagnostic/manifest',
              'sha256': '10d4bbb114fb316504d1fbf734f4fc1eab8a4e51bcf8ecc12fc9f1a8b47ee848'},
             {'path': 'covered-diagnostic/aggregate',
              'sha256': '3caeb870633fea7170cd6fce26c102147fd554e979f9a676333a89e2a2192a5b'},
             {'path': 'covered-diagnostic/receipt',
              'sha256': '4195d2dd078ae113bd74e45a9bc5e67f262a6b0e6375d0fbfd78129ca6708411'},
             {'path': 'covered-diagnostic/initial-failure',
              'sha256': '42e608113a0cd35c617a66f5e530163f247de55d397358d07f018ad775799d77'}],
 'inputs': [{'path': 'evaluation/2026-11-30-baseline/events.json',
             'sha256': 'ab6cfde1e35783aa9f2df8fe2844ef387abc1a70b818783dc8f53cc2286d8826'},
            {'path': 'evaluation/2026-11-30-baseline/inputs.json',
             'sha256': 'e15f1db8bff9addb7a630cad6e63d869d8684141502bac15dbcf6eac8ba3261d'},
            {'path': 'research/model-covered-baseline-execution-20261208/covered_baseline.py',
             'sha256': 'a75a08278ef20587dca3a193548f2ecec030e9df4a46e2ff04608a5210f8734a'},
            {'path': 'research/model-covered-baseline-execution-20261208/test_covered_baseline.py',
             'sha256': 'f4768e9ea68b097f2de90798fb5a36f52411bed8028bca72d29335c0677c4872'}]}
ARCHIVE_ATTEMPTS = [{'attempt_id': 'initial-guard-failure',
  'status': 'failed',
  'reason': 'source_format_or_execution_guard_failed',
  'source_sha256': '42e608113a0cd35c617a66f5e530163f247de55d397358d07f018ad775799d77'},
 {'attempt_id': 'resumed-covered-diagnostic',
  'status': 'completed',
  'reason': 'retained completed_once receipt',
  'source_sha256': '4195d2dd078ae113bd74e45a9bc5e67f262a6b0e6375d0fbfd78129ca6708411'}]
ARCHIVE_ARMS = {'baseline': {'id': 'original-field-uniform', 'label': '1/N Win; 3/N Podium, original N'},
 'candidate': {'id': 'archived-racepicks', 'label': 'Unchanged archived RacePicks'}}
ARCHIVE_COVERAGE = {'attempted_events': 9,
 'forecast_rows': 774,
 'known_outcomes': 733,
 'unknown_outcomes': 41,
 'unforecast_truth_rows': 34}


def validate_fixture_input(data):
    """Reject caller shape and bounds before any optimization or metadata copy."""
    obj(data, {'evidence_status', 'sources', 'chronology', 'event_start_at', 'cohort',
        'arms', 'rows', 'roster', 'prices', 'participation', 'forecasts', 'scoring', 'captures', 'outcomes'})
    require(type(data['evidence_status']) is str and data['evidence_status'] in
        {'synthetic_functional', 'historical_unavailable', 'retained_pre_race_verified'}, 'supported input evidence class required')
    refs(data['sources'], FANTASY_SOURCE_PATHS)
    chronology(data['chronology'], 'synthetic_functional')
    cutoff = utc(data['chronology']['information_cutoff_at'])
    start = utc(data['event_start_at'])
    require(cutoff < start <= utc(data['chronology']['windows']['test_end']), 'event chronology invalid')
    obj(data['cohort'], {'id', 'event_id'}); token(data['cohort']['id']); token(data['cohort']['event_id'])
    arms(data['arms'])
    seq(data['rows'], 16, 64); seq(data['roster'], 16, 64)
    for row in data['rows']:
        obj(row, {'fis_code', 'sex', 'canonical_athlete_id'})
        require(type(row['fis_code']) is str and re.fullmatch(r'[0-9]{1,12}', row['fis_code']) is not None, 'numeric identity required')
        token(row['canonical_athlete_id'])
        require(type(row['sex']) is str and row['sex'] in {'M', 'L'}, 'invalid sex')
    require(data['roster'] == [r['fis_code'] for r in data['rows']] and len(set(data['roster'])) == len(data['rows']), 'ordered unique roster required')
    for field in ('prices', 'participation', 'forecasts'): obj(data[field], data['roster'])
    for code in data['roster']:
        integer(data['prices'][code], 100000); require(data['prices'][code] > 0, 'positive price required')
        require(type(data['participation'][code]) is bool, 'prospective participation required')
        obj(data['forecasts'][code], {'baseline', 'candidate'})
        for n in data['forecasts'][code].values(): number(n)
    obj(data['scoring'], {'target', 'rules', 'sha256'})
    require(data['scoring']['target'] == 'already_scored_weekend_points', 'point target required')
    rules = data['scoring']['rules']; obj(rules, {'id', 'unit', 'aggregation'})
    require(rules == {'id': 'SYNTHETIC-ONLY', 'unit': 'fixture_weekend_points',
        'aggregation': 'sum of separately scored individual events; no bonuses'}, 'synthetic scoring rules required')
    pin(data['scoring']['sha256']); require(data['scoring']['sha256'] == digest(rules), 'rules hash mismatch')
    obj(data['captures'], {'prices', 'roster', 'participation', 'forecasts'})
    for key, capture in data['captures'].items():
        if capture is None: continue
        obj(capture, {'observed_at', 'sha256'}); pin(capture['sha256'])
        require(utc(capture['observed_at']) <= cutoff and capture['sha256'] == digest(data[key]), 'late or changed capture')
    obj(data['outcomes'], {'points', 'observed_at', 'scoring_sha256'})
    require(type(data['outcomes']['points']) is dict and set(data['outcomes']['points']) <= set(data['roster']), 'outcome pool mismatch')
    for value in data['outcomes']['points'].values():
        if value is not None: number(value)
    require(utc(data['outcomes']['observed_at']) >= start, 'outcome before event')
    pin(data['outcomes']['scoring_sha256'])
    require(data['outcomes']['scoring_sha256'] == data['scoring']['sha256'], 'outcome scoring mismatch')
    return data
