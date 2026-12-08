"""Offline-only controls: no R, fits, network, historical rows or SMTP."""
from copy import deepcopy
import json
from pathlib import Path
import tempfile
import unittest

from pipelines.testing_zone import (digest, fantasy_fixture, retained_nine_event_report,
    validate_envelope, import_covered_diagnostic, LABEL, read_pinned)


def fixture():
    rows = [{'fis_code': str(100+i), 'canonical_athlete_id': 'synthetic-'+str(i),
             'sex': 'M' if i < 9 else 'L'} for i in range(18)]
    codes = [r['fis_code'] for r in rows]
    data = {'evidence_status': 'synthetic_functional',
        'sources': [{'path': 'synthetic-rules-and-frozen-means', 'sha256': digest('synthetic fixture')}],
        'chronology': {'information_cutoff_at': '2026-12-05T08:00:00Z', 'split': 'synthetic_test',
          'windows': dict(zip(('train_end', 'selection_start', 'selection_end', 'calibration_start',
              'calibration_end', 'test_start', 'test_end'),
              ('2023-12-31T00:00:00Z', '2024-01-01T00:00:00Z', '2024-12-31T00:00:00Z',
               '2025-01-01T00:00:00Z', '2025-12-31T00:00:00Z', '2026-01-01T00:00:00Z', '2026-12-31T00:00:00Z')))},
        'event_start_at': '2026-12-05T10:00:00Z',
        'cohort': {'id': 'synthetic-normal-individual-weekend-18', 'event_id': 'SYNTHETIC-WEEKEND'},
        'arms': {'baseline': {'id': 'frozen-constant-mean', 'label': 'Synthetic frozen constant mean'},
                 'candidate': {'id': 'frozen-varying-mean', 'label': 'Synthetic frozen varying mean'}},
        'rows': rows, 'roster': codes, 'prices': {c: 5000 for c in codes},
        'participation': {c: True for c in codes},
        'forecasts': {c: {'baseline': 10, 'candidate': i+1} for i, c in enumerate(codes)},
        'scoring': {'target': 'already_scored_weekend_points',
                    'rules': {'id': 'SYNTHETIC-ONLY', 'unit': 'fixture_weekend_points',
                              'aggregation': 'sum of separately scored individual events; no bonuses'}},
        'captures': {}}
    data['scoring']['sha256'] = digest(data['scoring']['rules'])
    data['outcomes'] = {'points': {c: i+2 for i, c in enumerate(codes)},
        'observed_at': '2026-12-05T12:00:00Z', 'scoring_sha256': data['scoring']['sha256']}
    refresh(data)
    return data


def refresh(data):
    for key in ('prices', 'roster', 'participation', 'forecasts'):
        data['captures'][key] = {'observed_at': '2026-12-05T07:00:00Z', 'sha256': digest(data[key])}


class TestingZoneTests(unittest.TestCase):
    def test_real_optimizer_synthetic_means_and_roster(self):
        report = fantasy_fixture(fixture(), run_id='test')
        self.assertEqual(report['status'], 'completed')
        self.assertFalse(report['adoption_eligible'])
        points = report['results']['athlete_points']['metrics']
        self.assertEqual(points['candidate']['mae'], 1)
        self.assertEqual(points['candidate']['rmse'], 1)
        team = report['results']['team_decision']['metrics']
        self.assertEqual(team['candidate']['roster_size'], 16)
        self.assertEqual(team['candidate']['cost'], 80000)
        self.assertNotIn('100', team['candidate']['selected_fis_codes'])
        self.assertNotIn('109', team['candidate']['selected_fis_codes'])
        self.assertEqual(team['candidate']['predicted_points'], 160)
        self.assertEqual(team['candidate']['realized_points'], 176)

    def test_outcomes_never_select_team_or_change_predictions(self):
        data = fixture(); first = fantasy_fixture(data, run_id='before')
        data['outcomes']['points']['100'] = 100000
        changed = fantasy_fixture(data, run_id='after')
        for arm in ('baseline', 'candidate'):
            a = first['results']['team_decision']['metrics'][arm]
            b = changed['results']['team_decision']['metrics'][arm]
            self.assertEqual(a['selected_fis_codes'], b['selected_fis_codes'])
            self.assertEqual(a['predicted_points'], b['predicted_points'])

    def test_unknown_is_null_and_original_pool_remains(self):
        data = fixture(); data['outcomes']['points']['117'] = None
        del data['outcomes']['points']['100']
        report = fantasy_fixture(data, run_id='unknown')
        self.assertEqual(report['coverage']['forecast_rows'], 18)
        self.assertEqual(report['coverage']['unknown_outcomes'], 2)
        self.assertIsNone(report['results']['team_decision']['metrics']['candidate']['realized_points'])
        self.assertEqual(report['results']['athlete_points']['metrics']['candidate']['mae'], 1)
        data['outcomes']['points'] = {}
        empty = fantasy_fixture(data, run_id='empty')
        self.assertIsNone(empty['results']['athlete_points']['metrics'])
        self.assertEqual(empty['results']['athlete_points']['status'], 'unavailable')

    def test_no_historical_claim_from_self_attestation(self):
        data = fixture(); data['evidence_status'] = 'retained_pre_race_verified'
        report = fantasy_fixture(data, run_id='history')
        self.assertEqual(report['status'], 'unavailable')
        self.assertIsNone(report['results']['athlete_points']['metrics'])
        self.assertIsNone(report['results']['team_decision']['metrics'])

    def test_missing_capture_unavailable_not_zero(self):
        for key in ('prices', 'roster', 'participation', 'forecasts'):
            data = fixture(); data['captures'][key] = None
            report = fantasy_fixture(data, run_id=key)
            self.assertEqual(report['status'], 'unavailable')
            self.assertIsNone(report['results']['team_decision']['metrics'])

    def test_mutations_retained_as_failed_attempts(self):
        def change(data, name):
            if name == 'price_hash': data['prices']['100'] += 1
            if name == 'late': data['captures']['prices']['observed_at'] = '2026-12-05T11:00:00Z'
            if name == 'split': data['chronology']['windows']['train_end'] = '2025-12-31T00:00:00Z'
            if name == 'rules': data['outcomes']['scoring_sha256'] = '0'*64
            if name == 'budget': data['prices'] = {k: 10000 for k in data['prices']}; refresh(data)
            if name == 'duplicate': data['rows'][0] = deepcopy(data['rows'][1])
            if name == 'participation': data['participation']['100'] = False; refresh(data)
            if name == 'outcome': data['outcomes']['points']['outside'] = 10
            if name == 'nan': data['forecasts']['100']['candidate'] = float('inf')
        # Invalid inputs produce a failed receipt without metric values.
        for name in ('price_hash', 'late', 'split', 'rules', 'budget', 'duplicate', 'participation', 'outcome'):
            with self.subTest(name=name):
                data = fixture(); change(data, name)
                result = fantasy_fixture(data, run_id=name)
                self.assertEqual(result['status'], 'failed')
                self.assertIsNone(result['results']['team_decision']['metrics'])
                retry = fantasy_fixture(fixture(), run_id=name+'-corrected', previous_attempts=result['attempts'])
                self.assertEqual([a['status'] for a in retry['attempts']], ['failed', 'completed'])
        data = fixture(); change(data, 'nan')
        self.assertEqual(fantasy_fixture(data, run_id='nonfinite')['status'], 'failed')

    def test_shared_validator_blocks_silent_missing_zeros(self):
        for field in ('schema_version', 'adoption_eligible', 'coverage'):
            report = fantasy_fixture(fixture(), run_id='test')
            if field == 'schema_version': report[field] = 'v0'
            if field == 'adoption_eligible': report[field] = True
            if field == 'coverage': report[field]['unknown_outcomes'] = 99
            with self.assertRaises(ValueError): validate_envelope(report)
        report = fantasy_fixture(fixture(), run_id='test')
        report['results']['athlete_points']['status'] = 'unavailable'
        with self.assertRaises(ValueError): validate_envelope(report)

    def test_archive_import_does_not_rescore_or_change_old_metric_values(self):
        aggregate = {'label': LABEL, 'primary_fullfield_causal_market_adoption_eligible': False,
            'coverage': [{'event_id': 'synthetic', 'known_n': 2, 'unknown_n': 1, 'original_n': 3, 'unforecast_truth_n': 1}],
            'sport_event_macro': {'synthetic': {'targets': {'win': {'model_brier': .125}}}},
            'sport_sex_event_macro': {}}
        report = import_covered_diagnostic(aggregate, run_id='archive',
            provenance={'sources': [{'path': 'test', 'sha256': digest(aggregate)}],
                        'inputs': [{'path': 'test', 'sha256': digest(aggregate)}]},
            attempts=[{'attempt_id': 'failed', 'status': 'failed', 'reason': 'guard', 'source_sha256': digest('failed')},
                      {'attempt_id': 'completed', 'status': 'completed', 'reason': 'import', 'source_sha256': digest('completed')}])
        validate_envelope(report)
        self.assertEqual(report['results']['archived_diagnostic']['metrics']['sport_event_macro'], aggregate['sport_event_macro'])
        self.assertIsNone(report['chronology']['information_cutoff_at'])
        self.assertIsNone(report['chronology']['windows'])
        self.assertEqual(report['coverage']['unknown_outcomes'], 1)
        self.assertEqual(len(report['attempts']), 2)
        self.assertNotIn('coverage', report['results']['archived_diagnostic']['metrics'])

    def test_shipped_examples_are_valid_and_fixture_reproducible(self):
        directory = Path(__file__).resolve().parents[1]/'docs/examples/testing-zone'
        for name in ('fantasy-synthetic', 'covered-nine'):
            validate_envelope(json.loads((directory/(name+'.json')).read_text()))
        data = json.loads((directory/'fantasy-input.json').read_text())
        self.assertEqual(data, fixture())
        self.assertEqual(fantasy_fixture(data, run_id='synthetic-normal-18'),
                         json.loads((directory/'fantasy-synthetic.json').read_text()))
        archived = json.loads((directory/'covered-nine.json').read_text())
        self.assertEqual(archived['coverage'], {'attempted_events': 9, 'forecast_rows': 774,
            'known_outcomes': 733, 'unknown_outcomes': 41, 'unforecast_truth_rows': 34})
        self.assertEqual([a['status'] for a in archived['attempts']], ['failed', 'completed'])

    def test_summary_hash_and_duplicate_key_guard(self):
        with tempfile.TemporaryDirectory() as directory:
            p = Path(directory)/'test.json'; p.write_text('{"a":1,"a":2}')
            import hashlib
            with self.assertRaisesRegex(ValueError, 'duplicate'): read_pinned(p, hashlib.sha256(p.read_bytes()).hexdigest())
            with self.assertRaisesRegex(ValueError, 'hash'): read_pinned(p, '0'*64)


if __name__ == '__main__':
    unittest.main()
