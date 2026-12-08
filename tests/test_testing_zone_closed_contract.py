"""Independent-boundary regressions: fictional data only, no optimizer on rejects."""
from copy import deepcopy
import json
from pathlib import Path
import unittest
from unittest.mock import patch

from pipelines.testing_zone import fantasy_fixture, planned_fixture, validate_envelope, digest
from tests.test_testing_zone import fixture


class ClosedContractTests(unittest.TestCase):
    def setUp(self):
        self.base = fantasy_fixture(fixture(), run_id='fictional-independent')
        self.assertEqual(self.base['status'], 'completed')

    def reject(self, change):
        report = deepcopy(self.base); change(report)
        with self.assertRaises(ValueError): validate_envelope(report)

    def test_original_nine_serialized_reviewer_attacks(self):
        controls = [
            lambda r: r['results']['athlete_points']['metrics']['candidate'].update(mae=-1),
            lambda r: r['results']['athlete_points']['metrics']['candidate'].update(rmse='not a number'),
            lambda r: r['results']['athlete_points']['metrics'].pop('baseline'),
            lambda r: r.update(chronology={}),
            lambda r: r['arms']['candidate'].update(id=r['arms']['baseline']['id']),
            lambda r: r['evidence'].update(status='historical_unavailable',label='Historical evaluated evidence'),
            lambda r: r['evidence'].update(status='exposed_retrospective',label='Real historical evaluation'),
            lambda r: r['results']['team_decision']['metrics']['candidate'].update(selected_unknown=1,realized_points=999),
            lambda r: r['results']['athlete_points'].update(reason=True),
        ]
        for i, control in enumerate(controls):
            with self.subTest(control=i): self.reject(control)

    def test_every_nested_report_object_is_closed(self):
        examples = [self.base, json.loads((Path(__file__).parents[1]/'docs/examples/testing-zone/covered-nine.json').read_text())]
        def paths(value, prefix=()):
            if type(value) is dict:
                yield prefix
                for key, child in value.items(): yield from paths(child, (*prefix, key))
            if type(value) is list:
                for i, child in enumerate(value): yield from paths(child, (*prefix, i))
        count = 0
        for example in examples:
            for path in list(paths(example)):
                report = deepcopy(example); obj = report
                for key in path: obj = obj[key]
                obj['raw_private_payload'] = {'fictional_private_rows': [{'name': 'FICTIONAL ONLY', 'probability': .77}]}
                with self.subTest(path=path), self.assertRaises(ValueError): validate_envelope(report)
                count += 1
        self.assertGreater(count, 60)

    def test_metric_types_counts_and_denominators(self):
        for field in ('mae', 'rmse'):
            for invalid in (True, -1, '1', None, float('nan'), float('inf')):
                with self.subTest(field=field, value=invalid):
                    self.reject(lambda r: r['results']['athlete_points']['metrics']['baseline'].update({field: invalid}))
        for field, value in [('selected_known', True), ('cost', 100001), ('roster_size', 15),
            ('selected_unknown', 1), ('selected_fis_codes', ['100']*16), ('selected_sexes', ['M']*16)]:
            with self.subTest(field=field):
                self.reject(lambda r: r['results']['team_decision']['metrics']['baseline'].update({field: value}))
        for field in ('paired_rows', 'unknown_rows'):
            self.reject(lambda r: r['results']['athlete_points']['metrics'].update({field: 1}))
        self.reject(lambda r: r['results']['team_decision']['metrics']['constraints'].update(men=True))
        self.reject(lambda r: r['results']['team_decision']['metrics'].pop('candidate'))

    def test_fixed_evidence_and_track_chronology_matrix(self):
        for kind in ('historical_unavailable', 'exposed_retrospective', 'rejected_input'):
            self.reject(lambda r: r['evidence'].update(status=kind))
        self.reject(lambda r: r['evidence'].update(label='Historical evaluated evidence'))
        self.reject(lambda r: r.update(track='race_probability'))
        self.reject(lambda r: r['chronology'].update(windows=None))
        self.reject(lambda r: r['chronology'].update(information_cutoff_at=None))
        self.reject(lambda r: r['chronology']['windows'].update(train_end='2026-01-01T00:00:00Z'))
        self.reject(lambda r: r['results']['archived_diagnostic'].update(status='completed', metrics={}))

    def test_paths_urls_queries_and_extra_metadata_never_pass(self):
        for path in ('/private/fictional', '../fictional', 'https://example.invalid/?key=fictional',
                     'supplied-fixture?token=fictional', 'private/fictional-rows', 'C:\\fictional'):
            self.reject(lambda r: r['provenance']['inputs'][0].update(path=path))
        for field in ('attempts', 'cohort', 'arms', 'chronology', 'evidence', 'provenance'):
            self.reject(lambda r: r.update({field: None}))
        self.reject(lambda r: r['arms']['baseline'].update(label='/private/fictional'))
        self.reject(lambda r: r['attempts'][0].update(reason='https://example.invalid/key'))

    def test_malformed_input_always_has_safe_failed_receipt_before_optimizer(self):
        bad_inputs = [None, [], True, 'fictional', 5]
        for key in fixture():
            for invalid in (None, [], 'fictional'):
                data = fixture(); data[key] = invalid; bad_inputs.append(data)
        data = fixture(); data['cohort']['raw_private_payload'] = {'fictional_private_rows': [{'name': 'FICTIONAL ONLY', 'probability': .77}]}
        bad_inputs.append(data)
        for i, data in enumerate(bad_inputs):
            with self.subTest(input=i), patch('pipelines.testing_zone._optimize_objective', side_effect=AssertionError('optimizer must not run')):
                result = fantasy_fixture(data, run_id='fictional-malformed')
                self.assertEqual(result['status'], 'failed'); validate_envelope(result)
                self.assertEqual(result['evidence']['status'], 'rejected_input')
                self.assertNotIn('FICTIONAL ONLY', json.dumps(result))
                self.assertEqual(result['cohort'], {'id': 'rejected_input', 'event_id': 'unvalidated'})
                self.assertEqual(result['coverage']['forecast_rows'], 0)

    def test_every_nested_input_object_rejects_private_extra_before_optimizer(self):
        def paths(value, prefix=()):
            if type(value) is dict:
                yield prefix
                for key, child in value.items(): yield from paths(child, (*prefix, key))
            if type(value) is list:
                for i, child in enumerate(value): yield from paths(child, (*prefix, i))
        original = fixture()
        for path in list(paths(original)):
            data = deepcopy(original); target = data
            for key in path: target = target[key]
            target['raw_private_payload'] = 'FICTIONAL ONLY'
            with self.subTest(path=path), patch('pipelines.testing_zone._optimize_objective', side_effect=AssertionError('optimizer must not run')):
                result = fantasy_fixture(data, run_id='fictional-private')
            self.assertEqual(result['status'], 'failed'); validate_envelope(result)
            self.assertNotIn('FICTIONAL ONLY', json.dumps(result))

    def test_closed_previous_ledger_and_final_validation_failure(self):
        for extra in ({'raw_private_payload': 'FICTIONAL ONLY'}, {'reason': '/private/fictional'}):
            previous = deepcopy(self.base['attempts']); previous[0].update(extra)
            with patch('pipelines.testing_zone._optimize_objective', side_effect=AssertionError('optimizer must not run')):
                result = fantasy_fixture(fixture(), run_id='fictional-ledger', previous_attempts=previous)
            self.assertEqual(result['status'], 'failed'); validate_envelope(result)
            self.assertEqual(len(result['attempts']), 1)
            self.assertIn('rejected-attempt-ledger', [r['path'] for r in result['provenance']['inputs']])
            self.assertNotIn('FICTIONAL ONLY', json.dumps(result))
        def fail_final(report):
            if report['status'] == 'completed': raise ValueError('fictional final validation')
            return validate_envelope(report)
        with patch('pipelines.testing_zone.validate_envelope', side_effect=fail_final):
            result = fantasy_fixture(fixture(), run_id='fictional-final')
        self.assertEqual(result['status'], 'failed'); validate_envelope(result)
        corrected = fantasy_fixture(fixture(), run_id='fictional-corrected', previous_attempts=result['attempts'])
        self.assertEqual([a['status'] for a in corrected['attempts']], ['failed', 'completed'])

    def test_deep_rejected_json_and_digest_only_invalid_run_identity(self):
        data = fixture(); nested = None
        for _ in range(1500): nested = {'fictional': nested}
        data['cohort']['raw_private_payload'] = nested
        with patch('pipelines.testing_zone._optimize_objective', side_effect=AssertionError('optimizer must not run')):
            result = fantasy_fixture(data, run_id='fictional-deep')
        self.assertEqual(result['status'], 'failed'); validate_envelope(result)
        result = fantasy_fixture(None, run_id={'private': '/private/FICTIONAL'})
        validate_envelope(result)
        self.assertNotIn('/private/FICTIONAL', json.dumps(result))
        from pipelines.testing_zone import rejected_input_sha
        self.assertEqual(rejected_input_sha(fixture()), digest(fixture()))

    def test_truthful_planned_state_and_missing_selected_outcome(self):
        result = planned_fixture(fixture(), run_id='fictional-plan')
        self.assertEqual(result['status'], 'not_run'); validate_envelope(result)
        self.assertTrue(all(v['metrics'] is None for v in result['results'].values()))
        data = fixture(); data['outcomes']['points']['117'] = None
        result = fantasy_fixture(data, run_id='fictional-missing')
        validate_envelope(result)
        self.assertIsNone(result['results']['team_decision']['metrics']['candidate']['realized_points'])
        self.assertEqual(result['results']['athlete_points']['metrics']['paired_rows'], 17)


if __name__ == '__main__': unittest.main()
