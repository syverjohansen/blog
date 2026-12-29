"""Normal receipt CLI -> real reload -> recap coverage on fictional Git products.

This consumer E2E does not execute a rating producer, history parser or model.
Those boundaries remain separate from accepting an exact reviewed producer pin.
"""
import copy
from datetime import date
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import unittest

from pipelines import recap_identity_coverage as recap
from pipelines import result_intake_observation as observer

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location(
    'alpine_transport_fixture', ROOT / 'tests/test_result_intake_transport.py')
fixture = importlib.util.module_from_spec(spec)
spec.loader.exec_module(fixture)


class AlpineProducerCompatibility(unittest.TestCase):
    git = fixture.AlpineTransportTests.git
    setUp = fixture.AlpineTransportTests.setUp
    pack = fixture.AlpineTransportTests.pack

    def reseal(self):
        self.final['source_report_sha256'] = fixture.base.seal(self.report)[1]
        self.selection['publication_sha256'] = fixture.base.seal(self.final)[1]
        self.pack()

    def cli(self):
        paths = {}
        for name, value in [('selection', self.selection), ('run', self.run),
                            ('artifact', self.artifact)]:
            path = self.repo / (name + '.json')
            path.write_text(json.dumps(value))
            paths[name] = path
        env = dict(os.environ, PYTHONPATH=str(ROOT), PYTHONDONTWRITEBYTECODE='1')
        return subprocess.run([
            sys.executable, '-B', '-m', 'pipelines.result_intake_transport', 'bind',
            '--root', str(self.root), '--selection', str(paths['selection']),
            '--run', str(paths['run']), '--artifact', str(paths['artifact']),
            '--archive', str(self.archive), '--ski-repository', str(self.repo),
            '--repository', 'fixture/blog'], cwd=ROOT, env=env,
            capture_output=True, text=True, timeout=10)

    def read_coverage(self):
        metadata = json.loads(self.metadata.read_bytes())
        values, paths = observer.runtime_observations(self.root, metadata, self.repo)
        self.assertEqual(len(values), 1)
        self.assertEqual(len(paths), 8)
        result = recap.project(values[0], date(2031, 1, 5), sport='alpine')
        path = self.repo / 'recap-coverage.json'
        path.write_text(json.dumps(result, sort_keys=True))
        self.assertEqual(json.loads(path.read_bytes()), result)
        self.assertFalse(result['phase_context_certified'])
        self.assertEqual(sum(e['raw_count'] for e in result['events']), 4)
        return values[0], result

    def test_current_producer_cli_reload_recap_and_repeat_preservation(self):
        self.assertEqual(self.report['rating_producer_sha256'],
                         'd614ffe32839efaa33254a505cb44c4dc5d88c536595a0baeb779922461bf12f')
        result = self.cli()
        self.assertEqual(result.returncode, 0, result.stderr)
        value, coverage = self.read_coverage()
        self.assertEqual(value['rated_accepted_rows'], 1)
        self.assertEqual(coverage['reported_global_rated_rows'], 1)
        self.assertFalse(value['forecast_roster_admission'])
        persisted = self.metadata.read_bytes()
        repeat = self.cli()
        self.assertNotEqual(repeat.returncode, 0)
        self.assertEqual(self.metadata.read_bytes(), persisted)
        self.assertEqual(self.read_coverage()[1], coverage)

    def test_previous_reviewed_producer_remains_compatible(self):
        self.report['rating_producer_sha256'] = (
            'ad3d279fa332cc92c17252b3e6efcdc9adf2b6bacad8412d64701d22bfeb37e3')
        self.reseal()
        result = self.cli()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.read_coverage()[0]['rated_accepted_rows'], 1)

    def test_unknown_producer_stops_without_metadata_mutation(self):
        for producer in ('f' * 64, None, [], {}):
            with self.subTest(producer=producer):
                self.report['rating_producer_sha256'] = producer
                self.reseal()
                result = self.cli()
                self.assertNotEqual(result.returncode, 0)
                self.assertIn('reviewed Alpine rating producer differs', result.stderr)
                self.assertEqual(self.metadata.read_bytes(), self.original)
                self.assertNotIn('result_intakes', json.loads(self.metadata.read_bytes()))

    def test_current_zero_rated_whole_hold_stays_unavailable(self):
        self.report['events'][0].update(withheld_from_rating=True,
                                      withheld_reason='coupled_rating_season_pending')
        self.report['canonical_rating'].update(eligible_events=0, withheld_events=2,
                                             eligible_input_rows=0, withheld_input_rows=3)
        self.report['canonical_rating']['blocked_season_sex_components'] = [
            [2031, 'L'], [2031, 'M']]
        self.report['correspondence_validation']['blocked_season_sex_components'] = [
            [2031, 'L'], [2031, 'M']]
        self.final['correspondence_validation'] = copy.deepcopy(
            self.report['correspondence_validation'])
        for key in ('eligible_events', 'withheld_events', 'eligible_input_rows',
                    'withheld_input_rows', 'blocked_season_sex_components'):
            self.final['canonical_rating'][key] = copy.deepcopy(
                self.report['canonical_rating'][key])
        self.final['canonical_rating']['rated_accepted_rows'] = 0
        self.final['events'] = [dict(e, raw_state='accepted',
            accepted_history_application='withheld') for e in self.report['events']]
        self.reseal()
        result = self.cli()
        self.assertEqual(result.returncode, 0, result.stderr)
        value, coverage = self.read_coverage()
        self.assertEqual(value['rated_accepted_rows'], 0)
        self.assertEqual(coverage['reported_global_rated_rows'], 0)
        self.assertTrue(all(e['accepted_history_application'] == 'withheld'
                            for e in value['events']))
        self.assertTrue(all(e['support'] == 'pending' for e in coverage['events']))
        self.assertFalse(value['forecast_roster_admission'])


if __name__ == '__main__':
    unittest.main()
