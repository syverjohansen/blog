import tempfile
import unittest
from datetime import date
import hashlib
import json
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch
from pipelines.cross_country_results_batch import BatchError, command, plan_order, run, stage_promotion, targets, validate_prefix_order

def event(sex, race, day):
    return {'sex': sex, 'race': race, 'date': day, 'season': 2027}

def davos():
    individual = [event(sex, race, day) for sex in ('M', 'L') for race, day in ((8, '2026-12-12'), (9, '2026-12-13'))]
    team = [event(sex, 7, '2026-12-11') for sex in ('M', 'L')]
    return plan_order(individual, team, date(2026, 12, 13))

def fixture_source(root):
    source = root / 'ski/elo/python/ski/polars'
    for part in ('excel365', 'relay/excel365'):
        (source / part).mkdir(parents=True, exist_ok=True)
    for target in targets(source, 'team').values():
        target.write_bytes(b'accepted-prefix\n')
    (source / 'excel365/fis_identity_registry.csv').write_bytes(b'unchanged-identity\n')
    worker = "import hashlib,json,pathlib,sys\nargs=sys.argv[1:]\nout=pathlib.Path(args[args.index('--output-root')+1]);kind=KIND\nroot=pathlib.Path.cwd();trace=root/'trace.jsonl'\nwith trace.open('a') as h: h.write(json.dumps({'kind':kind,'input':(root/'excel365/men_chrono.csv').read_text()})+'\\n')\n(out/'promotion').mkdir(parents=True);rows=[]\ndest={'men_chrono.csv':'excel365','ladies_chrono.csv':'excel365'}\nif kind=='team':dest.update({n:'relay/excel365' for n in ['men_relay_chrono.csv','ladies_relay_chrono.csv','team_sprint_chrono.csv']})\nfor name,parent in dest.items():\n    before=(root/parent/name).read_bytes();after=before+(kind+'\\n').encode();(out/'promotion'/name).write_bytes(after)\n    rows.append({'output_file':name,'source_sha256':hashlib.sha256(before).hexdigest(),'output_sha256':hashlib.sha256(after).hexdigest(),'historical_bytes_preserved':True})\nschema='nordicnumbers.cross-country-'+('team-' if kind=='team' else '')+'results-'\n(out/'promotion/report.json').write_text(json.dumps({'schema_version':schema+'promotion/v1','status':'promotion_candidate','accepted_files_modified':False,'outputs':rows}))\nif kind=='individual':\n    (out/'identity').mkdir();(out/'identity/fis_identity_registry.csv').write_bytes((root/'excel365/fis_identity_registry.csv').read_bytes())\n(out/'report.json').write_text(json.dumps({'schema_version':schema+'update/v1','as_of':args[args.index('--as-of')+1],'status':'candidate'}))\n"
    for kind, name in (('individual', 'cross_country_results_update.py'), ('team', 'cross_country_team_results_update.py')):
        (source / name).write_text(worker.replace('KIND', repr(kind)))
    return source

def arguments(root, source):
    return SimpleNamespace(source=source, output=root / 'batch', individual_root=root / 'individual', team_root=root / 'team', as_of=date(2026, 12, 13), prediction_ledger=None, github_output=root / 'github-output')

class ResultsBatchTests(unittest.TestCase):

    def setUp(self):
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def test_actual_davos_sequence_requires_team_before_later_individuals(self):
        self.assertTrue(davos()['order'] == ['team', 'individual'])
        self.assertTrue(davos()['rating_rules_changed'] is False)

    def test_relay_after_individuals_preserves_opposite_order(self):
        p = plan_order([event('M', 7, '2026-12-11')], [event('M', 8, '2026-12-13')], date(2026, 12, 13))
        self.assertTrue(p['order'] == ['individual', 'team'])

    def test_interleaved_or_conflicting_sex_order_cannot_bypass_append_guards_case_1(self):
        individual = [{'sex': 'M', 'race': 7, 'date': '2026-12-11', 'season': 2027}, {'sex': 'M', 'race': 9, 'date': '2026-12-13', 'season': 2027}]
        team = [{'sex': 'M', 'race': 8, 'date': '2026-12-12', 'season': 2027}]
        with self.assertRaisesRegex(BatchError, 'unified'):
            plan_order(individual, team, date(2026, 12, 13))

    def test_interleaved_or_conflicting_sex_order_cannot_bypass_append_guards_case_2(self):
        individual = [{'sex': 'M', 'race': 8, 'date': '2026-12-12', 'season': 2027}, {'sex': 'L', 'race': 7, 'date': '2026-12-11', 'season': 2027}]
        team = [{'sex': 'M', 'race': 7, 'date': '2026-12-11', 'season': 2027}, {'sex': 'L', 'race': 8, 'date': '2026-12-12', 'season': 2027}]
        with self.assertRaisesRegex(BatchError, 'unified'):
            plan_order(individual, team, date(2026, 12, 13))

    def test_invalid_future_duplicate_or_nonchronological_event_blocks_before_execution_case_1(self):
        individual = [{'sex': 'M', 'race': 7, 'date': '2026-12-14', 'season': 2027}]
        team = []
        with self.assertRaises(BatchError):
            plan_order(individual, team, date(2026, 12, 13))

    def test_invalid_future_duplicate_or_nonchronological_event_blocks_before_execution_case_2(self):
        individual = [{'sex': 'M', 'race': 7, 'date': '2026-12-11', 'season': 2027}]
        team = [{'sex': 'M', 'race': 7, 'date': '2026-12-11', 'season': 2027}]
        with self.assertRaises(BatchError):
            plan_order(individual, team, date(2026, 12, 13))

    def test_invalid_future_duplicate_or_nonchronological_event_blocks_before_execution_case_3(self):
        individual = [{'sex': 'M', 'race': 8, 'date': '2026-12-11', 'season': 2027}, {'sex': 'M', 'race': 7, 'date': '2026-12-12', 'season': 2027}]
        team = []
        with self.assertRaises(BatchError):
            plan_order(individual, team, date(2026, 12, 13))

    def test_invalid_future_duplicate_or_nonchronological_event_blocks_before_execution_case_4(self):
        individual = [{'sex': 'X', 'race': 7, 'date': '2026-12-11', 'season': 2027}]
        team = []
        with self.assertRaises(BatchError):
            plan_order(individual, team, date(2026, 12, 13))

    def test_empty_and_independent_sex_batches_are_deterministic(self):
        self.assertTrue(plan_order([], [], date(2026, 12, 13))['order'] == ['individual', 'team'])
        p = plan_order([event('M', 7, '2026-12-11')], [event('L', 8, '2026-12-12')], date(2026, 12, 13))
        self.assertTrue(p['order'] == ['individual', 'team'])

    def test_prefix_metadata_accepts_prior_state_but_rejects_backdated_replay(self):
        tmp_path = self.root
        source = tmp_path / 'source'
        (source / 'excel365').mkdir(parents=True)
        header = 'Date,Sex,Season,Race,Event\n'
        for sex, name in (('M', 'men_chrono.csv'), ('L', 'ladies_chrono.csv')):
            (source / 'excel365' / name).write_text(header + f'2026-12-05 00:00:00,{sex},2027,6,World Cup\n')
        self.assertTrue(validate_prefix_order(source, davos())['M']['latest_race'] == 6)
        (source / 'excel365/men_chrono.csv').write_text(header + '2026-12-13,M,2027,9,World Cup\n')
        with self.assertRaisesRegex(BatchError, 'historical replay required'):
            validate_prefix_order(source, davos())

    def test_prefix_timestamp_and_future_competition_cannot_supply_starting_state(self):
        tmp_path = self.root
        source = tmp_path / 'source'
        (source / 'excel365').mkdir(parents=True)
        plan = plan_order([event('M', 8, '2026-12-12')], [], date(2026, 12, 13))
        for row in ('2026-12-05-garbage,M,2027,6,World Cup', '2027-12-05,M,2028,6,World Cup'):
            (source / 'excel365/men_chrono.csv').write_text('Date,Sex,Season,Race,Event\n' + row + '\n')
            with self.assertRaises(BatchError):
                validate_prefix_order(source, plan)

    def test_actual_controller_processes_team_then_individual_from_staged_prefix_once(self):
        tmp_path = self.root
        source = fixture_source(tmp_path)
        args = arguments(tmp_path, source)
        with patch('pipelines.cross_country_results_batch.discover', return_value=davos()):
            result = run(args)
        trace = [json.loads(line) for line in (source / 'trace.jsonl').read_text().splitlines()]
        self.assertTrue([r['kind'] for r in trace] == ['team', 'individual'])
        self.assertTrue(trace[0]['input'] == 'accepted-prefix\n')
        self.assertTrue(trace[1]['input'] == 'accepted-prefix\nteam\n')
        self.assertTrue((source / 'excel365/men_chrono.csv').read_text() == 'accepted-prefix\nteam\nindividual\n')
        self.assertTrue((source / 'relay/excel365/team_sprint_chrono.csv').read_text() == 'accepted-prefix\nteam\n')
        self.assertTrue((source / 'excel365/fis_identity_registry.csv').read_text() == 'unchanged-identity\n')
        self.assertTrue(result['published'] is False and result['status'] == 'staged')
        self.assertTrue(args.github_output.read_text() == 'individual_status=candidate\nteam_status=candidate\n')
        with self.assertRaises(FileExistsError):
            run(args)
        self.assertTrue(len((source / 'trace.jsonl').read_text().splitlines()) == 2)

    def test_genuine_worker_failure_is_retained_without_following_worker_or_retry(self):
        tmp_path = self.root
        source = fixture_source(tmp_path)
        (source / 'cross_country_team_results_update.py').write_text("raise RuntimeError('genuine fixture stop')\n")
        args = arguments(tmp_path, source)
        with patch('pipelines.cross_country_results_batch.discover', return_value=davos()), self.assertRaises(Exception):
            run(args)
        report = json.loads((args.output / 'report.json').read_text())
        self.assertTrue(report['status'] == 'failed' and len(report['workers']) == 1)
        self.assertTrue('genuine fixture stop' in (args.output / 'team.log').read_text())
        self.assertTrue((source / 'excel365/men_chrono.csv').read_text() == 'accepted-prefix\n')
        self.assertTrue(not args.github_output.exists())
        with self.assertRaises(FileExistsError):
            run(args)

    def test_rehashed_historical_prefix_change_cannot_be_staged(self):
        tmp_path = self.root
        source = fixture_source(tmp_path)
        out = tmp_path / 'promotion-output'
        (out / 'promotion').mkdir(parents=True)
        rows = []
        for name, dest in targets(source, 'individual').items():
            changed = b'rewritten-prefix\nindividual\n'
            (out / 'promotion' / name).write_bytes(changed)
            rows.append({'output_file': name, 'source_sha256': hashlib.sha256(dest.read_bytes()).hexdigest(), 'output_sha256': hashlib.sha256(changed).hexdigest(), 'historical_bytes_preserved': True})
        (out / 'promotion/report.json').write_text(json.dumps({'schema_version': 'nordicnumbers.cross-country-results-promotion/v1', 'status': 'promotion_candidate', 'accepted_files_modified': False, 'outputs': rows}))
        with self.assertRaisesRegex(BatchError, 'prefix changed'):
            stage_promotion(source, out, 'individual')
        self.assertTrue((source / 'excel365/men_chrono.csv').read_text() == 'accepted-prefix\n')

    def test_existing_worker_flags_are_preserved_without_rating_overrides(self):
        tmp_path = self.root
        source = fixture_source(tmp_path)
        ledger = tmp_path / 'ledger.csv'
        ledger.write_text('provided-ledger\n')
        cmd = command(source, tmp_path / 'individual', 'individual', date(2026, 12, 13), ledger)
        self.assertTrue('--archive-root' in cmd and '--men-reference-history' in cmd)
        self.assertEqual(cmd[cmd.index('--prediction-ledger') + 1], str(ledger.resolve()))
        self.assertTrue('--allow-network' in cmd and '--as-of' in cmd)
        self.assertTrue(not any(('override' in value or 'tolerance' in value for value in cmd)))

    def test_interleaving_stops_before_any_worker_call(self):
        tmp_path = self.root
        source = fixture_source(tmp_path)
        args = arguments(tmp_path, source)

        def blocked(*_):
            return plan_order([event('M', 7, '2026-12-11'), event('M', 9, '2026-12-13')], [event('M', 8, '2026-12-12')], args.as_of)
        with patch('pipelines.cross_country_results_batch.discover', side_effect=blocked), self.assertRaises(BatchError):
            run(args)
        self.assertTrue(not (source / 'trace.jsonl').exists())
        self.assertTrue(json.loads((args.output / 'report.json').read_text())['workers'] == [])

    def test_wrong_worker_cutoff_or_kind_cannot_stage_history_case_1(self):
        tmp_path = self.root
        field = 'as_of'
        value = '2026-12-12'
        source = fixture_source(tmp_path)
        worker = source / 'cross_country_team_results_update.py'
        worker.write_text(worker.read_text() + "\np=out/'report.json';r=json.loads(p.read_text());r[" + repr(field) + ']=' + repr(value) + ';p.write_text(json.dumps(r))\n')
        with patch('pipelines.cross_country_results_batch.discover', return_value=davos()), self.assertRaisesRegex(BatchError, 'wrong source kind'):
            run(arguments(tmp_path, source))
        self.assertTrue((source / 'excel365/men_chrono.csv').read_text() == 'accepted-prefix\n')

    def test_wrong_worker_cutoff_or_kind_cannot_stage_history_case_2(self):
        tmp_path = self.root
        field = 'schema_version'
        value = 'unrelated.source/v1'
        source = fixture_source(tmp_path)
        worker = source / 'cross_country_team_results_update.py'
        worker.write_text(worker.read_text() + "\np=out/'report.json';r=json.loads(p.read_text());r[" + repr(field) + ']=' + repr(value) + ';p.write_text(json.dumps(r))\n')
        with patch('pipelines.cross_country_results_batch.discover', return_value=davos()), self.assertRaisesRegex(BatchError, 'wrong source kind'):
            run(arguments(tmp_path, source))
        self.assertTrue((source / 'excel365/men_chrono.csv').read_text() == 'accepted-prefix\n')
if __name__ == '__main__':
    unittest.main()
