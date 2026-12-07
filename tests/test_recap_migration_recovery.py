"""Recovery preserves full intended history/coverage while copying only usable payloads."""
import copy
import json
import shutil
import unittest
from datetime import timedelta
from pipelines import weekly_recap_recovery as recovery
from pipelines import weekly_recap_inputs as material
from pipelines.weekly_recap_publication import WeeklyRecapError
from tests import test_weekly_recap_recovery as fixtures

class UnavailableAlpineRecoveryTests(unittest.TestCase):
    def setUp(self):
        self.case = fixtures.RecoveryTests()
        self.case.setUp()
        self.addCleanup(self.case.doCleanups)
        case = self.case
        (case.source / 'alpine').rename(case.source / 'biathlon')
        shutil.copytree(case.prepared / 'alpine', case.prepared / 'biathlon')
        for gender in recovery.GENDERS:
            (case.prepared / 'biathlon' / f'{gender}_chrono_elevation.csv').write_text('Date,ID,Elevation\n2026-12-04,1,100\n')
        code = case.ski / 'biathlon/polars/standings_scrape.py'
        code.parent.mkdir(parents=True)
        code.write_text('# fixture standings derivation\n')
        cutoff = str(case.day - timedelta(days=1))
        old_date = str(case.day - timedelta(days=8))
        recent = str(case.day - timedelta(days=3))
        # Preserve source histories for both intended sports even though only BIO has outputs.
        histories = [dict(row, latest_result_date=old_date) for row in case.report['histories']]
        histories += [dict(row, sport='biathlon', source_sha256='b'*64, latest_result_date=recent) for row in case.report['histories']]
        accepted = {gender: {'sha256':'a'*64,'bytes':100} for gender in recovery.GENDERS}
        coverage = {'schema_id':'nordicnumbers.weekly-recap-results/v1', 'logical_date':str(case.day), 'cutoff':cutoff,
                    'receipts': {'alpine': {'status':'partial','partial_reason':'migration_deferred',
                        'run_id':'777','attempt':'1','run_url':'https://fixture.invalid/777',
                        'accepted_histories':accepted,'accepted_schedule_sha256':'c'*64,
                        'proof_sha256':'d'*64,'deferred_events':[{'date':cutoff,'sex':'M','distance':'Slalom'}]},
                        'biathlon': {'status':'success','run_url':'https://fixture.invalid/888'}}}
        self.report = {'logical_date':str(case.day),'histories':histories,
            'intended_sports':['alpine','biathlon'],'model_sports':['biathlon'],
            'weekly_coverage': {'alpine':{'status':'unavailable','reason':'migration_deferred_no_usable_week_results',
                'accepted_rows':0,'accepted_through':{g:old_date for g in recovery.GENDERS}},
                'biathlon':{'status':'available','accepted_rows':2,'accepted_through':{g:recent for g in recovery.GENDERS}}},
            'results_coverage':coverage}
        scope = {key:self.report[key] for key in ('intended_sports','model_sports','weekly_coverage','results_coverage')}
        (case.prepared/'recap-scope.json').write_text(json.dumps(scope))
        (case.prepared/'results-receipts.json').write_text(json.dumps(coverage))
        case.input.write_text(json.dumps(self.report))
        self.args = dict(blog_root=case.blog,ski_root=case.ski,prepared_root=case.prepared,logical_date=case.day,sports=('biathlon',))
        material.record_inputs(input_report=case.input,producer=case.producer,**self.args)
        material.seal_inputs(input_report=case.input,data_root=case.source,producer=case.producer,**self.args)
        shutil.copyfile(case.input,case.source/'input-report.json')
        material.record_inputs(input_report=case.input,producer=case.producer,**self.args)
        self.source_report = json.loads((case.source/'input-report.json').read_text())

    def recover(self,sports=('biathlon',)):
        c=self.case
        return recovery.recover(repo='owner/blog',run_id='123',logical_date=c.day,sports=sports,
            data_root=c.root/'output',input_report=c.input,prepared_root=c.prepared,ski_root=c.ski,blog_root=c.blog)

    def reject(self, message):
        with self.assertRaisesRegex(WeeklyRecapError,message):self.recover()
        self.assertFalse((self.case.root/'output').exists(),'rejected recovery copied payload')

    def source_mutation(self, change):
        report=copy.deepcopy(self.source_report);change(report)
        (self.case.source/'input-report.json').write_text(json.dumps(report))

    def test_success_copies_six_usable_biathlon_outputs_with_full_intent_histories(self):
        self.case.run['conclusion']='cancelled'
        result=self.recover()
        self.assertEqual(result['sports'],['biathlon'])
        self.assertEqual(len(result['artifact_sha256']),6)
        self.assertTrue(all(key.startswith('biathlon/') for key in result['artifact_sha256']))
        self.assertFalse((self.case.root/'output/alpine').exists())
        self.assertTrue((self.case.root/'output/recovery-report.json').is_file())
        self.assertEqual(len(self.source_report['histories']),4)

    def test_changed_original_intended_scope_rejects_before_copy(self):
        self.source_mutation(lambda r:r.update(intended_sports=['biathlon']))
        self.reject('intended recovery scope')

    def test_omitted_unavailable_alpine_history_rejects_before_copy(self):
        self.source_mutation(lambda r:r.update(histories=[h for h in r['histories'] if h['sport']=='biathlon']))
        self.reject('history coverage differs')

    def test_changed_unavailable_history_source_hash_rejects_before_copy(self):
        self.source_mutation(lambda r:r['histories'][0].update(source_sha256='e'*64))
        self.reject('accepted histories changed')

    def test_changed_unavailable_evidence_rejects_before_copy(self):
        for change in (lambda r:r['weekly_coverage']['alpine']['accepted_through'].update(men='2026-11-20'),
                       lambda r:r['results_coverage']['receipts']['alpine'].update(proof_sha256='f'*64)):
            self.source_mutation(change)
            self.reject('unavailable evidence differs')

    def test_changed_modeled_subset_rejects_before_copy(self):
        self.source_mutation(lambda r:r.update(model_sports=['alpine','biathlon']))
        self.reject('model scope')

    def test_requested_subset_cannot_include_unavailable_alpine(self):
        with self.assertRaisesRegex(WeeklyRecapError,'modeled output scope differs'):
            self.recover(('alpine','biathlon'))
        self.assertFalse((self.case.root/'output').exists())

    def test_changed_or_missing_prepared_scope_rejects_before_copy(self):
        path=self.case.prepared/'recap-scope.json';original=path.read_bytes()
        value=json.loads(original);value['intended_sports']=['biathlon'];path.write_text(json.dumps(value))
        self.reject('prepared recovery scope differs')
        path.unlink()
        self.reject('prepared recovery scope is unavailable')
