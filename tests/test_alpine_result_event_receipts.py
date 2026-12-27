"""Fictional local Git fixtures only; no Alpine numerical/source acquisition."""
import copy
import csv
import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch
from pipelines import alpine_result_event_receipts as receipts


class EventReceiptTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.base = Path(self.tmp.name).resolve()
        self.root = self.base / 'ski'
        self.root.mkdir()
        self.git('init', '-q')
        self.git('config', 'user.name', 'Fixture')
        self.git('config', 'user.email', 'fixture@example.invalid')
        self.schedule = self.root / receipts.PREFIX / 'races.csv'
        self.schedule.parent.mkdir(parents=True)
        self.rows = [self.row('M','2026-12-17','101','one','DNS1'),
                     self.row('L','2026-12-16','202','two','FINISHED'),
                     self.row('M','2026-12-17','101','three','FINISHED')]
        self.schedule_rows = [dict(Date='12/17/2026',Sex='M',Distance='Downhill',Startlist=self.url('101')),
                              dict(Date='12/16/2026',Sex='L',Distance='Slalom',Startlist=self.url('202')),
                              dict(Date='12/19/2026',Sex='M',Distance='Slalom',Startlist=self.url('303'))]
        self.save_schedule()
        self.bind = self.base / 'binding.json'
        self.report = self.base / 'results/report.json'
        self.report.parent.mkdir()
        self.summary = dict(schema_version='nordicnumbers.alpine-results-update/v1',as_of='2026-12-17',status='no_changes',completed_schedule_races=2,missing_race_count=0)
        self.save_observations()
        self.accept()

    def git(self, *args):
        return subprocess.check_output(['git','-C',str(self.root),*args],stderr=subprocess.PIPE).decode().strip()

    def url(self, native):
        return 'https://www.fis-ski.com/DB/general/results.html?raceid=' + native + '&sectorcode=AL'

    def row(self, sex, day, native, actor, status):
        return dict(event_id='FIS:AL:'+native,source_namespace='FIS:AL',source_event_id=native,
                    stage='final',sex=sex,date=day,fis_competitor_id=actor,result_status=status,
                    source_sha256='a'*64,observation_policy='two_run_full_selected_final')

    def save_schedule(self):
        s=io.StringIO(newline='');w=csv.DictWriter(s,fieldnames=['Date','Sex','Distance','Startlist'],lineterminator='\n');w.writeheader();w.writerows(self.schedule_rows)
        self.schedule.write_text(s.getvalue())

    def save_observations(self, raw=None):
        # Deliberately preserve distinct lexical JSON presentations.
        self.lines=[(json.dumps(r,separators=(',',':') if i%2 else (', ', ': '))+'\n').encode() for i,r in enumerate(self.rows)]
        self.raw=b''.join(self.lines) if raw is None else raw
        (self.root/receipts.OBS).write_bytes(self.raw)
        cp=dict(schema='nordicnumbers.alpine-participation-state/v1',accepted_outputs={Path(receipts.OBS).name:hashlib.sha256(self.raw).hexdigest()},states={'opaque':'not model input'},producer_sha256='b'*64)
        (self.root/receipts.STATE).write_text(json.dumps(cp))

    def accept(self):
        self.git('add','.');self.git('commit','-qm','Fictional accepted source')
        self.input_revision=self.git('rev-parse','HEAD')
        self.bind.unlink(missing_ok=True)
        self.report.write_text(json.dumps(self.summary)+'\n')

    def capture(self):
        return receipts.capture(ski_root=self.root,input_revision=self.input_revision,schedule=self.schedule,
                                as_of='2026-12-17',binding=self.bind)

    def project(self, published=None):
        return receipts.project(ski_root=self.root,input_revision=self.input_revision,
            published_revision=published or self.input_revision,binding=self.bind,report=self.report)

    def test_actual_workflow_provider_guard_shell_emits_only_bound_clearance(self):
        import shlex
        import yaml
        blog=Path(__file__).resolve().parents[1]
        workflow=yaml.safe_load((blog/'.github/workflows/alpine-site-data-update.yml').read_text())
        steps=[step for job in workflow['jobs'].values() for step in job.get('steps',[])]
        gate=next(step for step in steps if step.get('id')=='provider_continuation')
        script=gate['run'].replace('${{ steps.parameters.outputs.results_root }}',str(self.report.parent)).replace('${{ steps.parameters.outputs.as_of }}',self.summary['as_of']).replace('${{ steps.ski.outputs.sha }}',self.input_revision)
        script=script.replace('python3 - ',shlex.quote(sys.executable)+' - ',1)
        source=self.report.parent/'provider-readiness/report.json';source.parent.mkdir()
        self.summary['provider_readiness']='provider-readiness/report.json'
        evidence=dict(schema_version='nordicnumbers.provider-result-readiness/v1',accepted_input_revision=self.input_revision,
            as_of=self.summary['as_of'],fatal=False,rating_pending=False,calendar_promotion_ready=True,
            rating_withheld_events=0,outcome='ready')
        output=self.base/'github-output'
        for pending,expected in [(False,'clear=true'),(True,'clear=false')]:
            evidence['rating_pending']=pending;source.write_text(json.dumps(evidence))
            self.summary['provider_readiness_sha256']=receipts.digest(source.read_bytes());self.report.write_text(json.dumps(self.summary))
            output.unlink(missing_ok=True)
            result=subprocess.run(['bash','-e','-u','-o','pipefail','-c',script],cwd=blog,
                env={**os.environ,'GITHUB_OUTPUT':str(output),'PYTHONPATH':str(blog)},capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr)
            self.assertEqual(output.read_text().strip(),expected)

    def test_provider_pending_cannot_use_identity_only_continuation(self):
        source=self.report.parent/'provider-readiness/report.json';source.parent.mkdir()
        self.summary['provider_readiness']='provider-readiness/report.json'
        evidence=dict(schema_version='nordicnumbers.provider-result-readiness/v1',
            accepted_input_revision=self.input_revision,as_of=self.summary['as_of'],fatal=False,
            rating_pending=False,calendar_promotion_ready=True,rating_withheld_events=0,outcome='ready')
        def save():
            source.write_text(json.dumps(evidence));self.summary['provider_readiness_sha256']=receipts.digest(source.read_bytes())
            self.report.write_text(json.dumps(self.summary))
        save()
        self.assertTrue(receipts.provider_continuation_clear(report=self.report,as_of=self.summary['as_of'],input_revision=self.input_revision))
        for changes in [dict(rating_pending=True),dict(calendar_promotion_ready=False),dict(fatal=True),
                dict(outcome='waiting_for_results'),dict(rating_withheld_events=1),dict(rating_withheld_events=False),
                dict(accepted_input_revision='f'*40),dict(as_of='2026-12-18')]:
            old=dict(evidence);evidence.update(changes);save()
            with self.subTest(changes=changes),self.assertRaises(ValueError):
                receipts.provider_continuation_clear(report=self.report,as_of=self.summary['as_of'],input_revision=self.input_revision)
            evidence=old
        save();source.write_bytes(source.read_bytes()+b' ')
        with self.assertRaisesRegex(ValueError,'digest differs'):
            receipts.provider_continuation_clear(report=self.report,as_of=self.summary['as_of'],input_revision=self.input_revision)

    def test_historical_calendar_hold_requires_exact_observed_and_accepted_roles(self):
        weekends=self.root/receipts.PREFIX/'weekends.csv'
        weekends.write_bytes(b'fictional accepted weekends\n');self.accept()
        accepted=self.schedule.read_bytes();accepted_weekends=weekends.read_bytes()
        self.schedule_rows.insert(0,dict(Date='12/15/2026',Sex='M',Distance='Slalom',Startlist=self.url('999')))
        self.save_schedule();observed=self.schedule.read_bytes();document=self.capture()
        directory=self.report.parent/'provider-readiness';directory.mkdir()
        (directory/'observed_schedule.csv').write_bytes(observed)
        (directory/'accepted_schedule.csv').write_bytes(accepted)
        (directory/'accepted_weekends.csv').write_bytes(accepted_weekends)
        evidence=dict(schema_version='nordicnumbers.provider-result-readiness/v1',
            accepted_input_revision=self.input_revision,as_of=self.summary['as_of'],fatal=False,
            calendar_promotion_ready=False,calendar=dict(observed_file='observed_schedule.csv',
            accepted_file='accepted_schedule.csv',accepted_weekends_file='accepted_weekends.csv',
            observed_sha256=receipts.digest(observed),roles={name:dict(path=receipts.PREFIX+name,
            sha256=receipts.digest(raw),git_blob=self.git('rev-parse','HEAD:'+receipts.PREFIX+name))
            for name,raw in [('races.csv',accepted),('weekends.csv',accepted_weekends)]}))
        source=directory/'report.json';source.write_text(json.dumps(evidence))
        self.summary.update(status='waiting_for_results',completed_schedule_races=3,
            calendar_promotion_ready=False,provider_rating_pending=True,
            provider_readiness='provider-readiness/report.json',provider_readiness_sha256=receipts.digest(source.read_bytes()))
        self.report.write_text(json.dumps(self.summary))
        self.schedule.write_bytes(accepted)
        self.assertEqual(receipts.verify_calendar_boundary(ski_root=self.root,binding=self.bind,report=self.report),document)
        self.schedule.write_bytes(observed)
        with self.assertRaisesRegex(ValueError,'restoration differs'):
            receipts.verify_calendar_boundary(ski_root=self.root,binding=self.bind,report=self.report)
        self.schedule.write_bytes(accepted)
        evidence['calendar']['roles']['races.csv']['git_blob']='f'*40
        source.write_text(json.dumps(evidence));self.summary['provider_readiness_sha256']=receipts.digest(source.read_bytes())
        self.report.write_text(json.dumps(self.summary))
        with self.assertRaisesRegex(ValueError,'authority/restoration differs'):
            receipts.verify_calendar_boundary(ski_root=self.root,binding=self.bind,report=self.report)

    def test_nonfatal_identity_pending_remains_honest_pending_without_phase_claim(self):
        self.summary['status']='identity_pending'
        self.summary['canonical_rating_pending']=True
        self.report.write_text(json.dumps(self.summary))
        self.capture()
        out=self.project()
        self.assertEqual(out['status'],'identity_pending')
        self.assertTrue(all(r['result']['state']=='pending' and r['result']['complete_context'] is False for r in out['event_results']))
        self.assertTrue(all(r['result']['parser_sha256'] is None for r in out['event_results']))

    def test_exact_raw_line_event_digests_include_dns1_and_persisted_order(self):
        self.capture();out=self.project();records=out['event_results']
        self.assertEqual(len(records),2)
        men=next(x for x in records if x['event']['sex']=='M')
        self.assertEqual(men['result']['observations'],2)
        self.assertEqual(men['result']['projection_sha256'],hashlib.sha256(self.lines[0]+self.lines[2]).hexdigest())
        self.assertEqual(men['event']['final_native_id'],'101')
        self.assertEqual(men['event']['event_key'],'alpine:M:2026-12-17:101')
        for key,value in self.summary.items():self.assertEqual(out[key],value)
        for record in records:
            self.assertEqual(record['result']['state'],'pending')
            self.assertIsNone(record['event']['phase_sha256'])
            self.assertIsNone(record['result']['accepted_at'])
            self.assertIsNone(record['result']['parser_sha256'])
            self.assertFalse(record['result']['complete_context'])

    def test_schedule_only_publication_keeps_original_observation_revision(self):
        binding=self.capture()
        (self.root/receipts.PREFIX/'weekends.csv').write_text('changed schedule metadata\n')
        self.git('add','.');self.git('commit','-qm','Publish schedule only')
        published=self.git('rev-parse','HEAD');out=self.project(published)
        provenance=out['event_results_provenance']
        self.assertEqual(provenance['input_revision'],self.input_revision)
        self.assertEqual(provenance['published_revision'],published)
        self.assertEqual(provenance['input_binding'],binding)
        self.assertTrue(all(r['result']['accepted_ski_sha']==self.input_revision for r in out['event_results']))

    def test_consumed_schedule_not_old_git_schedule_is_bound_before_and_after(self):
        self.schedule_rows[0]['Distance']='SuperG';self.save_schedule()
        self.capture();out=self.project()
        self.assertEqual(out['event_results'][0]['event']['discipline'],'SuperG')
        self.schedule_rows[0]['Distance']='Slalom';self.save_schedule()
        with self.assertRaisesRegex(ValueError,'schedule changed'):receipts.verify_schedule(ski_root=self.root,binding=self.bind)

    def test_schedule_change_and_binding_tamper_reject_without_report_change(self):
        self.capture();old=self.report.read_bytes()
        self.schedule.write_bytes(self.schedule.read_bytes()+b'\n')
        with self.assertRaises(ValueError):self.project()
        self.assertEqual(self.report.read_bytes(),old)
        self.save_schedule()
        document=json.loads(self.bind.read_text());document['events'][0]['source_native_id']='wrong';self.bind.write_text(json.dumps(document))
        with self.assertRaisesRegex(ValueError,'event context'):self.project()

    def test_wrong_native_sex_date_stage_duplicate_future_and_extra_rows_reject(self):
        original=copy.deepcopy(self.rows)
        cases=[]
        for field,value in [('source_event_id','999'),('sex','L'),('date','2026-12-19'),('stage','run1'),('source_namespace','IBU'),('event_id','FIS:AL:other')]:
            rows=copy.deepcopy(original);rows[0][field]=value;cases.append(rows)
        cases += [original+[original[0]], original+[self.row('M','2026-12-15','404','extra','FINISHED')]]
        for rows in cases:
            with self.subTest(rows=rows):
                self.rows=copy.deepcopy(rows);self.save_observations();self.accept();self.capture();old=self.report.read_bytes()
                with self.assertRaises(ValueError):self.project()
                self.assertEqual(self.report.read_bytes(),old)

    def test_bad_json_duplicate_fields_nonfinite_and_unterminated_lines_reject(self):
        for raw in [b'not json\n', b'{"sex":"M","sex":"L"}\n', b'{"x":NaN}\n', b''.join(self.lines).rstrip(b'\n')]:
            with self.subTest(raw=raw):
                self.save_observations(raw);self.accept();self.capture()
                with self.assertRaises((ValueError,KeyError)):self.project()

    def test_working_role_bytes_and_checkpoint_digest_must_match_accepted(self):
        self.capture();old=self.report.read_bytes()
        (self.root/receipts.OBS).write_bytes(self.raw+b'{}\n')
        with self.assertRaises(ValueError):self.project()
        self.assertEqual(self.report.read_bytes(),old)
        self.save_observations()
        cp=json.loads((self.root/receipts.STATE).read_text());cp['accepted_outputs'][Path(receipts.OBS).name]='0'*64
        (self.root/receipts.STATE).write_text(json.dumps(cp));self.accept();self.capture()
        with self.assertRaisesRegex(ValueError,'observation bytes/hash'):self.project()

    def test_changed_published_roles_are_explicit_pending_without_source_body_read(self):
        self.capture();self.rows.append(self.row('M','2026-12-17','101','new','DNF1'));self.save_observations()
        self.git('add','.');self.git('commit','-qm','Accepted updated observation generation');published=self.git('rev-parse','HEAD')
        real=receipts.read
        def no_scientific_read(path):
            self.assertNotIn(Path(path).name,[Path(receipts.OBS).name,Path(receipts.STATE).name]);return real(path)
        with patch.object(receipts,'read',side_effect=no_scientific_read):out=self.project(published)
        for record in out['event_results']:
            self.assertIn('original_observation_or_checkpoint_role_changed',record['result']['pending_reasons'])
            self.assertIsNone(record['result']['projection_sha256']);self.assertIsNone(record['result']['observations'])

    def test_nonancestor_or_wrong_checkout_rejects(self):
        self.capture();self.git('checkout','--orphan','other')
        self.git('commit','-qm','Unrelated tree');published=self.git('rev-parse','HEAD')
        with self.assertRaises(subprocess.CalledProcessError):self.project(published)
        with self.assertRaisesRegex(ValueError,'published checkout'):self.project(self.input_revision)

    def test_missing_accepted_observations_stays_pending(self):
        self.git('rm',receipts.OBS,receipts.STATE);self.git('commit','-qm','No adopted observations')
        self.input_revision=self.git('rev-parse','HEAD');self.capture();out=self.project()
        for record in out['event_results']:
            self.assertIsNone(record['event']['final_native_id']);self.assertFalse(record['result']['complete_context'])
            self.assertIn('accepted_observations_or_checkpoint_unavailable',record['result']['pending_reasons'])

    def test_unqualified_phase_parser_and_acceptance_labels_cannot_certify_context(self):
        for row in self.rows:row.update(parser_sha256='c'*64,phase_sha256='d'*64,accepted_at='2026-12-17T12:00:00Z',complete_context=True)
        self.save_observations();self.accept();self.capture();out=self.project()
        self.assertTrue(all(r['result']['state']=='pending' and r['result']['parser_sha256'] is None and r['event']['phase_sha256'] is None and r['result']['accepted_at'] is None for r in out['event_results']))

    def test_speed_classified_count_never_means_complete(self):
        for row in self.rows:row['observation_policy']='legacy_single_run_classified_only'
        self.save_observations();self.accept();self.capture();out=self.project()
        self.assertTrue(all(not r['result']['complete_context'] and r['result']['state']=='pending' for r in out['event_results']))

    def test_mixed_team_and_missing_native_remain_visible_blocked(self):
        self.schedule_rows += [dict(Date='12/17/2026',Sex='Mixed',Distance='Team',Startlist=self.url('404')),
                               dict(Date='12/17/2026',Sex='M',Distance='Slalom',Startlist='')]
        self.save_schedule();self.summary['completed_schedule_races']=4;self.report.write_text(json.dumps(self.summary));self.capture();out=self.project()
        self.assertEqual(len(out['event_results']),4)
        self.assertEqual([r['result']['state'] for r in out['event_results'][-2:]],['blocked','blocked'])
        self.assertIsNone(out['event_results'][-1]['event']['event_key'])

    def test_report_cutoff_count_status_and_in_tree_output_guards(self):
        self.capture()
        for field,value in [('as_of','2026-12-16'),('completed_schedule_races',999),('status','preflight')]:
            bad=dict(self.summary);bad[field]=value;self.report.write_text(json.dumps(bad))
            with self.subTest(field=field),self.assertRaises(ValueError):self.project()
        self.report.write_text(json.dumps(self.summary));outside=self.report
        self.report=self.root/'report.json';self.report.write_bytes(outside.read_bytes())
        with self.assertRaisesRegex(ValueError,'outside accepted'):self.project()

    def test_no_scientific_mutation_and_no_double_projection(self):
        before={p.relative_to(self.root):p.read_bytes() for p in self.root.rglob('*') if p.is_file() and '.git' not in p.parts}
        self.capture();self.project()
        after={p.relative_to(self.root):p.read_bytes() for p in self.root.rglob('*') if p.is_file() and '.git' not in p.parts}
        self.assertEqual(before,after)
        projected=self.report.read_bytes()
        with self.assertRaisesRegex(ValueError,'already projected'):self.project()
        self.assertEqual(self.report.read_bytes(),projected)

    def test_normal_cli_capture_verify_and_project(self):
        base=[sys.executable,'-B',receipts.__file__]
        common=['--ski-root',str(self.root),'--binding',str(self.bind)]
        for args in [['capture',*common,'--input-revision',self.input_revision,'--schedule',str(self.schedule),'--as-of','2026-12-17'],
                     ['verify-schedule',*common],
                     ['project',*common,'--input-revision',self.input_revision,'--published-revision',self.input_revision,'--report',str(self.report)]]:
            result=subprocess.run(base+args,capture_output=True,text=True,timeout=10)
            self.assertEqual(result.returncode,0,result.stderr)
        self.assertEqual(json.loads(self.report.read_text())['status'],'no_changes')


class WorkflowTests(unittest.TestCase):
    def test_normal_caller_order_and_no_extra_scientific_or_model_operation(self):
        workflow=(Path(__file__).resolve().parents[1]/'.github/workflows/alpine-site-data-update.yml').read_text()
        capture=workflow.index('alpine_result_event_receipts.py" capture')
        update=workflow.index('python alpine_results_update.py')
        verify=workflow.index('alpine_result_event_receipts.py" verify-schedule')
        publish=workflow.index('id: publish_ski')
        project=workflow.index('alpine_result_event_receipts.py" project')
        self.assertLess(capture,update);self.assertLess(update,verify);self.assertLess(verify,publish);self.assertLess(publish,project)
        self.assertEqual(workflow.count('python alpine_results_update.py'),1)
        self.assertIn('--input-revision "${{ steps.ski.outputs.sha }}"',workflow)
        self.assertIn('--published-revision "${{ steps.publish_ski.outputs.sha }}"',workflow)
        self.assertIn('--report "${{ steps.parameters.outputs.results_root }}/report.json"',workflow)
        self.assertNotIn('continue-on-error:',workflow[workflow.index('      - name: Retain accepted Alpine per-event result evidence'):].split('      - name:',1)[0])


if __name__=='__main__':unittest.main()
