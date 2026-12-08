"""Committed 87-row baseline remains authoritative when an 88-row candidate is unpublished."""
import copy
import csv
from datetime import date, timedelta
import io
import json
from pathlib import Path
import subprocess
import unittest
from unittest.mock import patch

from pipelines import recap_migration_deferral as migration
from pipelines import weekly_recap_publication as recap
from tests import test_recap_migration_deferral as fixtures

class CommittedScheduleTests(unittest.TestCase):
    def setUp(self):
        self.case=fixtures.MigrationTests();self.case.setUp();self.addCleanup(self.case.doCleanups)
        self.root=self.case.case.root/'git-ski';self.root.mkdir()
        self.flat=self.root/'elo/python/alpine/polars/excel365';self.flat.mkdir(parents=True)
        fields=['Date','Sex','Season','Race','City','Country','Distance','Startlist']
        rows=[dict(Date='12/06/2026',Sex='M',Season='2027',Race='4',City='Fixture',Country='Fixture',Distance='Slalom',Startlist='https://fixture.invalid/1')]
        for i in range(86):
            day=date(2026,12,7)+timedelta(days=i)
            rows.append(dict(Date=day.strftime('%m/%d/%Y'),Sex='M',Season='2027',Race=str(i+5),City='Fixture',Country='Fixture',Distance='Slalom',Startlist=f'https://fixture.invalid/{i+2}'))
        def encode(rows):
            f=io.StringIO();w=csv.DictWriter(f,fields);w.writeheader();w.writerows(rows);return f.getvalue().encode()
        self.baseline=encode(rows)
        rows.append(dict(rows[-1],Race='91',Startlist='https://fixture.invalid/added'))
        self.staged=encode(rows)
        (self.flat/'races.csv').write_bytes(self.baseline)
        for args in [('init','-q'),('config','user.name','Fixture'),('config','user.email','fixture@example.invalid'),('add',migration.SCHEDULE_PATH),('-c','commit.gpgsign=false','commit','-qm','Synthetic committed schedule')]:
            subprocess.run(['git','-C',str(self.root),*args],check=True,capture_output=True)
        self.revision=subprocess.check_output(['git','-C',str(self.root),'rev-parse','HEAD'],text=True).strip()
        self.sidecar=self.case.case.root/'committed-baseline.json'
        self.saved=migration.capture_baseline(self.root,self.revision,self.sidecar)
        # Stage 88 rows without committing or promoting the candidate.
        (self.flat/'races.csv').write_bytes(self.staged)
        self.case.committed_schedule=self.baseline
        self.case.receipt['source']['revision']=self.revision
        self.case.case.flat.joinpath('races.csv').write_bytes(self.staged)
        self.case.refresh_inputs()
        for g in ('men','ladies'):(self.flat/(g+'_chrono.csv')).write_bytes((self.case.case.flat/(g+'_chrono.csv')).read_bytes())
        for name in self.case.modules:(self.flat.parent/name).write_bytes(self.case.module)
        self.receipt=self.case.case.root/'migration-deferral.json'
        self.output=self.case.case.root/'sealed/migration-deferral.json'
        self.refresh_receipt()
        self.env={v:self.case.receipt['execution'][k] for k,v in [('repository','GITHUB_REPOSITORY'),('workflow_ref','GITHUB_WORKFLOW_REF'),('workflow_sha','GITHUB_SHA'),('run_id','GITHUB_RUN_ID'),('run_attempt','GITHUB_RUN_ATTEMPT')]}

    def refresh_receipt(self):
        self.receipt.write_text(json.dumps(self.case.receipt))
        (self.receipt.parent/'report.json').write_text(json.dumps(dict(status='blocked_two_run_view_migration',migration_deferral=fixtures.desc(self.receipt.read_bytes(),file='migration-deferral.json'))))

    def seal(self):
        with patch.dict('os.environ',self.env):
            migration.seal_runtime(self.receipt,self.root,date(2026,12,6),self.output,self.sidecar)

    def test_real_git_capture_seal_authentication_and_prepare_87_not_88(self):
        self.assertEqual(len(list(csv.DictReader(io.StringIO(self.baseline.decode())))),87)
        self.assertEqual(len(list(csv.DictReader(io.StringIO(self.staged.decode())))),88)
        self.assertNotEqual(self.saved['schedule']['sha256'],migration.schedule_descriptor(self.staged)['sha256'])
        self.assertEqual(self.sidecar.stat().st_mode & 0o777,0o400)
        self.seal();self.case.invoke()
        receipt=json.loads(self.case.case.coverage.read_text())['receipts']['alpine']
        self.assertEqual(receipt['accepted_schedule_sha256'],self.saved['schedule']['sha256'])
        self.assertEqual(receipt['consumed_schedule']['sha256'],migration.schedule_descriptor(self.staged)['sha256'])
        # The recap checks out committed accepted inputs, never the unpublished candidate.
        self.case.case.flat.joinpath('races.csv').write_bytes(self.baseline)
        self.case.prepare()
        prepared=self.case.case.prepared/'alpine/races.csv'
        self.assertEqual(prepared.read_bytes(),self.baseline)
        self.assertNotIn(b'/added',prepared.read_bytes())
        self.assertEqual(subprocess.check_output(['git','-C',str(self.root),'rev-parse','HEAD'],text=True).strip(),self.revision)

    def test_capture_requires_pristine_schedule_and_cannot_overwrite(self):
        with self.assertRaisesRegex(ValueError,'before schedule staging'):
            migration.capture_baseline(self.root,self.revision,self.sidecar.parent/'late.json')
        (self.flat/'races.csv').write_bytes(self.baseline)
        with self.assertRaises(FileExistsError):migration.capture_baseline(self.root,self.revision,self.sidecar)
        with self.assertRaisesRegex(ValueError,'pinned checkout'):
            migration.capture_baseline(self.root,'f'*40,self.sidecar.parent/'wrong.json')

    def test_changed_baseline_sidecar_cannot_adopt_rehashed_staged_schedule(self):
        changed=dict(self.saved,schedule=migration.schedule_descriptor(self.staged))
        self.sidecar.chmod(0o600);self.sidecar.write_text(json.dumps(changed))
        self.case.receipt['committed_baseline']=changed;self.refresh_receipt()
        with self.assertRaisesRegex(ValueError,'pinned Git'):self.seal()
        self.assertFalse(self.output.exists())

    def test_changed_committed_revision_blob_hash_or_source_scope_reject(self):
        original=copy.deepcopy(self.case.receipt)
        changes=[lambda r:r['committed_baseline'].update(source_revision='d'*40),lambda r:r['committed_baseline']['schedule'].update(git_blob_sha1='e'*40),lambda r:r['committed_baseline']['schedule'].update(sha256='f'*64),lambda r:r['committed_baseline'].update(source_repository='fixture/forged')]
        for change in changes:
            self.case.receipt=copy.deepcopy(original);change(self.case.receipt);self.refresh_receipt()
            with self.assertRaises(ValueError):self.seal()
            self.assertFalse(self.output.exists())
            with self.assertRaises(recap.WeeklyRecapError):self.case.invoke()

    def test_changed_staged_input_or_wrong_candidate_descriptor_still_reject(self):
        (self.flat/'races.csv').write_bytes(self.staged+b'\n')
        with self.assertRaisesRegex(ValueError,'consumed staged schedule differs'):self.seal()
        self.assertFalse(self.output.exists())
        (self.flat/'races.csv').write_bytes(self.staged)
        self.case.receipt['inputs']['schedule']=fixtures.desc(self.baseline);self.refresh_receipt()
        with self.assertRaisesRegex(ValueError,'consumed staged schedule differs'):self.seal()

    def test_consumer_never_accepts_staged_source_as_committed_even_if_rehashed(self):
        self.case.receipt['committed_baseline']['schedule']=migration.schedule_descriptor(self.staged)
        with self.assertRaises(recap.WeeklyRecapError):self.case.invoke()

    def test_v1_and_missing_baseline_have_no_fallback(self):
        original=copy.deepcopy(self.case.receipt)
        self.case.receipt['schema_version']='nordicnumbers.alpine-results-migration-deferral/v1'
        with self.assertRaises(recap.WeeklyRecapError):self.case.invoke()
        self.case.receipt=original;del self.case.receipt['committed_baseline']
        with self.assertRaises(recap.WeeklyRecapError):self.case.invoke()

    def test_actual_workflow_captures_before_schedule_and_passes_same_sidecar(self):
        import yaml
        root=Path(__file__).resolve().parents[1]
        steps=yaml.safe_load((root/'.github/workflows/alpine-site-data-update.yml').read_text())['jobs']['update']['steps']
        names=[s.get('name') for s in steps]
        self.assertLess(names.index('Capture immutable committed recap schedule before staging'),names.index('Build isolated schedule candidate'))
        for name in ('Build isolated results candidate','Authenticate migration deferral against runtime bytes'):
            step=next(s for s in steps if s.get('name')==name)
            self.assertIn('--committed-baseline "$RUNNER_TEMP/alpine-committed-baseline.json"',step['run'])
