"""Synthetic cached normal CLI -> controller -> accepted raw -> real recap.

Run with ALPINE_NORMAL_E2E_FIXTURE pointing to the immutable paired fixture.
The fixture contains a complete fictional Git repository, never registered data.
Provider HTTP, GitHub and deployment are absent. The controller's broad test
runner is an external qualification boundary; transformations and writers run.
"""
import copy
from datetime import date
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import re
import shutil
import shlex
import subprocess
import sys
import tempfile
import textwrap
import unittest
import zipfile

from pipelines import result_intake_observation as observe
from pipelines import recap_identity_coverage as recap
import test_recap_alpine_producer_compatibility as legacy

ROOT = Path(__file__).resolve().parents[1]
FIXTURE = os.environ.get('ALPINE_NORMAL_E2E_FIXTURE', str(ROOT/'tests/fixtures/alpine_normal_result_profile'))
SOURCES = ('alpine_result_observations.py','alpine_provider_readiness.py',
 'alpine_results_participation.py','alpine_two_run_incremental.py','alpine_results_update.py',
 'alpine_results_identity.py','alpine_results_elo_replay.py','alpine_two_run_results.py',
 'alpine_results_backfill.py','alpine_results_gap.py','alpine_reference_metadata.py',
 'alpine_athlete_intake.py','alpine_registry_queue.py','../../ski/polars/athlete_identity_queue.py',
 '../../ski/polars/cross_country_athlete_registry.py','../../ski/polars/cross_country_prediction_sources.py')

def enc(value):
    return (json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False)+'\n').encode()

def digest(raw):
    return hashlib.sha256(raw).hexdigest()


@unittest.skipUnless(FIXTURE, 'requires explicitly bound synthetic paired source fixture')
class NormalResultProfileEndToEnd(unittest.TestCase):
    def run_command(self, args, **kwargs):
        result = subprocess.run(args, cwd=kwargs.pop('cwd', self.workspace),
            env=kwargs.pop('env', self.env), capture_output=True, text=True, timeout=35, **kwargs)
        self.assertEqual(result.returncode, 0, result.stdout+result.stderr)
        return result.stdout.strip()

    def git(self, *args):
        return self.run_command(['git','-C',str(self.repo),*args])

    def shell_stage(self, name, result_root, status, published=''):
        source = (ROOT/'.github/workflows/alpine-site-data-update.yml').read_text()
        start = source.index('      - name: '+name+'\n')
        part = source[start:].split('\n      - ',1)[0]
        script = textwrap.dedent(part.split('        run: |\n',1)[1])
        script = script.replace('${{ steps.parameters.outputs.results_root }}', str(result_root))
        script = script.replace('${{ steps.publish_ski.outputs.sha }}', published)
        self.assertNotIn('${{', script)
        output = self.workspace/'github-output'
        output.write_text('')
        self.run_command(['bash','-e','-o','pipefail','-c',script], env=dict(self.env,
            AS_OF='2026-12-13', RESULTS_STATUS=status, SCHEDULE_CHANGED='false',
            SEASON_CLOSE_STATUS='skipped', STANDINGS_CHANGED='false', GITHUB_OUTPUT=str(output)))
        return dict(line.split('=',1) for line in output.read_text().splitlines() if '=' in line)

    def observe(self, out):
        raw=(out/'participation/registry-intake/report.json').read_bytes()
        final=(out/'registry-publication.json').read_bytes()
        return observe.observe_result_intake(report_raw=raw,report_sha256=digest(raw),
            expected_cutoff='2026-12-13',publication_raw=final,publication_sha256=digest(final),
            ski_repository=self.repo,accepted_ski_commit=self.git('rev-parse','HEAD'),expected_sector='AL')

    def cli(self, label):
        out=self.workspace/label
        cache=self.fixture/'cache'
        self.run_command([sys.executable,'-B',str(self.al/'alpine_results_update.py'),
            '--schedule',str(self.accepted/'races.csv'),'--men-chrono',str(self.accepted/'men_chrono.csv'),
            '--ladies-chrono',str(self.accepted/'ladies_chrono.csv'),
            '--aliases',str(self.accepted/'fis_identity_aliases.csv'),'--as-of','2026-12-13',
            '--output-root',str(out),'--acquisition-cache',str(cache),
            '--acquisition-cache-sha256',digest((cache/'report.json').read_bytes()),
            '--normalize-source-observations','--registry-queue',
            str(self.repo/'elo/python/ski/polars/identity_review_queue.json')],cwd=self.repo)
        report=json.loads((out/'report.json').read_bytes())
        return out,report

    def apply_publish(self, out, report):
        self.shell_stage('Stage durable raw observations and identity queue',out,report['status'])
        self.shell_stage('Stage validated results candidate',out,report['status'])
        pin=self.shell_stage('Validate and publish accepted ski data',out,report['status'])['sha']
        self.shell_stage('Finalize published registry and rating coverage',out,report['status'],pin)

    def test_partial_allheld_controller_consumer_repeat_and_negatives(self):
        retained=os.environ.get('D_PROFILE_E2E_WORK_DIR')
        if retained:
            self.workspace=Path(retained);self.workspace.mkdir(exist_ok=False)
        else:
            temporary=tempfile.TemporaryDirectory();self.addCleanup(temporary.cleanup)
            self.workspace=Path(temporary.name)
        self.fixture=Path(FIXTURE).resolve()
        self.env=dict(os.environ,PYTHONDONTWRITEBYTECODE='1',GIT_NO_LAZY_FETCH='1',
            GIT_NO_REPLACE_OBJECTS='1',GIT_TERMINAL_PROMPT='0',GIT_CONFIG_NOSYSTEM='1')
        self.repo=self.workspace/'external/ski';self.repo.parent.mkdir()
        self.run_command(['git','clone','--no-checkout',str(self.fixture/'SYNTHETIC-ACCEPTED-GIT.bundle'),str(self.repo)])
        binding=json.loads((self.fixture/'BINDINGS.json').read_bytes())
        self.git('checkout','-B','main',binding['fixture_input_commit'])
        self.git('config','core.hooksPath','/dev/null');self.git('config','user.name','Fixture')
        self.git('config','user.email','fixture@example.test')
        self.al=self.repo/'elo/python/alpine/polars';self.accepted=self.al/'excel365'
        # Explicitly materialize/verify every Git-bound source, including the new
        # helper, without importing a source module or accepting its hash label.
        pins={}
        for name in SOURCES:
            path=(self.al/name).resolve();relative=path.relative_to(self.repo).as_posix()
            entry=self.git('ls-tree','HEAD','--',relative)
            self.assertTrue(entry.startswith('100644 blob '),relative)
            raw=subprocess.check_output(['git','-C',str(self.repo),'show','HEAD:'+relative],env=self.env)
            self.assertEqual(hashlib.sha1(b'blob '+str(len(raw)).encode()+b'\0'+raw).hexdigest(),entry.split()[2])
            path.write_bytes(raw);pins[name]=digest(raw)
        self.assertEqual(len(pins),16)
        self.assertEqual(digest(enc(pins)),observe.AL_NORMALIZED_PRODUCER)
        # Complete the accepted synthetic calendar role required by the real
        # publisher. The source bundle was originally a participation-only E2E.
        # Use its unchanged real schedule writer/derivation, not a fake output.
        calendar_script = '''from pathlib import Path
import csv
from schedule_contract import RACES_COLUMNS,WEEKENDS_COLUMNS,write_csv_atomic,derive_weekends
root=Path('excel365')
with (root/'races.csv').open(newline='') as handle: rows=list(csv.DictReader(handle))
rows=[dict(row,Period='1',Championship='0') for row in rows]
write_csv_atomic(root/'races.csv',RACES_COLUMNS,rows)
write_csv_atomic(root/'weekends.csv',WEEKENDS_COLUMNS,derive_weekends(rows))
'''
        self.run_command([sys.executable,'-B','-c',calendar_script],cwd=self.al,
                         env=dict(self.env,PYTHONPATH=str(self.al)))
        self.git('add','elo/python/alpine/polars/excel365/races.csv',
                 'elo/python/alpine/polars/excel365/weekends.csv')
        self.git('commit','-qm','Complete fictional accepted calendar roles')
        # Only local Git publication and the existing broad test invocation are
        # substituted external boundaries. Every CLI/math/queue/writer is real.
        remote=self.workspace/'remote.git';self.run_command(['git','init','--bare',str(remote)])
        self.git('remote','set-url','origin','https://github.com/syverjohansen/ski.git');self.git('push',str(remote),'HEAD:main')
        binary=self.workspace/'bin';binary.mkdir()
        uv=binary/'uv';uv.write_text('#!/usr/bin/env bash\nset -e\nwhile [[ "$1" != python && "$1" != python3 ]]; do shift; done\nshift\nif [[ "$*" == *"-m unittest discover"* ]]; then exit 0; fi\nexec '+shlex.quote(sys.executable)+' "$@"\n');uv.chmod(0o755)
        # Preserve the real canonical-origin guard. Route only the external
        # push/ls-remote transport to a real local bare Git repository, leaving
        # Git metadata/staging/commit/product validation entirely unchanged.
        real_git=shutil.which('git',path=self.env['PATH'])
        bridge=binary/'git'
        bridge.write_text('#!'+sys.executable+'\nimport os,sys\n'
            +'args=sys.argv[1:];env=dict(os.environ)\n'
            +'if any(x in args for x in ("push","ls-remote")):\n'
            +' args=['+repr(str(remote))+' if x=="origin" else x for x in args]\n'
            +' env["GIT_ALLOW_PROTOCOL"]="file"\n'
            +'os.execve('+repr(real_git)+',['+repr(real_git)+']+args,env)\n')
        bridge.chmod(0o755)
        self.env['PATH']=str(binary)+os.pathsep+self.env['PATH']
        out,report=self.cli('partial');self.assertEqual(report['status'],'candidate')
        self.apply_publish(out,report)
        value=self.observe(out);self.assertEqual(value['rated_accepted_rows'],3)
        self.assertEqual(value['normalized_outcome_counts'],dict(resolved_eligible=6,resolved_nonstarter=1,unresolved=1))
        projected=recap.project(value,date(2026,12,14),sport='alpine')
        saved=self.workspace/'recap.json';saved.write_bytes(enc(projected))
        self.assertEqual(json.loads(saved.read_bytes()),projected)
        self.assertFalse(projected['phase_context_certified'])
        self.assertEqual(sum(e['raw_count'] for e in projected['events']),8)
        self.assertIn('result_observation_conflict',[e['withheld_reason'] for e in projected['events']])
        before={name:(self.accepted/name).read_bytes() for name in ('men_chrono.csv','ladies_chrono.csv')}
        out,report=self.cli('allheld');self.assertEqual(report['status'],'source_result_pending')
        self.assertEqual(report['failure_class'],'result_observation_conflict')
        self.apply_publish(out,report)
        held=self.observe(out);self.assertEqual(held['rated_accepted_rows'],0)
        self.assertTrue(all(e['accepted_history_application']=='withheld' for e in held['events']))
        self.assertEqual(before,{name:(self.accepted/name).read_bytes() for name in before})
        persisted=(out/'registry-publication.json').read_bytes()
        self.shell_stage('Finalize published registry and rating coverage',out,report['status'],self.git('rev-parse','HEAD'))
        self.assertEqual((out/'registry-publication.json').read_bytes(),persisted)
        # Corrupt each typed boundary, preserving the already accepted output.
        raw=json.loads((out/'participation/registry-intake/report.json').read_bytes())
        final=json.loads(persisted)
        bads=[('observation_profile','unknown'),('rating_producer_sha256','f'*64),
            ('physical_source_occurrence_count',9.0),('physical_source_occurrence_count',99),
            ('auxiliary_phase_occurrence_count',1),('normalized_outcome_counts',dict(resolved_eligible=1,resolved_nonstarter=0,unresolved=0))]
        for key,bad in bads:
            r=copy.deepcopy(raw);f=copy.deepcopy(final);r[key]=bad
            if key in observe.AL_ACCOUNTING_FIELDS:f[key]=bad
            f['source_report_sha256']=digest(enc(r))
            with self.subTest(key=key,bad=bad),self.assertRaises(observe.IntakeObservationError):
                observe.observe_result_intake(report_raw=enc(r),report_sha256=digest(enc(r)),expected_cutoff='2026-12-13',
                    publication_raw=enc(f),publication_sha256=digest(enc(f)),ski_repository=self.repo,
                    accepted_ski_commit=self.git('rev-parse','HEAD'),expected_sector='AL')
        for field,bad in [('elo_eligible',True),('canonical_local_id','4'),
                          ('source_alternative_count',2.0),('result_phase','qualification')]:
            r=copy.deepcopy(raw);f=copy.deepcopy(final)
            actor=next(a for a in r['entrants'] if a['outcome_resolution']=='unresolved')
            actor[field]=bad;f['source_report_sha256']=digest(enc(r))
            with self.subTest(actor_field=field),self.assertRaises(observe.IntakeObservationError):
                observe.observe_result_intake(report_raw=enc(r),report_sha256=digest(enc(r)),expected_cutoff='2026-12-13',
                    publication_raw=enc(f),publication_sha256=digest(enc(f)),ski_repository=self.repo,
                    accepted_ski_commit=self.git('rev-parse','HEAD'),expected_sector='AL')
        f=copy.deepcopy(final);f['canonical_rating']['accepted_participation_products'][0]['path']='unreviewed.json'
        with self.assertRaises(observe.IntakeObservationError):
            observe.observe_result_intake(report_raw=enc(raw),report_sha256=digest(enc(raw)),expected_cutoff='2026-12-13',
                publication_raw=enc(f),publication_sha256=digest(enc(f)),ski_repository=self.repo,
                accepted_ski_commit=self.git('rev-parse','HEAD'),expected_sector='AL')
        self.assertEqual((out/'registry-publication.json').read_bytes(),persisted)
        spec=importlib.util.spec_from_file_location('paired_recovery_policy',ROOT/'.github/scripts/recovery_policy.py')
        policy=importlib.util.module_from_spec(spec);spec.loader.exec_module(policy)
        fact=dict(status='failed',failure_class=report['failure_class'],evidence_authenticated=True)
        self.assertEqual(policy.decision({},'alpine','case',fact,{'max_recoveries':3}),
                         ('blocked','result_observation_conflict'))
        self.assertNotIn('result_observation_conflict',policy.WAIT_CLASSES)
        def root_hint(document):
            buffer=io.BytesIO()
            with zipfile.ZipFile(buffer,'w') as archive:
                archive.writestr('alpine-results-update/report.json',enc(document))
            body=buffer.getvalue()
            return policy.alpine_pending_hint(body,dict(digest='sha256:'+digest(body),size_in_bytes=len(body)))
        hint=root_hint(report)
        self.assertTrue(hint['pending']);self.assertEqual(hint['failure_class'],'result_observation_conflict')
        self.assertNotIn('failure_class',root_hint(dict(status='candidate')))

        self.assertEqual(policy.failure_class(dict(fact,failure_class='unknown_result_type')),'unknown_failure')
        print(json.dumps(dict(scenario='real-normal-cli-controller-normalized-profile-recap',
            partial_and_allheld=True,git_source_members=16,original_math=True,real_finalizer=True,
            recap_readback=True,repeat=True,provider=False,hosted_delivery=False)))

class NewProducerLegacyProfile(unittest.TestCase):
    """Real transport CLI/reload/recap for C's unchanged flag-off receipt.

    Producer calculation is not exercised by this receipt-consumer control;
    the separate representative scenario executes actual normalized producer.
    """
    git = legacy.AlpineProducerCompatibility.git
    setUp = legacy.AlpineProducerCompatibility.setUp
    pack = legacy.AlpineProducerCompatibility.pack
    reseal = legacy.AlpineProducerCompatibility.reseal
    cli = legacy.AlpineProducerCompatibility.cli
    read_coverage = legacy.AlpineProducerCompatibility.read_coverage

    def test_exact_new_producer_legacy_profile_cli_recap_and_repeat(self):
        self.report['rating_producer_sha256'] = observe.AL_NORMALIZED_PRODUCER
        self.assertNotIn('observation_profile', self.report)
        self.reseal()
        result = self.cli()
        self.assertEqual(result.returncode, 0, result.stderr)
        observed, coverage = self.read_coverage()
        self.assertEqual(observed['rated_accepted_rows'], 1)
        self.assertNotIn('observation_profile', observed)
        self.assertNotIn('reported_global_observation_accounting', coverage)
        persisted = self.metadata.read_bytes()
        self.assertNotEqual(self.cli().returncode, 0)
        self.assertEqual(self.metadata.read_bytes(), persisted)


if __name__=='__main__':unittest.main()
