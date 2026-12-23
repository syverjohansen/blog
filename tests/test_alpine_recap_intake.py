"""Fictional AL typed receipts through normal recap collection/preparation.

Reuse the paired shared consumer fixture, never a private producer/data import.
No rating calculation, provider access or workflow dispatch.
"""
from copy import deepcopy
from datetime import date
import hashlib
import io
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import zipfile

import test_result_intake_observation as shared
from pipelines import recap_identity_coverage as coverage
from pipelines import result_intake_transport as transport
from pipelines import weekly_recap_inputs as inputs
from pipelines import weekly_recap_publication as publication
from pipelines import weekly_recap_readiness as readiness

WEEK = date(2031, 1, 6)
CUTOFF = '2031-01-05'
ROOT = Path(__file__).resolve().parents[1]

def encoded(value):
    return (json.dumps(value, sort_keys=True)+'\n').encode()

def digest(raw):
    return hashlib.sha256(raw).hexdigest()

class AlpineRecapIntake(unittest.TestCase):
    git = shared.Observations.git

    def setUp(self):
        shared.alpine_fixture(self)
        output = tempfile.TemporaryDirectory(); self.addCleanup(output.cleanup)
        self.output = Path(output.name)
        self.ski = self.repo/'elo/python'
        for sport in ('alpine', 'skijump'):
            base = self.ski/sport/'polars/excel365'
            base.mkdir(parents=True, exist_ok=True)
            (base/'races.csv').write_text('Date,City\n01/04/2031,Fictional\n')
            for gender in ('men', 'ladies'):
                location = base if sport == 'alpine' else self.ski/sport/'polars/relay/excel365'
                location.mkdir(parents=True, exist_ok=True)
                (location/f'{gender}_chrono.csv').write_text('Date,ID\n2031-01-04,42\n')
        self.report['cutoff'] = self.final['cutoff'] = CUTOFF
        self.rebind()
        self.run = dict(id=13, html_url='https://github.com/syverjohansen/blog/actions/runs/13',
            repository={'full_name':'syverjohansen/blog','id':1},
            head_repository={'full_name':'syverjohansen/blog'}, head_branch='main', head_sha='b'*40,
            path=transport.AL_WORKFLOW, event='workflow_dispatch', status='completed', conclusion='success')

    def rebind(self):
        self.git('add', '.'); self.git('commit', '-qm', 'Fictional accepted recap inputs')
        self.commit = self.git('rev-parse', 'HEAD')
        self.final['published_ski_commit'] = self.final['observed_remote_commit'] = self.commit
        for product in self.final['canonical_rating']['accepted_history_products']:
            path = self.repo/product['path']
            if path.exists():
                product.update(sha256=digest(path.read_bytes()), git_blob=self.git('hash-object', str(path)), total_rows=None)
            else:
                product.update(sha256=None, git_blob=None, total_rows=None)
        self.final['source_report_sha256'] = digest(encoded(self.report))

    def archive(self, *, omit=None, mutate=None):
        final = deepcopy(self.final)
        if mutate: mutate(final)
        stream = io.BytesIO()
        members = transport.producer_profile(transport.AL_WORKFLOW)['members']
        with zipfile.ZipFile(stream, 'w') as archive:
            for kind, value in [('report',self.report), ('publication',final)]:
                if kind != omit: archive.writestr(members[kind], encoded(value))
        raw = stream.getvalue()
        artifact = dict(id=23, name=f'alpine-daily-pipeline-{CUTOFF}-13', expired=False,
            size_in_bytes=len(raw), digest='sha256:'+digest(raw),
            workflow_run=dict(id=13,head_sha='b'*40,repository_id=1,head_repository_id=1))
        return raw, artifact

    def observe(self, **kwargs):
        raw, artifact = self.archive(**kwargs)
        return coverage.normal_alpine_coverage(raw=raw, run=self.run, artifact=artifact,
            week=WEEK, ski_repository=self.repo, ski_revision=self.commit)

    def prepare(self, *, sports=('alpine','skijump')):
        result = dict(schema_id='nordicnumbers.weekly-recap-results/v1', logical_date=str(WEEK),
            cutoff=CUTOFF, receipts={sport:dict(status='success',run_url=self.run['html_url']) for sport in sports})
        result['receipts']['alpine']['identity_coverage'] = self.observe()
        self.results = self.output/'results.json'; self.results.write_bytes(encoded(result))
        self.report_path = self.output/'input.json'; self.prepared = self.output/'prepared'
        publication.prepare_recap_histories(self.ski,WEEK,sports,self.report_path,self.prepared,self.results)
        return json.loads(self.report_path.read_bytes())

    def test_raw_dns_retained_and_no_phase_or_rating_completeness(self):
        value = self.observe()
        self.assertEqual(value['sport'],'alpine')
        self.assertEqual(sum(row['raw_count'] for row in value['events']),4)
        self.assertEqual(value['reported_global_rated_rows'],1)
        self.assertFalse(value['phase_context_certified'])
        self.assertTrue(all(row['source_event_kind'] is None for row in value['events']))
        self.assertEqual(sum(row['withheld_reason']=='identity_pending' for row in value['events']),1)
        doc = self.prepare()
        self.assertEqual(doc['model_sports'],['alpine','skijump'])
        self.assertEqual(doc['weekly_coverage']['alpine']['accepted_rows'],2)
        self.assertEqual(publication.model_sports(doc,('alpine','skijump')),('alpine','skijump'))

    def test_header_only_pending_alpine_keeps_unaffected_sport(self):
        (self.ski/'alpine/polars/excel365/men_chrono.csv').write_text('Date,ID\n')
        self.rebind(); doc = self.prepare()
        self.assertEqual(doc['model_sports'],['skijump'])
        self.assertEqual(doc['weekly_coverage']['alpine']['accepted_rows'],1)
        self.assertEqual(doc['weekly_coverage']['alpine']['missing_required_gender_histories'],['men'])
        binding = inputs.preparation_bindings(doc,prepared_root=self.prepared,logical_date=WEEK,sports=('skijump',))
        self.assertIn('alpine/men_chrono.csv',binding['prepared_files'])
        forged=deepcopy(doc);forged['model_sports']=['alpine','skijump']
        forged['weekly_coverage']['alpine']['status']='available'
        with self.assertRaises(publication.WeeklyRecapError):
            inputs.preparation_bindings(forged,prepared_root=self.prepared,logical_date=WEEK,sports=('alpine','skijump'))

    def test_bound_absent_history_is_explicit_unmodeled_not_synthetic_rows(self):
        (self.ski/'alpine/polars/excel365/men_chrono.csv').unlink()
        self.rebind(); doc=self.prepare()
        self.assertEqual(doc['model_sports'],['skijump'])
        self.assertEqual(doc['weekly_coverage']['alpine']['accepted_rows'],1)
        row=next(row for row in doc['histories'] if row['sport']=='alpine' and row['gender']=='men')
        self.assertIsNone(row['source_sha256']);self.assertEqual(row['source_state'],'absent_in_bound_commit')
        self.assertFalse((self.prepared/'alpine/men_chrono.csv').exists())
        binding=inputs.preparation_bindings(doc,prepared_root=self.prepared,logical_date=WEEK,sports=('skijump',))
        self.assertEqual(binding['prepared_files']['alpine/men_chrono.csv'],{'status':'absent'})
        (self.prepared/'alpine/men_chrono.csv').write_text('Date,ID\n')
        with self.assertRaises(publication.WeeklyRecapError):
            inputs.preparation_bindings(doc,prepared_root=self.prepared,logical_date=WEEK,sports=('skijump',))

    def test_absent_unbound_or_changed_history_remains_fatal(self):
        path=self.ski/'alpine/polars/excel365/men_chrono.csv'
        path.write_text('Date,ID\n2031-01-04,999\n')
        with self.assertRaises(publication.WeeklyRecapError):self.prepare()

    def test_zero_modeled_is_unavailable_not_generated(self):
        self.report['events'][0].update(withheld_from_rating=True,
            withheld_reason='coupled_rating_season_pending')
        self.report['canonical_rating'].update(eligible_events=0,withheld_events=2,
            eligible_input_rows=0,withheld_input_rows=3)
        for key in ('eligible_events','withheld_events','eligible_input_rows','withheld_input_rows'):
            self.final['canonical_rating'][key]=self.report['canonical_rating'][key]
        self.final['canonical_rating']['rated_accepted_rows']=0
        self.final['events']=[dict(e,raw_state='accepted',accepted_history_application='withheld')
                              for e in self.report['events']]
        for gender in ('men','ladies'):
            (self.ski/f'alpine/polars/excel365/{gender}_chrono.csv').write_text('Date,ID\n')
        self.rebind();doc=self.prepare(sports=('alpine',))
        self.assertEqual(doc['model_sports'],[])
        self.assertEqual(publication.model_sports(doc,('alpine',),allow_empty=True),())
        with self.assertRaises(publication.WeeklyRecapError):publication.model_sports(doc,('alpine',))
        self.assertEqual(readiness.receipt_states(('alpine',),doc['results_coverage'],doc)['alpine']['status'],'declared_unavailable')
        inputs.preparation_bindings(doc,prepared_root=self.prepared,logical_date=WEEK,sports=())

    def test_wrong_sector_cutoff_commit_and_partial_pair_rejected(self):
        for mutate in (lambda f:f.update(cutoff='2031-01-04'),
                       lambda f:f.update(sector='JP'),
                       lambda f:f.update(published_ski_commit='f'*40)):
            with self.subTest(mutate=mutate):
                with self.assertRaises(ValueError):self.observe(mutate=mutate)
        with self.assertRaises(ValueError):self.observe(omit='publication')
        projected=self.observe();projected['events'][0]['withheld_reason']='canonical_metadata_pending'
        with self.assertRaises(ValueError):coverage.validate(projected)
        projected=self.observe();key=json.loads(projected['events'][0]['source_event_key']);key[2]='2031'
        projected['events'][0]['source_event_key']=json.dumps(key,separators=(',',':'))
        with self.assertRaises(ValueError):coverage.validate(projected)
        self.run['head_branch']='feature'
        with self.assertRaises(ValueError):self.observe()

    def test_actual_normal_selector_dispatches_explicit_alpine_pair(self):
        raw,artifact=self.archive();real_run=subprocess.run;real_output=subprocess.check_output
        def run(command,*args,**kwargs):
            if command[:2]==['gh','api']:
                body={'workflow_runs':[self.run]} if '/workflows/' in command[-1] else {'artifacts':[artifact]}
                return subprocess.CompletedProcess(command,0,json.dumps(body),'')
            return real_run(command,*args,**kwargs)
        def output(command,*args,**kwargs):
            if command[:2]==['gh','api']:return raw
            return real_output(command,*args,**kwargs)
        target=self.output/'collected.json'
        with patch('subprocess.run',side_effect=run),patch('subprocess.check_output',side_effect=output):
            publication.verify_results_receipts('syverjohansen/blog',WEEK,('alpine',),target,
                event_projector=readiness.normal_event_projector(None,self.commit,WEEK,self.ski))
        receipt=json.loads(target.read_bytes())['receipts']['alpine']
        self.assertEqual(receipt['status'],'success')
        self.assertEqual(receipt['identity_coverage']['sport'],'alpine')
        self.assertNotIn('event_projection',receipt)

    def test_legacy_absent_typed_pair_and_sparse_closure(self):
        data=io.BytesIO()
        with zipfile.ZipFile(data,'w') as archive:archive.writestr('alpine-results-update/report.json','{}')
        raw=data.getvalue();_,artifact=self.archive()
        artifact.update(digest='sha256:'+digest(raw),size_in_bytes=len(raw))
        self.assertIsNone(coverage.normal_alpine_coverage(raw=raw,run=self.run,artifact=artifact,
            week=WEEK,ski_repository=self.repo,ski_revision=self.commit))
        import yaml
        workflow=yaml.safe_load((ROOT/'.github/workflows/weekly-recap.yml').read_text())
        for job,step in [('dependency-readiness','Check out only required recap calendars'),
                         ('recap-and-publish','Check out bounded recap inputs')]:
            sparse=next(s for s in workflow['jobs'][job]['steps'] if s.get('name')==step)['with']['sparse-checkout']
            self.assertIn('/elo/python/alpine/polars/excel365/raw_result_contexts.json',sparse)

if __name__=='__main__':unittest.main()
