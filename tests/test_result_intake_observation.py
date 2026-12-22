"""Fictional result-update observations: no provider, history or model calls."""
import copy
import ast
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from types import SimpleNamespace

SOURCE = Path(__file__).resolve().parents[1] / 'pipelines/result_intake_observation.py'
spec = importlib.util.spec_from_file_location('result_intake_observation_fixture', SOURCE)
observer = importlib.util.module_from_spec(spec)
spec.loader.exec_module(observer)

def encoded(value):
    return (json.dumps(value, sort_keys=True) + '\n').encode()

def seal(value):
    raw = encoded(value)
    return raw, hashlib.sha256(raw).hexdigest()

class Observations(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup)
        self.repo = Path(self.tmp.name)
        self.git('init', '-q'); self.git('config', 'user.email', 'fixture@example.invalid')
        self.git('config', 'user.name', 'Fictional Fixture')
        products = {}
        for role in ['queue', 'raw_ledger']:
            raw = encoded({'fixture': role})
            path = self.repo / (role + '.json'); path.write_bytes(raw)
            products[role] = dict(path=path.name, sha256=observer.digest(raw), bytes=len(raw),
                                  git_blob=self.git('hash-object', str(path)))
        self.git('add', '.'); self.git('commit', '-qm', 'fictional intake only')
        self.commit = self.git('rev-parse', 'HEAD')
        events, actors = [], []
        for sex, native, state in [('M', '901', 'unresolved'), ('L', '902', 'known'),
                                    ('Mixed', '903', 'conflict')]:
            kind = 'team' if sex == 'Mixed' else 'individual'
            key = json.dumps(['JP', '2031-01-04', sex, '2031', '1', kind, native])
            events.append(dict(event_key=key, date='2031-01-04', sex=sex,
                source_native_id=native, season='2031', local_race='1', event_kind=kind,
                raw_count=1, canonical_known_count=int(state == 'known'),
                canonical_application_pending_count=int(state != 'known'),
                source_context_conflict=False, withheld_from_rating=True,
                withheld_reason='coupled_rating_season_pending' if state == 'known' else 'identity_pending',
                canonical_rating_state='pending', raw_state='normalized_candidate',
                accepted_history_application='not_run'))
            actors.append(dict(source_record=len(actors)+1, event_key=key, sector='JP', provider='FIS',
                source_sex=sex, native_id=native, identity_state=state,
                canonical_local_id='42' if state == 'known' else None,
                history_state='unchecked', model_admission='pending',
                canonical_application_ready=state == 'known', source_label='Source '+native,
                provider_code='code-'+native, source_nation='Source Nation', source_year='2000',
                source_url='https://example.invalid/results/'+native, source_sha256='c'*64,
                canonical_name='Canonical Athlete' if state == 'known' else None,
                canonical_nation='Canonical Nation' if state == 'known' else None,
                source_role='canonical_local' if state == 'known' else None))
        self.report = dict(schema_version=observer.INTAKE, status='success',
            publication_state='candidate_not_published', cutoff='2031-01-04',
            accepted_ski_input_commit='a'*40, source_appearance_count=3,
            identity_counts={'unresolved':1, 'known':1, 'conflict':1}, events=events, entrants=actors,
            raw_result_context=dict(state='normalized_candidate', complete_context=None,sha256='d'*64),
            canonical_rating=dict(eligible_input_rows=0, withheld_input_rows=3, eligible_events=0,
                withheld_events=3, blocked_season_sex_components=[['2031','M'],['2031','L']]),
            **{role:dict(sha256=ref['sha256']) for role,ref in products.items()})
        self.report['correspondence_validation'] = dict(
            schema_version='nordicnumbers.identity-intake-correspondence/v1',status='passed',
            source_appearances=3,current_occurrences=3,normalized_input_sha256='d'*64,
            queue_sha256=products['queue']['sha256'],raw_ledger_sha256=products['raw_ledger']['sha256'])
        self.final = dict(schema_version=observer.PUBLICATION, status='success',
            publication_state='published', cutoff=self.report['cutoff'],
            accepted_ski_input_commit='a'*40, published_ski_commit=self.commit,
            observed_remote_commit=self.commit, source_report_sha256=seal(self.report)[1],
            source_appearance_count=3, identity_counts=self.report['identity_counts'],
            correspondence_validation=copy.deepcopy(self.report['correspondence_validation']),
            accepted_intake_products=products, complete_context=None,
            raw_result_context=dict(self.report['raw_result_context'],state='accepted'),
            events=[dict(e,raw_state='accepted',accepted_history_application='withheld') for e in events],
            canonical_rating=dict(self.report['canonical_rating'],rated_accepted_rows=0,
                                  application=None,accepted_history_products=[]))

    def git(self,*args):
        return subprocess.check_output(['git','-C',str(self.repo),*args],text=True).strip()

    def observe(self, published=False):
        raw, sha = seal(self.report)
        kwargs=dict(report_raw=raw, report_sha256=sha,expected_cutoff='2031-01-04')
        if published:
            kwargs.update(publication_raw=seal(self.final)[0], publication_sha256=seal(self.final)[1],
                          ski_repository=self.repo,accepted_ski_commit=self.commit)
        return observer.observe_result_intake(**kwargs)

    def test_candidate_keeps_every_appearance_without_admission(self):
        result=self.observe()
        self.assertEqual([e['entrants'][0] for e in result['events']],self.report['entrants'])
        self.assertFalse(result['forecast_roster_admission'])
        self.assertEqual(result['state'],'pending')
        self.assertEqual(result['events'][2]['support'],'unsupported')
        self.assertEqual(result['events'][0]['event_key'],'skijump:M:2031-01-04:source-901')
        self.assertIsNone(result['events'][0]['final_native_id'])

    def test_source_and_canonical_metadata_remain_separate(self):
        actor = self.observe()['events'][1]['entrants'][0]
        self.assertEqual(actor['source_label'], 'Source 902')
        self.assertEqual(actor['canonical_name'], 'Canonical Athlete')
        self.assertEqual(actor['source_nation'], 'Source Nation')
        self.assertEqual(actor['canonical_nation'], 'Canonical Nation')
        self.assertEqual(actor['provider_code'], 'code-902')
        self.assertEqual(actor['source_year'], '2000')
        self.assertEqual(actor['source_sha256'], 'c'*64)
        self.assertEqual(actor['source_url'], 'https://example.invalid/results/902')
        self.assertEqual(actor['source_role'], 'canonical_local')
        self.assertEqual(actor['history_state'], 'unchecked')
        self.assertEqual(actor['model_admission'], 'pending')

    def test_literal_team_kind_is_unsupported_without_optional_entity_label(self):
        event = self.report['events'][0]
        parts = json.loads(event['event_key']); parts[5] = 'team'
        event.update(event_key=json.dumps(parts), event_kind='team')
        self.report['entrants'][0]['event_key'] = event['event_key']
        result = self.observe()
        self.assertEqual(result['events'][0]['support'], 'unsupported')
        self.assertEqual(result['events'][0]['sex'], 'M')
        self.assertEqual(result['appearance_count'],3)

    def test_accepted_raw_zero_rated_stays_pending(self):
        result=self.observe(True)
        self.assertEqual(result['rated_accepted_rows'],0)
        for event in result['events']:
            self.assertEqual(event['raw_state'],'accepted')
            self.assertEqual(event['update_state'],'pending')
            self.assertIsNone(event['rated_accepted_rows'])
            self.assertIsNone(event['complete_context'])

    def test_resolved_actor_stays_withheld_by_season_dependency(self):
        result = self.observe()
        women = result['events'][1]
        self.assertEqual(women['entrants'][0]['identity_state'], 'known')
        self.assertEqual(women['withheld_reason'], 'coupled_rating_season_pending')
        self.assertEqual(women['canonical_rating_state'], 'pending')
        self.assertEqual(result['reported_rating_input_disposition']['eligible_input_rows'], 0)
        self.assertEqual(result['reported_rating_input_disposition']['blocked_season_sex_components'],
                         [['2031','M'],['2031','L']])

    def test_independent_women_component_does_not_inherit_men_pending(self):
        # Producer supplies the dependency projection; consumer does not compute
        # season K, remove pending entrants or replay later priors itself.
        self.report['events'].pop(); self.report['entrants'].pop()
        self.report['source_appearance_count'] = 2
        self.report['identity_counts'] = {'unresolved':1,'known':1}
        self.report['correspondence_validation'].update(source_appearances=2,current_occurrences=2)
        women = self.report['events'][1]
        women.update(withheld_from_rating=False, withheld_reason=None, canonical_rating_state='ready')
        self.report['canonical_rating'].update(eligible_input_rows=1,withheld_input_rows=1,
            eligible_events=1,withheld_events=1,blocked_season_sex_components=[['2031','M']])
        result = self.observe()
        self.assertEqual(result['events'][0]['withheld_reason'], 'identity_pending')
        self.assertIsNone(result['events'][1]['withheld_reason'])
        self.assertEqual(result['events'][1]['canonical_rating_state'], 'ready')
        self.assertIsNone(result['events'][1]['rated_accepted_rows'])
        self.assertFalse(result['forecast_roster_admission'])
        self.assertEqual(result['appearance_count'], 2)

    def test_correspondence_assertion_is_preserved_without_importing_producer(self):
        result = self.observe(True)
        self.assertEqual(result['reported_correspondence_validation'],
                         self.report['correspondence_validation'])

    def test_correspondence_must_bind_current_inputs_counts_and_publication(self):
        original = copy.deepcopy(self.report)
        for key,value in [('status','pending'),('source_appearances',4),('current_occurrences',2),
                          ('queue_sha256','e'*64),('raw_ledger_sha256','e'*64),
                          ('normalized_input_sha256','e'*64)]:
            with self.subTest(key=key):
                self.report = copy.deepcopy(original)
                self.report['correspondence_validation'][key] = value
                with self.assertRaises(ValueError):self.observe()
        self.report = original
        self.final['correspondence_validation']['status'] = 'pending'
        with self.assertRaisesRegex(ValueError,'published producer correspondence'):
            self.observe(True)

    def test_source_corruption_rejects_instead_of_becoming_identity_pending(self):
        original=copy.deepcopy(self.report)
        mutations=[lambda r:r['entrants'][0].update(source_record=2),
                   lambda r:r['entrants'][0].update(source_sex='L'),
                   lambda r:r['entrants'][0].update(history_state='ready'),
                   lambda r:r['events'][0].update(source_context_conflict=True),
                   lambda r:r['events'][0].update(raw_count=2),
                   lambda r:r['canonical_rating'].update(eligible_input_rows=1),
                   lambda r:r.update(cutoff='2031-01-05')]
        for mutation in mutations:
            with self.subTest(mutation=mutation):
                self.report=copy.deepcopy(original);mutation(self.report)
                with self.assertRaises(ValueError):self.observe()

    def test_publication_corruption_rejects(self):
        original=copy.deepcopy(self.final)
        mutations=[lambda f:f.update(source_report_sha256='b'*64),
                   lambda f:f.update(observed_remote_commit='b'*40),
                   lambda f:f.update(complete_context=True),
                   lambda f:f['canonical_rating'].update(rated_accepted_rows=3),
                   lambda f:f['events'][0].update(accepted_history_application='normal_application_receipted')]
        for mutation in mutations:
            with self.subTest(mutation=mutation):
                self.final=copy.deepcopy(original);mutation(self.final)
                with self.assertRaises(ValueError):self.observe(True)

    def test_named_product_worktree_tamper_rejects(self):
        (self.repo/'queue.json').write_text('{}')
        with self.assertRaisesRegex(ValueError,'product bytes'):self.observe(True)

    def test_absent_handoff_needs_no_repository(self):
        self.assertEqual(observer.runtime_observations(self.repo,{},None),([],[]))

    def test_pinned_runtime_handoff_and_duplicate_rejection(self):
        raw,sha=seal(self.report);(self.repo/'report.json').write_bytes(raw)
        binding=dict(schema_version='nordicnumbers.result-intake-handoff/v1',
                     report=dict(file='report.json',sha256=sha),cutoff='2031-01-04')
        observations,paths=observer.runtime_observations(self.repo,{'result_intakes':[binding]},None)
        self.assertEqual(len(observations),1);self.assertEqual(paths,[self.repo.resolve()/'report.json'])
        with self.assertRaisesRegex(ValueError,'duplicate'):
            observer.runtime_observations(self.repo,{'result_intakes':[binding,binding]},None)
        (self.repo/'report.json').write_bytes(raw+b' ')
        with self.assertRaisesRegex(ValueError,'digest differs'):
            observer.runtime_observations(self.repo,{'result_intakes':[binding]},None)

    def test_normal_archive_members_need_explicit_pinned_handoff(self):
        directory = self.repo / 'ski-jumping-results-update'
        (directory/'intake').mkdir(parents=True)
        report_raw, report_sha = seal(self.report)
        final_raw, final_sha = seal(self.final)
        (directory/'intake/report.json').write_bytes(report_raw)
        (directory/'report.json').write_bytes(final_raw)
        # Even matching normal artifact names are never discovered implicitly.
        self.assertEqual(observer.runtime_observations(self.repo,{},self.repo),([],[]))
        binding = dict(schema_version='nordicnumbers.result-intake-handoff/v1',
            report=dict(file='ski-jumping-results-update/intake/report.json',sha256=report_sha),
            publication=dict(file='ski-jumping-results-update/report.json',sha256=final_sha),
            cutoff='2031-01-04', accepted_ski_commit=self.commit)
        results, paths = observer.runtime_observations(
            self.repo,{'result_intakes':[binding]},self.repo)
        self.assertEqual(results[0]['rated_accepted_rows'],0)
        self.assertEqual(results[0]['publication_sha256'],final_sha)
        self.assertEqual(len(paths),4)  # Two transported receipts, two named Git products.

    def test_no_receipt_path_escape(self):
        binding=dict(schema_version='nordicnumbers.result-intake-handoff/v1',
                     report=dict(file='../outside.json',sha256='a'*64),cutoff='2031-01-04')
        with self.assertRaisesRegex(ValueError,'unsafe'):
            observer.runtime_observations(self.repo,{'result_intakes':[binding]},None)

    def caller(self, directory, bindings, initialize=True):
        # Execute verbatim normal caller/read/write functions with their stdlib
        # closure. The missing-phase boundary must return before any R/model,
        # roster, optional-price or publication function can be reached.
        path = SOURCE.with_name('cross_country_weekend_delivery.py')
        tree = ast.parse(path.read_text())
        functions = [node for node in tree.body if isinstance(node,ast.FunctionDef)
                     and node.name in {'now','read','write','run'}]
        namespace = dict(Path=Path,json=json,tempfile=tempfile,os=os,
            datetime=datetime,timezone=timezone,
            SCHEMA='nordicnumbers.xc-weekend-delivery/v1',
            PRODUCTS=('race_picks','weekly','fantasy','market','builder'),
            runtime_observations=observer.runtime_observations,
            export=SimpleNamespace(require=observer.require,
                digest=lambda p:observer.digest(Path(p).read_bytes())))
        exec(compile(ast.Module(body=functions,type_ignores=[]),str(path),'exec'),namespace)
        directory.mkdir(exist_ok=True)
        if initialize:
            (directory/'run_metadata.json').write_text(json.dumps(dict(logical_date='2031-01-04',
                n_simulations=1000,random_seed=123,result_intakes=bindings)))
        args=SimpleNamespace(root=directory,
                             logical_date=json.loads((directory/'run_metadata.json').read_bytes())['logical_date'],
                             ski_repository=self.repo,phase_authority=None)
        return namespace['run'](args)

    def test_actual_caller_keeps_missing_phase_gate_and_pending_products(self):
        for with_intake in [False,True]:
            with self.subTest(with_intake=with_intake):
                directory = self.repo/('caller-'+str(with_intake))
                directory.mkdir()
                raw,sha=seal(self.report)
                (directory/'intake.json').write_bytes(raw)
                binding=dict(schema_version='nordicnumbers.result-intake-handoff/v1',
                    report=dict(file='intake.json',sha256=sha),cutoff='2031-01-04')
                result = self.caller(directory,[binding] if with_intake else [])
                self.assertEqual(result['state'],'pending')
                self.assertEqual(result['reason'],'missing independently verified phase/deadline plan')
                self.assertEqual(result['model'],{'state':'not_started','calls':0})
                self.assertTrue(all(p['state']=='pending' for p in result['products'].values()))
                self.assertEqual(len(result['source_updates']),int(with_intake))
                if with_intake:
                    self.assertEqual(result['source_updates'][0]['appearance_count'],3)
                    self.assertFalse(result['source_updates'][0]['forecast_roster_admission'])

if __name__ == '__main__':unittest.main()
