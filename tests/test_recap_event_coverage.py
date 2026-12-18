from copy import deepcopy
from datetime import date
import json
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

from pipelines.recap_event_coverage import event_coverage, weekly_contract, NC_DISCLOSURE
from pipelines import weekly_recap_publication as pub


class EventRecapCoverageTests(unittest.TestCase):
    def setUp(self):
        self.event = {'sport':'cross-country','sex':'L','race_date':'2026-12-13',
            'source_native_id':'10','final_native_id':'11',
            'event_key':'cross-country:L:2026-12-13:11','schedule_sha256':'a'*64,'phase_sha256':'b'*64}
        self.support={'supported':True,'source_sha256':'c'*64}
        self.results={'state':'complete','event_key':self.event['event_key'],
            'receipt_sha256':'d'*64,'projection_sha256':'e'*64,'complete_context':True,
            'observations':60,'accepted_ski_sha':'f'*40,'accepted_at':'2026-12-14T02:00:00Z'}
    def plan(self, **kwargs):
        args=dict(logical_date='2026-12-14',support=self.support,roster='missing',
                  results=self.results,clock='2026-12-14T04:00:00Z')
        args.update(kwargs);return event_coverage(self.event,**args)
    def delivery(self, state='generated'):
        return {'event_key':self.event['event_key'],'result_key':self.plan()['result_key'],
            'lifecycle':state,'artifact_sha256':'1'*64,'proof_sha256':'2'*64,
            'generated_at':'2026-12-14T03:00:00Z','commit_sha':'3'*40,
            'live_body_sha256':'4'*64,'verified_at':'2026-12-14T03:20:00Z'}
    def test_all_list_states_are_observation_only_not_a_recap_gate(self):
        plans=[self.plan(roster=s) for s in ('present','partial','missing','late')]
        self.assertTrue(all(p['state']=='ready' and p['lifecycle']=='not_generated' for p in plans))
        self.assertEqual(len({p['result_key'] for p in plans}),1)
        self.assertTrue(all(p['execution_authority'] is False for p in plans))
    def test_missing_results_stays_pending_even_with_full_startlist(self):
        self.assertEqual(self.plan(results=None,roster='present')['state'],'pending')
        self.results.update(state='pending');self.assertEqual(self.plan()['action'],'await_results')
        self.results.update(state='blocked');self.assertEqual(self.plan()['state'],'failed')
    def test_sport_success_or_classified_only_cannot_claim_event_complete(self):
        for changes in ({'state':'success'},{'complete_context':False},{'observations':0}):
            with self.subTest(changes=changes):
                result={**self.results,**changes}
                with self.assertRaises(ValueError):self.plan(results=result)
        with self.assertRaises(ValueError):self.plan(results={'state':'complete','event_key':self.event['event_key']})
    def test_exact_event_and_physical_phase_required(self):
        for changes in ({'event_key':'cross-country:L:2026-12-13:99'}, {'accepted_at':'2027-01-01T00:00:00Z'}):
            with self.subTest(changes=changes),self.assertRaises(ValueError):self.plan(results={**self.results,**changes})
        self.event['final_native_id']=None;self.event['event_key']='cross-country:L:2026-12-13:source-10';self.results['event_key']=self.event['event_key']
        with self.assertRaises(ValueError):self.plan()
    def test_absent_support_and_nc_are_visible_unsupported_not_global_failure(self):
        self.assertEqual(self.plan(support=None)['state'],'unsupported')
        self.assertEqual(self.plan(support={'supported':False,'source_sha256':'c'*64})['state'],'unsupported')
        self.event.update(sport='nordic-combined',event_key='nordic-combined:L:2026-12-13:11')
        self.assertEqual(self.plan()['reason'],NC_DISCLOSURE)
    def test_generated_published_live_and_unchanged_delivery_do_not_collapse(self):
        for lifecycle in ('generated','published','live_verified'):
            with self.subTest(lifecycle=lifecycle):
                plan=self.plan(delivery=self.delivery(lifecycle),roster='late')
                self.assertEqual(plan['lifecycle'],lifecycle)
                self.assertEqual(plan['action'],'resume_sealed_publication' if lifecycle=='generated' else 'none')
        self.assertEqual(self.plan()['lifecycle'],'not_generated')
    def test_late_results_change_content_once_list_arrival_does_not(self):
        old=self.delivery('published');self.results['projection_sha256']='5'*64
        self.results['accepted_at']='2026-12-14T03:50:00Z'
        plan=self.plan(delivery=old);self.assertTrue(plan['result_arrived_after_deadline'])
        self.assertEqual(plan['action'],'normal_weekly_refresh_gate');self.assertEqual(plan['lifecycle'],'not_generated')
        fresh=self.delivery('published')
        self.assertEqual(self.plan(delivery=fresh,roster='present')['action'],'none')
        self.assertEqual(self.plan(delivery=fresh,roster='late')['action'],'none')
    def test_new_receipt_or_unrelated_ski_commit_does_not_change_key(self):
        original=self.plan()['result_key'];self.results.update(receipt_sha256='6'*64,accepted_ski_sha='7'*40)
        self.assertEqual(original,self.plan()['result_key'])
    def test_delivery_proof_is_required_for_publication_or_live_claim(self):
        for lifecycle,field in [('generated','artifact_sha256'),('published','commit_sha'),('live_verified','live_body_sha256')]:
            with self.subTest(lifecycle=lifecycle):
                proof=self.delivery(lifecycle);proof.pop(field)
                with self.assertRaises(ValueError):self.plan(delivery=proof)
        proof=self.delivery('live_verified');proof['verified_at']='2027-01-01T00:00:00Z'
        with self.assertRaises(ValueError):self.plan(delivery=proof)
    def test_utc_week_deadline_no_event_contract_and_wrong_week(self):
        contract=weekly_contract(date(2026,12,14))
        self.assertEqual(contract['initial_deadline_utc'],'2026-12-14T03:30:00Z')
        self.assertIn('accepted calendars',contract['no_event_authority'])
        self.assertTrue(self.plan()['deadline_passed']);self.assertFalse(self.plan()['result_arrived_after_deadline'])
        with self.assertRaises(ValueError):self.plan(logical_date='2026-12-21')
    def test_independent_format_support_does_not_hide_another_event(self):
        denied=self.plan(support={'supported':False,'source_sha256':'c'*64})
        ready=self.plan();self.assertEqual((denied['state'],ready['state']),('unsupported','ready'))
    def test_actual_early_sparse_checkout_contains_runtime_import_closure(self):
        import subprocess
        import yaml
        root=Path(__file__).resolve().parents[1]
        workflow=yaml.safe_load((root/'.github/workflows/weekly-recap.yml').read_text())
        checkout=next(s for s in workflow['jobs']['dependency-readiness']['steps'] if s.get('name')=='Check out accepted readiness source')
        paths=checkout['with']['sparse-checkout'].splitlines()
        self.assertIn('/pipelines/recap_event_coverage.py',paths)
        self.assertIn('/pipelines/recap_receipt_projection.py',paths)
        with tempfile.TemporaryDirectory() as temp:
            target=Path(temp)
            for name in paths:
                src=root/name.lstrip('/')
                dst=target/name.lstrip('/');dst.parent.mkdir(parents=True,exist_ok=True);dst.write_bytes(src.read_bytes())
            run=subprocess.run([sys.executable,'-B','-c','from pipelines.weekly_recap_readiness import report_base, normal_event_projector; from datetime import date; normal_event_projector(object(),"a"*40,date(2026,12,14)); assert report_base(date(2026,12,14))["product_coverage"]["startlist_requirement"]=="not_required"'],cwd=target,capture_output=True,text=True)
            self.assertEqual(run.returncode,0,run.stderr)

    def test_mixed_and_team_events_remain_visible_unsupported_without_coercion(self):
        for sport,sex,kind in [('biathlon','Mixed','team'),('skijump','Mixed','team'),
                               ('nordic-combined','Mixed','team'),('cross-country','L','team')]:
            with self.subTest(sport=sport,sex=sex,kind=kind):
                event={**self.event,'sport':sport,'sex':sex,'entity_kind':kind,
                       'event_key':f'{sport}:{sex}:2026-12-13:11'}
                result=event_coverage(event,logical_date='2026-12-14',support=self.support,
                    roster='missing',results=None,clock='2026-12-14T04:00:00Z')
                self.assertEqual(result['event_key'],event['event_key'])
                self.assertEqual(result['state'],'unsupported')
                self.assertEqual(result['reason'],'shared mixed/team receipt adapter not yet certified')
                self.assertEqual(result['lifecycle'],'not_generated')
                self.assertFalse(result['execution_authority'])
        self.assertEqual(self.plan()['state'],'ready')

    def test_normal_render_has_nc_disclosure_without_claiming_nc_models(self):
        with tempfile.TemporaryDirectory() as temp:
            root=Path(temp)
            for sport in pub.SUPPORTED_SPORTS:
                for gender in pub.GENDERS:
                    for kind in pub.ARTIFACT_TYPES:
                        path=root/sport/(gender+'_'+kind+'.json');path.parent.mkdir(exist_ok=True)
                        path.write_text(json.dumps({'headers':['Skier','Nation','Change'],'rows':[['Synthetic','NOR',1]]}))
            market=SimpleNamespace(render_market_section=lambda *args: ['Market unavailable in synthetic fixture'])
            with patch.dict(sys.modules,{'pipelines.weekly_market_recap':market}):
                post=pub.render_post(date(2026,12,14),tuple(sorted(pub.SUPPORTED_SPORTS)),root)
            self.assertEqual(post.count(NC_DISCLOSURE),1)
            self.assertEqual(post.count('/datatable '),24)
            self.assertNotIn('nordic-combined/datatable',post)
