"""Bounded supplied-snapshot evaluator controls; no real data or model runs."""
import copy
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from internal.fantasy_model_lab.example import fixture, rebind, run
from pipelines import fantasy_model_lab as lab


class FantasyModelLab(unittest.TestCase):
    def test_actual_cli_freezes_decisions_before_truth_and_scores_paired_teams(self):
        with tempfile.TemporaryDirectory() as d:
            out=Path(d)/'demo'
            run(out)
            decision=json.loads((out/'frozen-decisions.json').read_text())
            result=json.loads((out/'evaluation.json').read_text())
            self.assertTrue((out/'frozen-decisions.json').stat().st_mtime_ns <= (out/'results.json').stat().st_mtime_ns)
            self.assertTrue(result['paired_evaluable'])
            self.assertGreater(result['paired_model_minus_price'],0)
            self.assertEqual(result['oracle']['regret']['expected_points'],0)
            self.assertEqual(decision['data_class'],'synthetic_functional')
            for chosen in decision['decisions'].values():
                self.assertEqual(chosen['legality']['athlete_count'],16)
                self.assertLessEqual(chosen['cost'],100000)

    def test_aggregate_representation_is_explicit_and_q_mu_never_invented(self):
        snapshot,_=fixture();decision=lab.select(snapshot,lab.digest(snapshot))
        self.assertEqual(decision['forecast_role'],'original_retained_forecast')
        self.assertTrue(all(a['predictions'] is None for a in snapshot['athletes']))
        strict,_=fixture('per_event_q_mu');self.assertEqual(lab.select(strict,lab.digest(strict))['forecast_role'],'supplied_expected_points')
        strict['athletes'][0]['predictions']=None;rebind(strict)
        with self.assertRaises(lab.Unavailable):lab.select(strict,lab.digest(strict))

    def test_missing_prices_unknown_availability_and_late_inputs_are_unavailable(self):
        for mutation in ('price','eligibility','availability','late'):
            s,_=fixture()
            if mutation=='price':s['athletes'][0]['price']=None
            if mutation=='eligibility':s['athletes'][0]['eligibility']='unknown'
            rebind(s)
            if mutation=='availability':s['availability']['prices']['retained_at']=None
            if mutation=='late':s['availability']['eligibility']['retained_at']='2026-12-04T07:00:00Z'
            with self.subTest(mutation=mutation),self.assertRaises(lab.Unavailable):lab.select(s,lab.digest(s))

    def test_leakage_join_collision_and_invalid_team_fail_closed(self):
        mutations=[lambda s:s.update(realized_total=999),
                   lambda s:s['athletes'][0].update(place=1),
                   lambda s:s['events'][0].update(stage='qualification'),
                   lambda s:s['events'][0].update(competition='Olympics'),
                   lambda s:s['athletes'][0].update(price=True),
                   lambda s:s['athletes'][1].update(native=copy.deepcopy(s['athletes'][0]['native']))]
        for mutate in mutations:
            s,_=fixture();mutate(s);rebind(s)
            with self.assertRaises(ValueError):lab.select(s,lab.digest(s))
        s,truth=fixture();pin=lab.digest(s);d=lab.select(s,pin)
        d['decisions']['expected_points']['team'][0]['price']=1
        with self.assertRaises(ValueError):lab.evaluate(s,pin,d,truth)
        d=lab.select(s,pin);truth['rows'][0]['native']['fis_code']='999999'
        with self.assertRaises(ValueError):lab.evaluate(s,pin,d,truth)

    def test_missing_selected_results_preserve_unknown_and_explicit_status_policy(self):
        s,t=fixture();pin=lab.digest(s);d=lab.select(s,pin)
        t['rows']=t['rows'][1:]
        x=lab.evaluate(s,pin,d,t,True)
        self.assertEqual(x['teams']['expected_points']['status'],'UNSCORABLE')
        self.assertIsNone(x['teams']['expected_points']['total'])
        self.assertIsNone(x['paired_model_minus_price'])
        self.assertEqual(x['oracle']['status'],'UNAVAILABLE_UNKNOWN_POOL_OUTCOMES')
        s,t=fixture();d=lab.select(s,lab.digest(s));t['rows'][0].update(status='DNF',place=None)
        x=lab.evaluate(s,lab.digest(s),d,t)
        self.assertEqual(x['teams']['expected_points']['contributions'][0]['events'][0]['points'],0)
        t['rows'][0]['place']=99
        with self.assertRaises(ValueError):lab.evaluate(s,lab.digest(s),d,t)

    def test_unknown_nonselected_pool_member_blocks_oracle_but_not_paired_score(self):
        s,t=fixture();extra=copy.deepcopy(s['athletes'][-1]);extra.update(canonical_id='fixture-L-9',price=1,aggregate_expected_points=0)
        extra['native']={'namespace':'FIS:CC','profile_id':'120009','fis_code':'20009'}
        s['athletes'].append(extra);s['coverage'].update(pool_athletes=19,market_athletes=23);rebind(s)
        pin=lab.digest(s);t['snapshot_sha256']=pin;d=lab.select(s,pin)
        x=lab.evaluate(s,pin,d,t,True)
        self.assertTrue(x['paired_evaluable'])
        self.assertEqual(x['oracle']['status'],'UNAVAILABLE_UNKNOWN_POOL_OUTCOMES')

    def test_pinned_consumed_bytes_and_existing_outputs_are_not_replaced(self):
        with tempfile.TemporaryDirectory() as d:
            p=Path(d)/'input.json';p.write_bytes(b'{"x":1,"x":2}')
            raw_hash=__import__('hashlib').sha256(p.read_bytes()).hexdigest()
            with self.assertRaises(lab.LabError):lab.read_pinned(p,raw_hash)
            p.write_text('{}')
            with self.assertRaises(lab.LabError):lab.read_pinned(p,'0'*64)
            output=Path(d)/'decision.json';lab.write_new(output,{'frozen':True})
            before=output.read_bytes()
            with self.assertRaises(FileExistsError):lab.write_new(output,{'frozen':False})
            self.assertEqual(output.read_bytes(),before)

if __name__=='__main__':unittest.main()
