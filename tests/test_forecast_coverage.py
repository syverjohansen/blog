"""Actual normal controller with supplied gates/model boundary, no real fit or fetch."""
import copy
import json
import unittest
from pathlib import Path
from unittest.mock import patch

from pipelines.forecast_coverage import consumed_roster
import test_cross_country_weekend_delivery as existing_delivery_tests
from test_cross_country_weekend_delivery import DAY, delivery, export


class RosterObservationTests(unittest.TestCase):
    def test_unknown_known_nonstarter_and_partial_remain_distinct(self):
        rows=[dict(id='1',official=False,announced=True,probability=1),
              dict(id='2',official=False,announced=True,probability=0),
              dict(id='3',official=False,announced=False,probability=None)]
        before=copy.deepcopy(rows);r=consumed_roster(rows)
        self.assertEqual(r['list_state'],'partial');self.assertEqual(r['counts']['known_nonstarters'],1)
        self.assertEqual(r['counts']['unknown'],1);self.assertEqual(rows,before)
        self.assertEqual(consumed_roster([])['list_state'],'missing')
        for row in rows[:2]:row.update(official=True,announced=False)
        self.assertFalse(consumed_roster(rows)['official_source'])

    def test_matrix_enumerates_all_sports_without_format_name_approval(self):
        doc=json.loads((Path(__file__).resolve().parents[1]/'docs/operations/forecast-format-coverage.json').read_text())
        self.assertEqual({r['sport'] for r in doc['rows']},{'cross-country','alpine','biathlon','nordic-combined','skijump'})
        self.assertTrue(any(r['forecast_support']=='unsupported' for r in doc['rows']))
        for row in doc['rows']:
            self.assertTrue(row['evidence'])
            self.assertEqual(set(row['roster_states']),{'present','partial','missing','late'})
            self.assertEqual(set(row['products']),{'race_picks','fantasy','market','weekly_recap'})
            self.assertNotIn('ready',[p['state'] for p in row['products'].values()])
            if 'Mixed' in row['sex_namespaces']:
                self.assertFalse(row['shared_planner_wired'])

    def test_actual_workflow_sparse_retains_roster_observation_module(self):
        import yaml
        root=Path(__file__).resolve().parents[1]
        doc=yaml.load((root/'.github/workflows/cross-country-weekend-shadow.yml').read_text(),Loader=yaml.BaseLoader)
        patterns=[s.get('with',{}).get('sparse-checkout','') for j in doc['jobs'].values() for s in j.get('steps',[])]
        self.assertTrue(any('/pipelines/forecast_coverage.py' in p and '/pipelines/forecast_event_readiness.py' in p for p in patterns))
        self.assertIn('from pipelines.forecast_coverage import consumed_roster',(root/'pipelines/cross_country_weekend_delivery.py').read_text())

    def test_bad_mask_cannot_become_qualified(self):
        base=dict(id='1',official=False,announced=False,probability=None)
        for change in [dict(probability=0),dict(official=True,announced=True),dict(official=True,probability=True)]:
            with self.subTest(change=change),self.assertRaises(ValueError):consumed_roster([{**base,**change}])
        with self.assertRaises(ValueError):consumed_roster([base,base])


class IndependentProductsTests(existing_delivery_tests.DeliveryTests):
    def test_partial_list_and_corrupt_optional_fantasy_keep_race_weekly_ready(self):
        # Only supplied normal admission/model boundary is stubbed, as in the
        # existing integration fixture. Typed R preflight, manifest validation,
        # all-five export validation, real aggregator and output seals execute.
        for athlete in self.masks['athletes']:
            for event in athlete['events']:
                event.update(official=False,announced=athlete['canonical_athlete_id']=='1',
                             probability=1 if athlete['canonical_athlete_id']=='1' else None)
        original=self.write_model
        def missing_game_workbook(args,report,save):
            original(args,report,save)
            (self.root/f'predictions/{DAY.replace("-","")}/weekend_fantasy_inputs.xlsx').unlink()
        with patch.object(delivery,'model_once',missing_game_workbook):
            r=delivery.run(self.args)
        self.assertEqual(self.calls,1);self.assertEqual(r['state'],'closed')
        self.assertEqual(r['products']['race_picks']['state'],'ready')
        self.assertEqual(r['products']['weekly']['state'],'ready')
        self.assertEqual(r['products']['fantasy']['state'],'failed')
        self.assertEqual(r['products']['market']['state'],'pending')
        for e in r['event_readiness']:
            self.assertEqual(e['roster']['list_state'],'partial')
            self.assertEqual(e['roster']['counts']['unknown'],1)
        delivery.stage_races(self.root,self.blog)
        r2=delivery.run(self.args);self.assertEqual(self.calls,1)
        self.assertEqual(r2['products']['race_picks']['state'],'ready')

    def test_corrupt_optional_game_pool_does_not_suppress_ready_race(self):
        original=self.write_model
        def corrupt(args,report,save):
            original(args,report,save)
            (self.root/f'predictions/{DAY.replace("-", "")}/weekend_fantasy_inputs.xlsx').write_bytes(b'not an XLSX file')
        with patch.object(delivery,'model_once',corrupt):
            r=delivery.run(self.args)
        self.assertEqual(self.calls,1)
        self.assertEqual(r['products']['race_picks']['state'],'ready')
        self.assertEqual(r['products']['fantasy']['state'],'failed')
        self.assertEqual(r['products']['weekly']['state'],'ready')

    def test_strict_default_fantasy_validation_still_rejects_missing_workbook(self):
        (self.root/'delivery').mkdir()
        self.write_model(self.args,{'model':{}},lambda:None)
        path=self.root/f'predictions/{DAY.replace("-","")}/weekend_fantasy_inputs.xlsx';path.unlink()
        from datetime import date
        kwargs=dict(runtime_dir=self.root/'runtime',prediction_root=self.root/'predictions',
                    logical_date=date.fromisoformat(DAY),n_simulations=1000,random_seed=20261127,
                    report_path=self.root/'optional.json')
        with self.assertRaisesRegex(RuntimeError,'fantasy input workbook'):
            delivery.validate_weekend_shadow(**kwargs)
        points=delivery.validate_weekend_shadow(**kwargs,validate_fantasy_inputs=False)
        self.assertEqual(points['fantasy_inputs']['status'],'not_validated')
        # Scope separation never ignores a common manifest error.
        (self.root/f'predictions/{DAY.replace("-","")}/shadow_manifest.json').write_text('{}')
        with self.assertRaisesRegex(RuntimeError,'manifest'):
            delivery.validate_weekend_shadow(**kwargs,validate_fantasy_inputs=False)
