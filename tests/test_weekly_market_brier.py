"""Exact toy and independent Decimal checks; never infer missing labels."""
from decimal import Decimal, localcontext
from itertools import product
import unittest

from pipelines.weekly_market_recap import brier_comparison, brier_summary


def row(p,q,rank):
    return dict(model_percent=p,market_percent=q,finish_rank=rank,
                outcome_status='unavailable' if rank is None else 'classified')


class WeeklyMarketBrierTests(unittest.TestCase):
    def test_hand_calculated_binary_mean_and_units(self):
        r=brier_comparison([row(60,80,1),row(40,20,2)])
        self.assertAlmostEqual(r['model'],.16);self.assertAlmostEqual(r['market'],.04)
        self.assertAlmostEqual(r['delta'],.12);self.assertEqual((r['known'],r['matched']),(2,2))
        self.assertTrue(r['complete']);self.assertAlmostEqual(r['delta_bounds'][0],.12)
        self.assertEqual(r['delta_bounds'][0],r['delta_bounds'][1])

    def test_missing_outcome_is_not_loss_and_paired_bounds_share_label(self):
        r=brier_comparison([row(80,70,1),row(30,20,None)])
        self.assertAlmostEqual(r['model'],.04);self.assertAlmostEqual(r['market'],.09)
        self.assertEqual((r['known'],r['unknown'],r['matched']),(1,1,2))
        for a,b in zip(r['delta_bounds'],[-.10,0]):self.assertAlmostEqual(a,b)
        for a,b in zip(r['model_bounds'],[.065,.265]):self.assertAlmostEqual(a,b)
        self.assertFalse(r['complete'])

    def test_zero_one_and_all_unknown_are_explicit(self):
        r=brier_comparison([row(100,0,1),row(0,100,2)])
        self.assertEqual((r['model'],r['market']),(0,1))
        r=brier_comparison([row(50,40,None)])
        self.assertIsNone(r['model']);self.assertIsNone(r['market']);self.assertEqual(r['known'],0)
        s=brier_summary([{'brier':r}]);self.assertIsNone(s['model']);self.assertEqual(s['scored_events'],0)

    def test_equal_event_weighting_not_pooled_athlete_weighting(self):
        a=brier_comparison([row(100,50,1)])
        b=brier_comparison([row(50,100,1),row(50,0,2),row(50,0,3)])
        s=brier_summary([{'brier':a},{'brier':b}])
        self.assertEqual((s['model'],s['market'],s['delta']),(.125,.125,0))
        self.assertEqual((s['known'],s['matched']),(4,4))

    def test_no_renormalization_of_raw_market(self):
        r=brier_comparison([row(60,90,1),row(40,60,2)])
        self.assertAlmostEqual(r['market'],(.1**2+.6**2)/2)

    def test_permutation_and_decimal_oracle_with_unknown_bounds(self):
        rows=[row(33.333,47.619,1),row(12.345,8.941,2),row(2.6,.794,None),row(0,.332,None)]
        a=brier_comparison(rows);b=brier_comparison(list(reversed(rows)))
        self.assertEqual(a,b)
        with localcontext() as context:
            context.prec=60
            known=[r for r in rows if r['finish_rank'] is not None]
            for name,key in [('model','model_percent'),('market','market_percent')]:
                expected=sum((Decimal(str(r[key]))/100-int(r['finish_rank']==1))**2 for r in known)/len(known)
                self.assertAlmostEqual(a[name],float(expected),places=15)
            deltas=[]
            for labels in product((0,1),repeat=2):
                ys=[1,0,*labels]
                delta=sum((Decimal(str(r['model_percent']))/100-y)**2-(Decimal(str(r['market_percent']))/100-y)**2 for r,y in zip(rows,ys))/len(rows)
                deltas.append(delta)
            self.assertAlmostEqual(a['delta_bounds'][0],float(min(deltas)),places=15)
            self.assertAlmostEqual(a['delta_bounds'][1],float(max(deltas)),places=15)

    def test_invalid_or_mislabelled_outcome_is_not_scored(self):
        for r in [dict(row(20,30,None),outcome_status='classified'),dict(row(20,30,0)),dict(row(20,30,1),outcome_status='unavailable'),row(-1,30,1),row(20,101,1)]:
            with self.assertRaises(ValueError):brier_comparison([r])


if __name__=='__main__':unittest.main()
