"""Supplied future event facts, never a venue-specific authority or model fit."""
import copy
import unittest
from pipelines.forecast_event_readiness import plan_event

CLOCK='2031-01-04T05:02:00Z'
EVENT={'event_key':'cross-country:M:2031-01-04:903','sport':'cross-country','sex':'M',
       'race_date':'2031-01-04','source_native_id':'901','final_native_id':'903','format':'Sprint F','schedule_sha256':'1'*64,
       'phase_sha256':'2'*64,'forecast_deadline_utc':'2031-01-04T09:00:00Z',
       'earliest_phase_utc':'2031-01-04T09:00:00Z'}
CAP={'model':True,'race_picks':True,'fallback':True,'fantasy':True}
PENDING={'state':'pending'}
OFFICIAL={'state':'ready','receipt_sha256':'3'*64}
FALLBACK={'state':'ready','basis':'qualified_announced_projected','receipt_sha256':'4'*64}


class ForecastReadinessTests(unittest.TestCase):
    def plan(self,**overrides):
        args=dict(capabilities=CAP,official=PENDING,fallback=FALLBACK,clock=CLOCK)
        args.update(overrides)
        return plan_event(copy.deepcopy(EVENT),**args)

    def test_qualified_fallback_is_inputs_ready_not_a_forecast(self):
        p=self.plan()
        self.assertEqual(p['source']['basis'],'qualified_announced_projected')
        self.assertEqual(p['generation']['action'],'generate_once')
        self.assertTrue(all(v['state']=='pending' for v in p['products'].values()))

    def test_official_preferred_and_failed_official_cannot_hide_conflict(self):
        self.assertEqual(self.plan(official=OFFICIAL,fallback={**FALLBACK,'receipt_sha256':'old-unusable'})['source']['basis'],'official')
        self.assertEqual(self.plan(official={'state':'failed'})['generation']['state'],'failed')

    def test_missing_or_unadmitted_source_pending_not_empty_field(self):
        self.assertEqual(self.plan(fallback=None)['generation']['state'],'pending')
        self.assertEqual(self.plan(fallback={'state':'pending'})['generation']['state'],'pending')
        self.assertEqual(self.plan(capabilities={**CAP,'fallback':False})['generation']['state'],'pending')
        with self.assertRaisesRegex(ValueError,'receipt hash'):
            self.plan(fallback={**FALLBACK,'receipt_sha256':'forged'})

    def test_unsupported_model_and_daily_phase_are_explicit(self):
        p=self.plan(capabilities={**CAP,'model':False})
        self.assertEqual(p['generation']['state'],'unsupported')
        p=self.plan(capabilities={**CAP,'race_picks':False})
        self.assertEqual(p['generation']['state'],'ready')
        self.assertEqual(p['products']['race_picks']['state'],'unsupported')

    def model(self):
        return {'state':'ready','event_key':EVENT['event_key'],'source_sha256':'4'*64,
                'artifact_sha256':'5'*64,'generated_at':'2031-01-04T05:01:00Z'}

    def test_optional_fantasy_and_market_do_not_suppress_race(self):
        p=self.plan(model=self.model(),fantasy={'state':'failed','reason':'game identity held'})
        self.assertEqual(p['products']['race_picks']['state'],'ready')
        self.assertEqual(p['products']['fantasy']['state'],'failed')
        self.assertEqual(p['products']['market']['state'],'pending')

    def test_cutoff_phase_and_timezone_guards(self):
        self.assertEqual(self.plan(clock='2031-01-04T09:00:00Z')['generation']['state'],'failed')
        for changes in ({'forecast_deadline_utc':'2031-01-04T10:00:00Z'},
                        {'earliest_phase_utc':'2031-01-04T08:59:59Z'},
                        {'earliest_phase_utc':'2031-01-04T09:00:00'}):
            with self.subTest(changes=changes),self.assertRaises(ValueError):
                plan_event({**EVENT,**changes},capabilities=CAP,official=OFFICIAL,clock=CLOCK)

    def test_late_or_mismatched_model_cannot_become_prematch(self):
        for changes in ({'generated_at':'2031-01-04T09:00:00Z'},
                        {'generated_at':'2031-01-04T05:03:00Z'},
                        {'source_sha256':'6'*64},{'event_key':'another-event'}):
            with self.subTest(changes=changes),self.assertRaises(ValueError):
                self.plan(model={**self.model(),**changes})

    def test_first_forecast_immutable_even_when_new_official_arrives(self):
        first={'event_key':EVENT['event_key'],'generated_at':'2031-01-04T05:01:00Z',
               'cutoff_utc':EVENT['forecast_deadline_utc'],'source_sha256':'4'*64,'artifact_sha256':'5'*64}
        original=copy.deepcopy(first)
        p=self.plan(official=OFFICIAL,first_forecast=first,clock='2031-01-05T10:00:00Z')
        self.assertEqual(p['source']['basis'],'official')
        self.assertEqual(p['generation']['action'],'reuse_accepted')
        self.assertEqual(p['retained_first_forecast'],original)
        self.assertEqual(first,original)
        with self.assertRaises(ValueError):
            self.plan(first_forecast={**first,'generated_at':'2031-01-04T09:00:00Z'})

    def test_market_requires_exact_validated_output(self):
        market={'state':'ready','model_sha256':'5'*64,'receipt_sha256':'7'*64}
        self.assertEqual(self.plan(model=self.model(),market=market)['products']['market']['state'],'ready')
        with self.assertRaises(ValueError):self.plan(market=market)
        with self.assertRaises(ValueError):self.plan(model=self.model(),market={**market,'model_sha256':'6'*64})

    def test_physical_key_cannot_be_swapped_between_sex_date_or_phase(self):
        for changes in ({'sex':'L'},{'race_date':'2031-01-05'},{'final_native_id':'999'},
                        {'source_native_id':'../901'}):
            with self.subTest(changes=changes),self.assertRaises(ValueError):
                plan_event({**EVENT,**changes},capabilities=CAP,official=OFFICIAL,clock=CLOCK)

    def test_no_fantasy_adapter_does_not_claim_all_sport_support(self):
        self.assertEqual(self.plan(capabilities={**CAP,'fantasy':False})['products']['fantasy']['state'],'unsupported')

    def test_expired_fantasy_does_not_discard_valid_race_output(self):
        p=self.plan(model=self.model(),fantasy={'state':'ready','deadline_utc':'2031-01-04T05:01:30Z','receipt_sha256':'8'*64})
        self.assertEqual(p['products']['race_picks']['state'],'ready')
        self.assertEqual(p['products']['fantasy']['state'],'failed')
        self.assertIn('deadline',p['products']['fantasy']['reason'])

    def test_reused_first_forecast_preserves_independent_optional_statuses(self):
        first={'event_key':EVENT['event_key'],'generated_at':'2031-01-04T05:01:00Z',
               'cutoff_utc':EVENT['forecast_deadline_utc'],'source_sha256':'4'*64,'artifact_sha256':'5'*64}
        market={'state':'ready','model_sha256':'5'*64,'receipt_sha256':'7'*64}
        fantasy={'state':'ready','deadline_utc':'2031-01-04T06:00:00Z','receipt_sha256':'8'*64}
        p=self.plan(first_forecast=first,official=OFFICIAL,market=market,fantasy=fantasy)
        self.assertEqual(p['generation']['action'],'reuse_accepted')
        self.assertTrue(all(p['products'][x]['state']=='ready' for x in ['race_picks','fantasy','market']))
        with self.assertRaisesRegex(ValueError,'market model binding'):
            self.plan(first_forecast=first,market={**market,'model_sha256':'9'*64})
        p=self.plan(first_forecast=first,fantasy=fantasy,clock='2031-01-04T07:00:00Z')
        self.assertEqual(p['products']['race_picks']['state'],'ready')
        self.assertEqual(p['products']['fantasy']['state'],'failed')


if __name__=='__main__':unittest.main()

class SavedCandidateClockTests(unittest.TestCase):
    plan = ForecastReadinessTests.plan
    model = ForecastReadinessTests.model
    def test_timely_generated_candidate_survives_late_observation_not_new_generation(self):
        result = self.plan(model=self.model(), clock='2031-01-04T10:00:00Z',
            fantasy={'state':'ready','receipt_sha256':'8'*64,'deadline_utc':'2031-01-04T06:00:00Z'})
        self.assertEqual(result['generation']['action'],'no_generation')
        self.assertEqual(result['generation']['state'],'failed')
        self.assertEqual(result['products']['race_picks']['state'],'ready')
        self.assertEqual(result['products']['fantasy']['state'],'failed')
        self.assertNotIn('published',result['products']['race_picks'])

    def test_actual_late_generation_is_still_rejected(self):
        with self.assertRaisesRegex(ValueError,'late or future-dated'):
            self.plan(model={**self.model(),'generated_at':'2031-01-04T09:00:00Z'},clock='2031-01-04T10:00:00Z')

    def test_saved_output_cannot_certify_an_unsupported_model(self):
        with self.assertRaisesRegex(ValueError,'compatibility not certified'):
            self.plan(model=self.model(), capabilities={**CAP,'model':False},clock='2031-01-04T10:00:00Z')
