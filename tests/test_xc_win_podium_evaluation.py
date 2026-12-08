"""Fictional scoring controls only; never loads model, histories or real truth."""
from copy import deepcopy
import hashlib
import json
from pathlib import Path
import tempfile
import unittest
from pipelines.xc_win_podium_evaluation import digest, evaluate, evaluate_all, label, loss, main


def event(n=4, identity='fixture'):
    ids=[str(i) for i in range(n)]
    a={'backtest_id':'synthetic-study','original_forecast_id':None,'attempt_id':identity,'version_ordinal':0,
       'track':'synthetic_functional','event':{'native_id':'123','date':'2021-12-12','season':2022,
       'sex':'M','format':'interval','stage':'final','competition':'individual_WC','weekend_id':'Davos-2021-49'},
       'field_policy':{'kind':'official_entry_field','field_sha256':digest(ids)},
       'provenance':{'model_revision':'a'*40,**{key:'b'*64 for key in ('model_source_sha256','config_sha256','prefix_sha256','rating_sha256',
           'fit_receipt_sha256','prediction_sha256','truth_sha256','identity_binding_sha256','study_plan_sha256')}},
       'prefix':{'rule':'dates_strictly_before_D','max_date':'2021-12-11','rating_policy':'D_prefix_rebuilt','rating_method':'legacy_batch_K_on_D_prefix',
            'feature_scope':'prefix_only','fit_scope':'prefix_only','parameter_policy':'fixed_entire_study'},
       'probability_unit':'fraction','positive_set_complete':{'win':True,'podium':True},'truth_quality':'accepted_provisional',
       'forecasts':[{'id':key,'win':1 if i==0 else 0,'podium':1 if i<3 else 0} for i,key in enumerate(ids)],
       'outcomes':[{'id':key,'source_event_id':'123','source_stage':'final','status':'CLASSIFIED','place':i+1,
                    'final_negative_binding_sha256':None} for i,key in enumerate(ids)]}
    return a


class WinPodiumTests(unittest.TestCase):
    def test_native_event_identity_cannot_change_by_date_or_cohort(self):
        for key,value in [('date','20211212'),('date','2021-12-13'),('sex','L'),('format','mass_start'),('stage','unknown'),('weekend_id','other-weekend')]:
            with self.subTest(key=key,value=value):
                first=event(identity='first');other=event(identity='other')
                other['event'][key]=value
                result=evaluate_all([first,other])
                self.assertEqual(result['attempts'][0]['status'],'completed')
                self.assertEqual(result['attempts'][1]['status'],'failed')
        same=event(identity='same-version')
        self.assertEqual(evaluate_all([event(),same])['attempts'][1]['status'],'failed')
        later=event(identity='later');later['version_ordinal']=1
        self.assertEqual(evaluate_all([event(),later])['attempts'][1]['status'],'completed')

    def test_known_oracle_and_uniform_original_N(self):
        r=evaluate(event())
        self.assertTrue(r['results']['win']['primary_full_entry_eligible'])
        for target in ('win','podium'):
            self.assertEqual(r['results'][target]['diagnostic']['brier'],0)
            self.assertEqual(r['results'][target]['diagnostic']['log_loss'],0)
            self.assertEqual(r['results'][target]['actual_positive_mean_probability'],1)
        self.assertAlmostEqual(r['results']['win']['uniform_original_N']['brier'],.1875)
        self.assertAlmostEqual(r['results']['podium']['uniform_original_N']['brier'],.1875)

    def test_missing_truth_never_zero_and_original_denominator(self):
        a=event();a['outcomes'].pop();r=evaluate(a)['results']['win']
        self.assertEqual(r['coverage']['unknown_or_unpredicted'],1)
        self.assertEqual(r['coverage']['original_N'],4)
        self.assertEqual(r['coverage']['paired_known'],3)
        self.assertFalse(r['primary_full_entry_eligible'])
        self.assertAlmostEqual(r['uniform_original_N']['brier'],mean_loss([(.25,1),(.25,0),(.25,0)]))

    def test_ties_and_omitted_positive_are_explicit_diagnostics(self):
        a=event();a['outcomes'][1]['place']=1
        result=evaluate(a)
        self.assertIn('ties_or_incomplete_positive_set',result['results']['win']['primary_exclusions'])
        self.assertFalse(result['results']['podium']['primary_full_entry_eligible'])
        self.assertIsNone(result['results']['win']['actual_positive_mean_probability'])
        a=event();a['outcomes'][0]['id']='omitted-winner'
        r=evaluate(a)['results']['win']
        self.assertEqual(r['coverage']['omitted_positives'],1)
        self.assertIsNone(r['actual_positive_probabilities'][0]['probability'])
        self.assertFalse(r['primary_full_entry_eligible'])
        a=event(5);a['outcomes'][3]['place']=3
        r=evaluate(a)['results']['podium'];self.assertEqual(r['coverage']['truth_positive_count'],4)
        self.assertIn('ties_or_incomplete_positive_set',r['primary_exclusions'])

    def test_stage_bound_terminal_negatives_and_qualification_separation(self):
        for status in ('DNF','DNQ','DNS','DSQ'):
            a=event();a['outcomes'][3].update(status=status,place=None)
            self.assertEqual(evaluate(a)['results']['win']['coverage']['paired_known'],4)
        a=event();row=a['outcomes'][3];row.update(status='DNQ',place=None,source_stage='qualification',source_event_id='122')
        self.assertEqual(evaluate(a)['results']['podium']['coverage']['unknown_or_unpredicted'],1)
        row['final_negative_binding_sha256']='c'*64
        self.assertEqual(evaluate(a)['results']['podium']['coverage']['unknown_or_unpredicted'],0)
        a=event();a['outcomes'][0]['source_event_id']='124'
        self.assertEqual(evaluate_all([a])['attempts'][0]['status'],'failed')
        a=event();a['event']['stage']='qualification'
        r=evaluate(a);self.assertIsNone(r['results']['win']['diagnostic'])

    def test_equal_event_weighting_not_large_field_pooling(self):
        small=event(3,'small');large=event(300,'large')
        large['event']['native_id']='124'
        for row in large['outcomes']:row['source_event_id']='124'
        small['forecasts'][0]['win']=0
        large['forecasts'][0]['win']=0
        r=evaluate_all([small,large])
        summary=next(x for x in r['summaries'] if x['target']=='win' and x['role']=='primary_full_entry')
        self.assertAlmostEqual(summary['entrant_mean_then_equal_event_brier'],(.3333333333333333+1/300)/2)
        self.assertNotAlmostEqual(summary['entrant_mean_then_equal_event_brier'],2/303)
        self.assertEqual(summary['events'],2)
        self.assertEqual(summary['log_loss_state'],'positive_infinity');self.assertIsNone(summary['log_loss'])

    def test_zero_aware_log_fixed_bins_and_favorite_bias(self):
        self.assertEqual(loss(0,0),(0,0.0,False));self.assertEqual(loss(1,1),(0,-0.0,False))
        self.assertEqual(loss(0,1),(1,None,True))
        a=event();a['forecasts'][0]['win']=.8
        r=evaluate_all([a]);s=next(x for x in r['summaries'] if x['target']=='win' and x['role']=='primary_full_entry')
        self.assertAlmostEqual(s['favorite_overconfidence'],-.2)
        self.assertEqual(s['favorite_observed_frequency'],1)
        self.assertEqual(len(s['calibration']),10)
        self.assertEqual(sum(b['n'] for b in s['calibration']),4)
        self.assertAlmostEqual(sum(b['event_weight'] for b in s['calibration']),1)
        a['forecasts'][1]['win']=.8
        self.assertEqual(evaluate(a)['results']['win']['favorite']['id'],'0')
        self.assertEqual(evaluate(a)['results']['win']['favorite']['tied_win_favorites'],2)

    def test_prefix_leakage_and_nonrecomputed_ratings_rejected(self):
        for key,value in [('max_date','2021-12-12'),('rating_policy','today_full_history'),
                          ('feature_scope','full_history'),('fit_scope','full_history'),('parameter_policy','tuned_on_test')]:
            a=event();a['prefix'][key]=value
            r=evaluate_all([a]);self.assertEqual(r['attempts'][0]['status'],'failed');self.assertEqual(r['summaries'],[])
        for value in (None,True,[],float('nan')):
            a=event();a['forecasts'][0]['win']=value
            if value is None:self.assertFalse(evaluate(a)['results']['win']['primary_full_entry_eligible'])
            else:self.assertEqual(evaluate_all([a])['attempts'][0]['status'],'failed')

    def test_conditional_scope_tracks_and_all_attempts_preserved(self):
        original=event(identity='original');original.update(track='original_forecast_auxiliary',original_forecast_id='original-forecast')
        backtest=event(identity='backtest');backtest['track']='current_model_reconstructed'
        conditional=event(identity='conditional');conditional['field_policy']['kind']='finisher_conditional'
        conditional['event']['native_id']='124'
        for row in conditional['outcomes']:row['source_event_id']='124'
        later=event(identity='later');later['version_ordinal']=1
        failed=event(identity='failed');failed['outcomes'].append(deepcopy(failed['outcomes'][0]))
        reports=evaluate_all([original,backtest,conditional,later,failed])
        self.assertEqual(len(reports['attempts']),5)
        self.assertEqual(reports['attempts'][-1]['status'],'failed')
        self.assertEqual({x['track'] for x in reports['summaries']},{'original_forecast_auxiliary','current_model_reconstructed','synthetic_functional'})
        self.assertFalse(reports['attempts'][2]['results']['win']['primary_full_entry_eligible'])
        self.assertIsNotNone(reports['attempts'][2]['results']['win']['diagnostic'])
        self.assertIn('later_version_diagnostic_only',reports['attempts'][3]['results']['win']['primary_exclusions'])
        self.assertFalse(reports['adoption_eligible'])

    def test_root_frozen_conditional_interval_accepts_provisional_classified_stage(self):
        a=event();a['field_policy']['kind']='finisher_conditional';a['event']['stage']='unknown'
        for row in a['outcomes']:row['source_stage']='unknown'
        r=evaluate(a)
        self.assertEqual(r['results']['win']['diagnostic']['brier'],0)
        self.assertFalse(r['results']['win']['primary_full_entry_eligible'])
        self.assertEqual(r['truth_quality'],'accepted_provisional')
        a['outcomes'][3].update(status='DNF',place=None)
        self.assertEqual(evaluate(a)['results']['podium']['coverage']['unknown_or_unpredicted'],1)
        a['event']['format']='sprint'
        self.assertIsNone(evaluate(a)['results']['win']['diagnostic'])

    def test_team_relay_and_small_field_never_pooled_or_renormalized(self):
        for scope in ('team','relay','championship','tour'):
            a=event();a['event']['competition']=scope
            r=evaluate_all([a]);self.assertEqual(r['summaries'],[])
            self.assertIsNone(r['attempts'][0]['results']['win']['diagnostic'])
        a=event(2);r=evaluate(a)['results']['podium']
        self.assertIsNone(r['uniform_original_N']);self.assertFalse(r['primary_full_entry_eligible'])
        a=event()
        for row in a['forecasts']:row['win']=.5
        self.assertAlmostEqual(evaluate(a)['results']['win']['diagnostic']['brier'],.25)
        self.assertEqual(sum(row['win'] for row in a['forecasts']),2)  # no sum-to-one renormalization

    def test_fixed_study_settings_and_first_version_not_best_attempt(self):
        first=event(identity='first');later=event(identity='later');later['version_ordinal']=1
        later['forecasts'][0]['win']=0
        duplicate=event(identity='duplicate')
        changed=event(identity='changed');changed['event']['native_id']='125'
        for row in changed['outcomes']:row['source_event_id']='125'
        changed['provenance']['config_sha256']='c'*64
        report=evaluate_all([first,later,duplicate,changed])
        self.assertEqual([a['status'] for a in report['attempts']],['completed','completed','failed','failed'])
        primary=[s for s in report['summaries'] if s['role']=='primary_full_entry']
        self.assertTrue(all(s['events']==1 and s['entrant_mean_then_equal_event_brier']==0 for s in primary))

    def test_percent_units_native_identity_field_hash_and_cli_pin(self):
        a=event();a['probability_unit']='percent'
        for r in a['forecasts']:
            r['win']*=100;r['podium']*=100
        self.assertEqual(evaluate(a)['results']['win']['diagnostic']['brier'],0)
        b=event();b['forecasts'].reverse()
        self.assertEqual(evaluate_all([b])['attempts'][0]['status'],'failed')
        with tempfile.TemporaryDirectory() as directory:
            p=Path(directory)/'input.json';out=Path(directory)/'output.json'
            p.write_text(json.dumps([a]));pin=hashlib.sha256(p.read_bytes()).hexdigest()
            self.assertEqual(main(['--input',str(p),'--sha256',pin,'--output',str(out)]),0)
            with self.assertRaises(FileExistsError):main(['--input',str(p),'--sha256',pin,'--output',str(out)])
            with self.assertRaises(ValueError):main(['--input',str(p),'--sha256','0'*64,'--output',str(out)])


def mean_loss(rows):return sum((p-y)**2 for p,y in rows)/len(rows)

if __name__=='__main__':unittest.main()
