"""Pure counts plus bounded supplied-state production-quota/evaluation controls."""
import copy
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from internal.xc_athlete_model_lab.example import fixture, run
from pipelines.model_lab import digest, LabError
from pipelines.xc_attended_weekend_candidate import estimate
from pipelines import xc_athlete_model_lab as lab
from pipelines.xc_existing_quota_bridge import normalize

HAS_R=bool(shutil.which('Rscript'))

class AthleteModelLab(unittest.TestCase):
    def core(self,**changes):
        args=dict(baseline_raw_q=.3,selection_positive=True,fixed_event_value=None,target_type='Sprint_F',
          target_meeting_id='target',target_meeting_start='2026-12-04',logical_date='2026-12-04',cutoff_date='2026-12-04',meetings=[])
        args.update(changes);return estimate(**args)

    def test_no_support_no_list_and_stronger_masks_preserve_baseline_semantics(self):
        self.assertEqual(self.core()['raw_q'],.3)
        self.assertIn('no_support',self.core()['method'])
        self.assertEqual(self.core(selection_positive=False)['method'],'unchanged_legacy_fallback')
        for fixed in (0,1):
            x=self.core(fixed_event_value=fixed)
            self.assertEqual(x['raw_q'],fixed);self.assertTrue(x['confirmed'])

    def test_unknown_offers_and_current_meeting_are_not_negative_attendance(self):
        row=dict(meeting_id='m',first_date='2026-01-01',completed_date='2026-01-02',
          offered_types=['Sprint_F'],offered_types_complete=True,started_any=True,target_started=None)
        x=self.core(meetings=[row]);self.assertEqual(x['denominator'],0);self.assertEqual(x['unknown_meetings'],1)
        row['target_started']=True;row['offered_types_complete']=False
        self.assertEqual(self.core(meetings=[row])['denominator'],0)
        row['offered_types_complete']=True;row['meeting_id']='target'
        self.assertEqual(self.core(meetings=[row])['denominator'],0)
        row['meeting_id']='prior';row['completed_date']='2026-12-04'
        self.assertEqual(self.core(meetings=[row])['denominator'],0)

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_empirical_counts_parent_dedup_fixed_mu_and_exact_current_quota(self):
        data=fixture();x=lab.forecast(data,digest(data));a=x['rows'][0]
        self.assertEqual((a['candidate']['numerator'],a['candidate']['denominator']),(1,2))
        self.assertEqual(a['candidate']['unknown_meetings'],1)
        self.assertEqual(a['candidate']['excluded_registry_meetings'],1)
        self.assertEqual(a['q_raw_B1'],.5);self.assertFalse(a['source_confirmed'])
        self.assertEqual(x['rows'][1]['q_raw_A0'],x['rows'][1]['q_raw_B1'])
        self.assertEqual(x['rows'][2]['q_postquota_B1'],1)
        self.assertEqual(x['rows'][3]['q_postquota_B1'],0)
        for row in x['rows']:
            self.assertEqual(row['model_receipt_A0'],row['model_receipt_B1'])
            self.assertEqual(row['points_B1'],row['conditional_mu']*row['q_postquota_B1'])
        expected=normalize([{'q':[.3,.4,1,0],'personal_quota':[0,0,0,0],
                            'shared_event_quota':2,'max_nation_starters':4}],data['production_source_sha256'])
        self.assertEqual([r['q_postquota_A0'] for r in x['rows']],expected['groups'][0])
        self.assertTrue(all(abs(audit['sum_q']-2)<1e-12 for audit in x['quota_audit']))

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_estimated_one_is_not_confirmation_and_quota_excess_is_audited(self):
        data=fixture()
        for r in data['athlete_competition_records']:
            if r['meeting_id']=='m2' and r['type']=='Sprint_F':r.update(started_tristate=True,status='DNF',negative_or_completeness_evidence=None)
        data['target_rows'][1]['baseline_raw_q']=1
        x=lab.forecast(data,digest(data))
        self.assertEqual(x['rows'][0]['q_raw_B1'],1);self.assertFalse(x['rows'][0]['source_confirmed'])
        self.assertTrue(x['quota_audit'][1]['quota_excess'])
        self.assertEqual(x['quota_audit'][1]['estimated_raw_ones'],2)
        data['target_rows'][3]['event_known_mask']['official']=1
        data['target_rows'][3]['official_precedence']=True
        y=lab.forecast(data,digest(data));self.assertEqual(y['rows'][3]['q_raw_B1'],1)

    def test_registry_status_asof_namespace_and_repeated_target_controls(self):
        data=fixture()
        broken=copy.deepcopy(data);broken['athlete_competition_records'][0]['available_at_or_unknown']='2026-12-05T00:00:00Z'
        with self.assertRaises(ValueError):lab.validate_input(broken)
        broken=copy.deepcopy(data);broken['athlete_competition_records'][0].update(status='DSQ',started_tristate=None)
        _,meetings,records,_,_=lab.validate_input(broken)
        observations=lab.observations(broken['target_rows'][0],meetings,records)
        self.assertIsNotNone(observations)
        broken=copy.deepcopy(data);extra=copy.deepcopy(broken['target_rows'][0]);extra['event_id']='9002';broken['target_rows'].append(extra)
        with self.assertRaisesRegex(ValueError,'UNSUPPORTED_ALLOCATION'):lab.validate_input(broken)
        broken=copy.deepcopy(data);broken['target_rows'][0]['native']['namespace']='FIS:AL'
        with self.assertRaises(ValueError):lab.validate_input(broken)
        broken=copy.deepcopy(data);broken['registry_sha256']='0'*64
        with self.assertRaises(ValueError):lab.validate_input(broken)

    def test_failed_pinned_input_retains_blocked_attempt_without_green_forecast(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d);source=root/'input.json';source.write_text('{}');output=root/'blocked.json'
            result=subprocess.run([sys.executable,'-m','pipelines.xc_athlete_model_lab','forecast',
                '--input',str(source),'--sha256','0'*64,'--output',str(output)],text=True,capture_output=True,timeout=15)
            self.assertEqual(result.returncode,2)
            self.assertEqual(json.loads(output.read_text())['phase'],'blocked_attempt')

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_frozen_forecast_then_separate_truth_metrics_and_missing_coverage(self):
        with tempfile.TemporaryDirectory() as d:
            out=Path(d)/'example';run(out)
            frozen=json.loads((out/'frozen-forecast.json').read_text());truth=json.loads((out/'truth.json').read_text())
            report=json.loads((out/'metrics.json').read_text())
            self.assertEqual(report['weekend_count'],1);self.assertEqual(report['fits'],0);self.assertEqual(report['draws'],0)
            self.assertEqual(report['unknown_result_rows'],0)
            truth['rows']=truth['rows'][1:];missing=lab.evaluate(frozen,truth)
            self.assertEqual(missing['unknown_result_rows'],1)
            self.assertEqual(missing['event_macro_components'][0]['metrics']['point_AE']['paired_rows'],3)
            bad=copy.deepcopy(frozen);bad['rows'][0]['points_B1']+=1;truth['forecast_sha256']=digest(bad)
            with self.assertRaisesRegex(ValueError,'product mismatch'):lab.evaluate(bad,truth)

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_complete_national_event_vector_cannot_be_split_or_duplicated(self):
        original=fixture()
        vector=original['quota_vectors'][0]
        for split in (True,False):
            data=copy.deepcopy(original);first=copy.deepcopy(vector);second=copy.deepcopy(vector)
            if split:first['members']=vector['members'][:2];second['members']=vector['members'][2:]
            else:second['shared_event_quota']=1
            data['quota_vectors']=[first,second]
            with self.subTest(split=split),self.assertRaisesRegex(ValueError,'incomplete|duplicate'):
                lab.forecast(data,digest(data))
        valid=lab.forecast(original,digest(original))
        self.assertTrue(all(abs(a['sum_q']-2)<1e-12 for a in valid['quota_audit']))

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_every_effective_mask_requires_valid_precutoff_source_even_unknown_scope(self):
        for bad in ('missing_hash','future','unknown_time'):
            data=fixture();target=data['target_rows'][1]
            target['event_known_mask']['official']=1;target['official_precedence']=True
            target['selection_source_sha256']=None if bad=='missing_hash' else 'c'*64
            target['selection_available_at']=None if bad=='unknown_time' else ('2026-12-05T00:00:00Z' if bad=='future' else '2026-12-03T00:00:00Z')
            with self.subTest(bad=bad),self.assertRaises(ValueError):lab.forecast(data,digest(data))
        data=fixture();target=data['target_rows'][1]
        target['event_known_mask']['official']=1;target['official_precedence']=True
        target['selection_source_sha256']='c'*64;target['selection_available_at']='2026-12-03T00:00:00Z'
        x=lab.forecast(data,digest(data))
        self.assertEqual(target['national_selection_scope'],'unknown')
        self.assertTrue(x['rows'][1]['source_confirmed']);self.assertEqual(x['rows'][1]['q_raw_B1'],1)

    @unittest.skipUnless(HAS_R,'optional production R quota bridge')
    def test_selected_unallocated_and_fixed_mask_tracks_match_hand_arithmetic(self):
        data=fixture();frozen=lab.forecast(data,digest(data))
        truth={'forecast_sha256':digest(frozen),'source_sha256':'b'*64,'observed_at':'2026-12-04T12:00:00Z','rows':[]}
        for i,target in enumerate(data['target_rows']):
            truth['rows'].append({'canonical_id_string':target['canonical_id_string'],'sex':'L','event_id':'9001',
                'native':target['native'],'status':'CLASSIFIED' if i<3 else 'DNS','started':i<3,'place':i+1 if i<3 else None})
        report=lab.evaluate(frozen,truth);tracks=report['metric_tracks']
        selected=tracks['positive_selected_unallocated'];masks=tracks['known_event_masks']
        self.assertEqual(selected['rows'],1);self.assertEqual(masks['rows'],2)
        for arm in ('A0','B1'):
            q=frozen['rows'][0]['q_postquota_'+arm];pred=q*60
            metrics=selected['event_macro_components'][0]['metrics']
            self.assertAlmostEqual(metrics['point_AE'][arm],100-pred)
            self.assertAlmostEqual(metrics['point_SE'][arm],(100-pred)**2)
            self.assertAlmostEqual(metrics['point_bias'][arm],pred-100)
            self.assertAlmostEqual(metrics['q_Brier'][arm],(q-1)**2)
            self.assertAlmostEqual(selected['start_calibration'][arm]['expected_starts_all_rows'],q)
            self.assertEqual(selected['start_calibration'][arm]['observed_starts_known_rows'],1)
            known=masks['event_macro_components'][0]['metrics']
            self.assertAlmostEqual(known['point_AE'][arm],10)
            self.assertAlmostEqual(known['point_SE'][arm],200)
            self.assertAlmostEqual(known['point_bias'][arm],-10)
            self.assertEqual(known['q_Brier'][arm],0)
        self.assertTrue(masks['source_mask_compliance'])
        self.assertAlmostEqual(selected['weekend_event_macro_paired_delta']['point_AE']['B1_minus_A0'],
            selected['event_macro_components'][0]['metrics']['point_AE']['B1']-selected['event_macro_components'][0]['metrics']['point_AE']['A0'])
        truth['rows']=truth['rows'][1:];missing=lab.evaluate(frozen,truth)['metric_tracks']['positive_selected_unallocated']
        self.assertEqual(missing['unknown_start_rows'],1);self.assertEqual(missing['known_point_rows'],0)
        self.assertIsNone(missing['event_macro_components'][0]['metrics']['point_AE']['A0'])
        self.assertIsNone(missing['weekend_event_macro_paired_delta']['point_AE']['B1_minus_A0'])
        self.assertEqual(missing['start_calibration']['B1']['known_rows'],0)

if __name__=='__main__':unittest.main()
