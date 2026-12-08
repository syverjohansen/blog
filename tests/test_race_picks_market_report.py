"""Tiny synthetic paired fields; no real prices, athletes, model calls or network."""
import copy
import json
from pathlib import Path
import tempfile
import subprocess
import sys
import unittest
from pipelines import race_picks_market_report as m


def fixture():
    key='FIS:CC:synthetic-1'
    rows=lambda values:[{'athlete_key':f'synthetic:{i}', 'probability':p} for i,p in enumerate(values)]
    event={'event_key':key,'sport':'cross-country','sex':'L','date':'2026-12-01','target':'win','stage':'race_final','entity_kind':'athlete',
           'binding':{'status':'verified','receipt_sha256':'a'*64},
           'timing':{'start_at':'2026-12-01T12:00:00Z','start_verified':True,'cutoff_at':'2026-12-01T10:00:00Z'},
           'model':{'event_key':key,'status':'original_archive','availability':'verified_pre_race','availability_authority':'retained_snapshot','original_revision':'f'*40,'generation_at':None,'published_at':'2026-12-01T09:00:00Z','snapshot_sha256':'b'*64,'probability_unit':'probability_0_1','field_count':2,'rows':rows([.8,.2])},
           'market':{'event_key':key,'status':'available','availability':'verified_pre_race','availability_authority':'retained_snapshot','captured_at':'2026-12-01T09:40:00Z','confirmation_at':None,'quoted_at':'2026-12-01T09:30:00Z','source_cutoff_at':'2026-12-01T10:00:00Z','snapshot_sha256':'c'*64,'provider_event_id':'synthetic-event','provider_market_id':'synthetic-market','bookmaker':'synthetic-book','normalization':'proportional_implied_winner','settlement':'standard_no_dead_heat','field_complete':True,'rows':rows([.6,.4])},
           'outcome':{'event_key':key,'status':'complete','source_sha256':'d'*64,'settlement':'standard_no_dead_heat','rows':[{'athlete_key':'synthetic:0','hit':1,'status':'finished'},{'athlete_key':'synthetic:1','hit':0,'status':'dnf'}]}}
    return {'schema_id':m.SCHEMA,'data_status':'synthetic_fixture','season':'2026/27','period':{'start':'2026-11-01','end':'2026-12-06'},'approval_receipt_sha256':None,'book_policy':{'method':'predeclared_single_book','bookmaker':'synthetic-book','receipt_sha256':'a'*64},'events':[event]}


class MarketReportTests(unittest.TestCase):
    def test_binary_brier_arithmetic_and_delta(self):
        report=m.evaluate(fixture());c=report['cohorts'][0]
        self.assertAlmostEqual(.04,c['model_brier']);self.assertAlmostEqual(.16,c['market_brier']);self.assertAlmostEqual(-.12,c['model_minus_market_brier'])
        self.assertFalse(report['metric']['accuracy_percentage'])
        self.assertEqual([{'bookmaker':'synthetic-book','n_events':1}],c['market_policy']['selected_books'])
        self.assertEqual('draft',report['publication_status'])

    def test_equal_race_not_equal_entry_weight(self):
        d=fixture();event=copy.deepcopy(d['events'][0]);event['event_key']='FIS:CC:synthetic-2'
        for obj in ('model','market','outcome'):event[obj]['event_key']=event['event_key']
        event['model']['rows']=[{'athlete_key':f'synthetic:{i}','probability':.25} for i in range(4)];event['model']['field_count']=4
        event['market']['rows']=copy.deepcopy(event['model']['rows'])
        event['outcome']['rows']=[{'athlete_key':f'synthetic:{i}','hit':int(i==0),'status':'finished'} for i in range(4)]
        d['events'].append(event);c=m.evaluate(d)['cohorts'][0]
        self.assertAlmostEqual((.04+.1875)/2,c['model_brier'])
        self.assertAlmostEqual(1,sum(b['race_weight'] for b in c['calibration']['model']))
        self.assertEqual(6,c['n_paired_entries'])

    def test_missing_not_zero_and_no_join_renormalization(self):
        d=fixture();d['events'][0]['model']['rows'][1]['probability']=None
        r=m.evaluate(d);self.assertEqual([],r['cohorts']);self.assertIn('forecast_field_incomplete_or_mismatched',r['exclusions'])
        self.assertEqual(1,r['coverage']['cross-country/L/win']['unpaired_or_unknown_official_entries'])
        d['events'][0]['model']['rows'][0]['probability']=None
        r=m.evaluate(d);self.assertEqual([],r['cohorts']);self.assertIn('winner_not_covered_exactly_once',r['exclusions'])

    def test_incomplete_or_mismatched_fields_never_score(self):
        for change in ('missing_model', 'extra_official', 'extra_model', 'extra_market', 'unknown_market_probability'):
            with self.subTest(change=change):
                d=fixture(); e=d['events'][0]
                if change=='missing_model': e['model']['rows'].pop(); e['model']['field_count']=1
                elif change=='extra_official': e['outcome']['rows'].append({'athlete_key':'synthetic:2','hit':0,'status':'finished'})
                elif change=='extra_model': e['model']['rows'].append({'athlete_key':'synthetic:2','probability':0}); e['model']['field_count']=3
                elif change=='extra_market': e['market']['rows'].append({'athlete_key':'synthetic:2','probability':0})
                else: e['market']['field_complete']=False; e['market']['rows'][1]['probability']=None
                original=copy.deepcopy(d)
                r=m.evaluate(d); self.assertEqual([],r['cohorts']); self.assertEqual('unavailable',r['event_diagnostics'][0]['track'])
                self.assertEqual(original,d)

    def test_visible_timestamp_contradictions_reject(self):
        for change in ('generation_after_publication','generation_after_cutoff','quote_after_capture'):
            with self.subTest(change=change):
                d=fixture(); e=d['events'][0]
                if change=='generation_after_publication': e['model']['generation_at']='2026-12-01T13:00:00Z'
                elif change=='generation_after_cutoff': e['model'].update(generation_at='2026-12-01T11:00:00Z',published_at='2026-12-01T11:30:00Z')
                else: e['market']['captured_at']='2026-12-01T08:00:00Z'
                with self.assertRaises(ValueError): m.evaluate(d)
        d=fixture(); e=d['events'][0]; e['model']['generation_at']='2026-12-01T08:30:00Z'
        e['market'].update(availability_authority='provider_historical_snapshot',captured_at='2026-12-02T08:00:00Z')
        self.assertEqual('paired_pre_race',m.evaluate(d)['cohorts'][0]['track'])

    def test_season_metadata_is_bounded_scalar_before_export(self):
        for value in ({'raw_provider_table':[{'athlete_key':'synthetic:private','decimal_odds':2.5}]}, [], 2027, None, 'x'*100, '2026/27\n'):
            with self.subTest(value=value):
                d=fixture(); d['season']=value
                with self.assertRaises(ValueError): m.evaluate(d)
        encoded=json.dumps(m.evaluate(fixture()))
        for token in ('raw_provider_table','decimal_odds','athlete_key'): self.assertNotIn(token,encoded)

    def test_late_reconstructed_unknown_are_development_only(self):
        for change in ('late','reconstructed','unknown_start','unapproved','unknown_market','missing_timestamps','git_proxy','late_capture'):
            with self.subTest(change=change):
                d=fixture();e=d['events'][0]
                if change=='late':e['model']['published_at']='2026-12-01T13:00:00Z'
                elif change=='reconstructed':e['model']['status']='reconstructed'
                elif change=='unknown_start':e['timing']['start_verified']=False
                elif change=='unknown_market':e['market']['availability']='unknown'
                elif change=='missing_timestamps':e['market']['quoted_at']=None;e['timing']['cutoff_at']=None
                elif change=='git_proxy':e['model']['availability_authority']='publication_proxy'
                elif change=='late_capture':e['market']['captured_at']='2026-12-02T00:00:00Z'
                else:d['data_status']='unapproved'
                self.assertEqual('development',m.evaluate(d)['cohorts'][0]['track'])

    def test_top_n_missing_market_identity_and_settlement_are_unavailable(self):
        for change in ('top3','top10','identity','dead_heat','incomplete','missing','unknown_outcome','null_outcome','two_winners','qualification','wrong_book','team'):
            with self.subTest(change=change):
                d=fixture();e=d['events'][0]
                if change in ('top3','top10'):e['target']=change
                elif change=='identity':e['binding']['status']='unknown'
                elif change=='dead_heat':e['market']['settlement']='unsupported'
                elif change=='incomplete':e['market']['field_complete']=False
                elif change=='unknown_outcome':e['outcome']['status']='unknown'
                elif change=='null_outcome':e['outcome']['rows'][1]['hit']=None;e['outcome']['rows'][1]['status']='unknown'
                elif change=='two_winners':e['outcome']['rows'][1]['hit']=1
                elif change=='qualification':e['stage']='qualification'
                elif change=='team':e['entity_kind']='team'
                elif change=='wrong_book':e['market']['bookmaker']='another-book'
                else:e['market']['status']='missing'
                r=m.evaluate(d);self.assertEqual([],r['cohorts']);self.assertEqual('unavailable',r['event_diagnostics'][0]['track'])

    def test_cross_event_duplicates_bad_probabilities_and_units_fail(self):
        for change in ('event','duplicate_event','duplicate_person','nan','points','sum','unknown_status'):
            with self.subTest(change=change):
                d=fixture();e=d['events'][0]
                if change=='event':e['market']['event_key']='IBU:other'
                elif change=='duplicate_event':d['events'].append(copy.deepcopy(e))
                elif change=='duplicate_person':e['model']['rows'][1]['athlete_key']='synthetic:0'
                elif change=='nan':e['model']['rows'][0]['probability']=float('nan')
                elif change=='points':e['model']['probability_unit']='expected_points'
                elif change=='sum':e['market']['rows'][0]['probability']=.8
                else:e['outcome']['rows'][0]['status']='unknown'
                with self.assertRaises(ValueError):m.evaluate(d)

    def test_raw_quote_fields_reject_and_public_output_has_no_rows(self):
        d=fixture();d['events'][0]['market']['decimal_odds']=[2,3]
        with self.assertRaises(ValueError):m.evaluate(d)
        report=m.evaluate(fixture());encoded=json.dumps(report)
        for token in ('synthetic:','synthetic-bookmaker-raw' ,'athlete_key','decimal_odds','published_at'):self.assertNotIn(token,encoded)
        post,figures=m.render(report)
        self.assertIn('draft: true',post);self.assertIn(m.CREDIT,post);self.assertNotIn('nofollow',post);self.assertNotIn('sponsored',post)
        self.assertTrue(figures);self.assertIn('Observed frequency',next(iter(figures.values())))

    def test_percent_adapter_only_probability_headers(self):
        self.assertEqual(.25,m.archived_probability('Win',25));self.assertEqual(.7,m.archived_probability('Podium',70));self.assertIsNone(m.archived_probability('Top-10',None))
        for header,value in (('Points',100),('mean',80),('Final',30),('Semifinal',50),('Quarterfinal',80),('Win',101),('Win',float('inf'))):
            with self.assertRaises(ValueError):m.archived_probability(header,value)

    def test_real_headline_needs_approval_receipt(self):
        d=fixture();d['data_status']='approved_paired_data'
        with self.assertRaises(ValueError):m.evaluate(d)
        d['approval_receipt_sha256']='e'*64;self.assertEqual('paired_pre_race',m.evaluate(d)['cohorts'][0]['track'])

    def test_empty_inventory_remains_explicit_no_figures(self):
        d=fixture();d['data_status']='unapproved';d['events']=[]
        report=m.evaluate(d);post,figures=m.render(report)
        self.assertEqual([],report['cohorts']);self.assertEqual({},figures);self.assertIn('Real performance claims require reviewed paired inputs',post)

    def test_cli_exports_only_derived_draft_files(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);source=root/'private.json';source.write_text(json.dumps(fixture()))
            out=root/'derived'
            subprocess.run([sys.executable,'-m','pipelines.race_picks_market_report','--private-input',str(source),'--output-dir',str(out)],check=True,capture_output=True)
            self.assertEqual({'report.json','index.md','calibration-0.svg'},{p.name for p in out.iterdir()})
            self.assertEqual('synthetic_fixture',json.loads((out/'report.json').read_text())['data_status'])
            self.assertIn('draft: true',(out/'index.md').read_text())
            self.assertEqual(fixture(),json.loads(source.read_text()))

    def test_blog_scaffold_draft_followed_credit_no_results(self):
        path=Path(__file__).resolve().parents[1]/'content/post/methods/race-picks-market-comparison.md'
        text=path.read_text();self.assertIn('draft: true',text);self.assertIn(m.CREDIT,text)
        self.assertNotIn('nofollow',text);self.assertNotIn('sponsored',text)
        self.assertIn('There are no approved paired season-to-date results to report yet',text)
