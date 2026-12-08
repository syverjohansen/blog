"""Fictional199 bundle only; no producer replay, network, models or real histories."""
from copy import deepcopy
from datetime import date
import csv
import json
from pathlib import Path
import shutil
import tempfile
import unittest

from pipelines import cross_country_provider_ledger as p
from pipelines.cross_country_weekend_consumer import materialize_weekend_runtime, WeekendConsumerError
from test_cross_country_weekend_consumer import (
    startlist_row, schedule_row, write_bundle, write_shadow_ratings, rated_row,
)

FIXTURE = Path(__file__).resolve().parent/'fixtures/xc_provider_prediction'


def evidence(root):
    shutil.copytree(FIXTURE, root/'evidence')
    f = root/'evidence'
    paths = dict(capture=f/'captured/report.json', observations=f/'captured/source-observations.csv',
                 qualification=f/'qualification.json', policy=f/'policy.json',
                 ledger=f/'ledger/provider-prediction-ledger.json', report=f/'ledger/report.json')
    return dict(**paths, pins={k:p.digest(v.read_bytes()) for k,v in paths.items()})


def write(ev, key, obj, update_pin=True):
    ev[key].write_text(json.dumps(obj, allow_nan=False)+'\n')
    if update_pin:
        ev['pins'][key]=p.digest(ev[key].read_bytes())


def changed_ledger(ev, mutate):
    obj=json.loads(ev['ledger'].read_bytes());mutate(obj);write(ev,'ledger',obj)
    report=json.loads(ev['report'].read_bytes());report['ledger_sha256']=ev['pins']['ledger'];write(ev,'report',report)


def baseline_row(source='newcomer_prior'):
    return {'rating_source':source, 'rating_as_of_date':'', 'rating_k_factor':'4.0',
            **{s:'1300.0' for s in p.STREAMS}}


class ProviderLedgerTests(unittest.TestCase):
    def test_frozen_fictional_producer_bundle_independent_oracle(self):
        with tempfile.TemporaryDirectory() as d:
            ev=evidence(Path(d).resolve());v=p.validate_provider_ledger(**ev)
            self.assertEqual(len(v['ledger']['rows']),2)
            expected=1300+4*(1-1/(1+10**((1500-1300)/400)))
            for row in v['ledger']['rows']:
                self.assertAlmostEqual(row['ratings']['Elo'],expected)
                self.assertEqual(row['ratings']['Sprint_Elo'],1300)
            self.assertEqual(v['ledger']['rows'][1]['identity']['provider'],'flgr')
            self.assertEqual(v['ledger']['rows'][1]['forecast_identity']['source_athlete_id'],'fis:cc:competitor:3')

    def test_returned_arithmetic_comparisons_counts_and_closed_fields_reject(self):
        mutations=[lambda x:x['rows'][0]['ratings'].__setitem__('Elo',1700),
                   lambda x:x['rows'][0]['previous'].__setitem__('Elo',1400),
                   lambda x:x['rows'][0].__setitem__('k_factor',True),
                   lambda x:x['rows'][0].__setitem__('place',1.0),
                   lambda x:x['comparisons'][0].__setitem__('score',0),
                   lambda x:x['comparisons'].clear(),lambda x:x['omissions'].append({}),
                   lambda x:x['rows'][0]['ratings'].__setitem__('private_extra',1),
                   lambda x:x['rows'].append(deepcopy(x['rows'][0])),
                   lambda x:x['rows'][1]['identity'].__setitem__('provider','fis')]
        for mutation in mutations:
            with self.subTest(mutation=mutation),tempfile.TemporaryDirectory() as d:
                ev=evidence(Path(d).resolve());changed_ledger(ev,mutation)
                with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)

    def test_missing_changed_raw_or_external_pin_rejects(self):
        for kind in ('missing','changed','pin','symlink','duplicate_json'):
            with self.subTest(kind=kind),tempfile.TemporaryDirectory() as d:
                root=Path(d).resolve();ev=evidence(root)
                c=json.loads(ev['capture'].read_bytes());raw=ev['capture'].parent/c['pages'][0]['file']
                if kind=='missing':raw.unlink()
                elif kind=='changed':raw.write_bytes(raw.read_bytes()+b'x')
                elif kind=='pin':ev['pins']['qualification']='0'*64
                elif kind=='symlink':
                    raw.rename(root/'original');raw.symlink_to(root/'original')
                else:
                    ev['qualification'].write_text('{"schema_version":1,"schema_version":2}')
                    ev['pins']['qualification']=p.digest(ev['qualification'].read_bytes())
                with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)

    def test_qualification_namespace_crosswalk_anchor_and_event_mutations_reject(self):
        mutations=[lambda q:q['identities'][2]['forecast_identity'].__setitem__('source_athlete_id','fis:cc:competitor:1'),
                   lambda q:q['identities'][2]['identity'].__setitem__('source_athlete_id','fis:cc:competitor:1'),
                   lambda q:q['identities'][0].__setitem__('first_a_tier_date','2026-11-23'),
                   lambda q:q['anchors'][0].__setitem__('date','2026-11-23'),
                   lambda q:q['anchors'][0]['ratings'].__setitem__('Elo',True),
                   lambda q:q['events'][0].__setitem__('category','WC'),
                   lambda q:q['events'][1].__setitem__('source_event_id','flgr:7:2'),
                   lambda q:q['events'][0].__setitem__('source_sha256','f'*64)]
        for mutation in mutations:
            with self.subTest(mutation=mutation),tempfile.TemporaryDirectory() as d:
                ev=evidence(Path(d).resolve());q=json.loads(ev['qualification'].read_bytes());mutation(q);write(ev,'qualification',q)
                with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)

    def test_forecast_date_debut_and_recorded_priority(self):
        with tempfile.TemporaryDirectory() as d:
            v=p.validate_provider_ledger(**evidence(Path(d).resolve()))
            row={'race_id':'r','canonical_athlete_id':'fis:3','fis_competitor_id':'3','race_date':'2026-12-09'}
            key=('M','r','fis:3');base={key:baseline_row()}
            out,receipt=p.apply_provider_overlay(v,{'M':[row],'L':[]},base)
            self.assertGreater(float(out[key]['Elo']),1300)
            self.assertEqual(receipt['applied'][0]['provider_identity']['provider'],'flgr')
            self.assertEqual(base[key]['Elo'],'1300.0')
            v['qualification']['identities'][2]['first_a_tier_date']='2026-12-09'
            out,_=p.apply_provider_overlay(v,{'M':[row],'L':[]},base)
            self.assertEqual(out[key]['rating_source'],'fixed_anchor_prediction_elo')
            self.assertGreater(float(out[key]['Elo']),1300)
            self.assertEqual(base[key]['Elo'],'1300.0')
            self.assertEqual(out[key]['Elo'],str(v['ledger']['rows'][1]['ratings']['Elo']))
            row['race_date']='2026-12-10'
            with self.assertRaises(p.ProviderLedgerError):p.apply_provider_overlay(v,{'M':[row],'L':[]},base)
            base[key]=baseline_row('accepted_official_elo');base[key]['Elo']='1460'
            out,_=p.apply_provider_overlay(v,{'M':[row],'L':[]},base)
            self.assertEqual(out[key],base[key])
            row['race_date']='2026-12-07'
            with self.assertRaises(p.ProviderLedgerError):p.apply_provider_overlay(v,{'M':[row],'L':[]},base)

    def test_full_existing_materializer_end_to_end_default_and_provider(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d).resolve();ev=evidence(root)
            rows=[]
            for cid,competitor in [('1','1'),('fis:3','3'),('44','44')]:
                r=startlist_row('M','101',cid,'Fictional '+cid,official=True)
                r.update(group_date='2026-12-08',race_date='2026-12-09',fis_competitor_id=competitor)
                rows.append(r)
            sched=schedule_row('M','101');sched.update(Date='12/08/2026',Race_Date='12/09/2026')
            bundle=write_bundle(root,schedule=[sched],men=rows,ladies=[])
            report=json.loads((bundle/'report.json').read_bytes());report['logical_date']='2026-12-08'
            (bundle/'report.json').write_text(json.dumps(report))
            shadow=root/'shadow';write_shadow_ratings(shadow,gender='men',rows=[rated_row(rows[0],'newcomer_prior','1300'),rated_row(rows[1],'newcomer_prior','1300'),rated_row(rows[2],'accepted_official_elo','1610')])
            kwargs=dict(bundle_dir=bundle,logical_date=date(2026,12,8),prediction_elo_root=shadow)
            default=materialize_weekend_runtime(**kwargs,output_dir=root/'default')
            self.assertNotIn('provider_prediction_overlay',default)
            result=materialize_weekend_runtime(**kwargs,provider_prediction_inputs=ev,output_dir=root/'provider')
            with (root/'provider/startlist_weekend_men.csv').open() as handle:
                runtime={r['ID']:r for r in csv.DictReader(handle)}
            self.assertGreater(float(runtime['fis:3']['Elo']),1300)
            self.assertEqual(runtime['44']['Elo'],'1610')
            self.assertEqual(result['publication'],{'status':'disabled'})
            self.assertEqual(len(result['provider_prediction_overlay']['applied']),2)
            changed_ledger(ev,lambda x:x['rows'][1]['ratings'].__setitem__('Elo',1900))
            with self.assertRaises(WeekendConsumerError):
                materialize_weekend_runtime(**kwargs,provider_prediction_inputs=ev,output_dir=root/'rejected')
            self.assertFalse((root/'rejected').exists())


class ProviderAdditionalControls(unittest.TestCase):
    def test_static_malformed_failure_and_no_model_or_producer_import(self):
        import sys
        before=set(sys.modules)
        with tempfile.TemporaryDirectory() as d:
            ev=evidence(Path(d).resolve());q=json.loads(ev['qualification'].read_bytes())
            q['events']=None;write(ev,'qualification',q)
            with self.assertRaisesRegex(p.ProviderLedgerError,'bounded list required'):
                p.validate_provider_ledger(**ev)
            q['events']=[None];write(ev,'qualification',q)
            with self.assertRaises(p.ProviderLedgerError):p.validate_provider_ledger(**ev)
        self.assertNotIn('cross_country_provider_prediction',set(sys.modules)-before)

    def test_no_baseline_unknown_subject_and_equal_date_are_not_proxy_admission(self):
        with tempfile.TemporaryDirectory() as d:
            v=p.validate_provider_ledger(**evidence(Path(d).resolve()))
            row={'race_id':'r','canonical_athlete_id':'fis:3','fis_competitor_id':'3','race_date':'2026-12-08'}
            with self.assertRaises(p.ProviderLedgerError):p.apply_provider_overlay(v,{'M':[row]},None)
            row['fis_competitor_id']='999';base={('M','r','fis:3'):baseline_row()}
            out,receipt=p.apply_provider_overlay(v,{'M':[row]},base)
            self.assertEqual(out,base);self.assertEqual(receipt['applied'],[])
            row['fis_competitor_id']='3';v['qualification']['as_of']='2026-11-23';row['race_date']='2026-11-23'
            out,receipt=p.apply_provider_overlay(v,{'M':[row]},base)
            self.assertEqual(out,base);self.assertEqual(receipt['applied'],[])

    def test_offseason_anchor_uses_previous_and_season_regression(self):
        with tempfile.TemporaryDirectory() as d:
            ev=evidence(Path(d).resolve());q=json.loads(ev['qualification'].read_bytes())
            for a in q['anchors']:
                a.update(date='2026-06-01',season=2026,event='Offseason')
            write(ev,'qualification',q)
            ledger=json.loads(ev['ledger'].read_bytes())
            for row in ledger['rows']:
                for s in p.STREAMS:
                    row['ratings'][s]=1300+4*(1-1/(1+10**(((1400*.85+1300*.15)-1300)/400))) if p.active(s,row['distance'],row['technique']) else 1300
            for c in ledger['comparisons']:c['anchor_date']='2026-06-01'
            ledger['source_sha256']['qualification']=ev['pins']['qualification'];write(ev,'ledger',ledger)
            report=json.loads(ev['report'].read_bytes());report['ledger_sha256']=ev['pins']['ledger'];report['source_sha256']=ledger['source_sha256'];write(ev,'report',report)
            v=p.validate_provider_ledger(**ev)
            self.assertAlmostEqual(v['ledger']['rows'][0]['ratings']['Elo'],1300+4*(1-1/(1+10**(85/400))))
            row={'race_id':'r','canonical_athlete_id':'fis:3','fis_competitor_id':'3','race_date':'2027-12-08'}
            out,_=p.apply_provider_overlay(v,{'M':[row]},{('M','r','fis:3'):baseline_row()})
            self.assertAlmostEqual(float(out[('M','r','fis:3')]['Elo']),1300+.85*(v['ledger']['rows'][1]['ratings']['Elo']-1300))


class ProviderCandidateOnlyTests(unittest.TestCase):
    def test_unqualified_observations_remain_omissions_and_anchor_free_no_update(self):
        with tempfile.TemporaryDirectory() as d:
            ev=evidence(Path(d).resolve());q=json.loads(ev['qualification'].read_bytes())
            anchors=[i for i in q['identities'] if i['role']=='anchor']
            q['identities']=[i for i in q['identities'] if i['role']=='pre_debut'];write(ev,'qualification',q)
            ledger=json.loads(ev['ledger'].read_bytes());ledger['comparisons']=[]
            ledger['omissions']=[dict(identity=i['identity'],source_event_id=e['source_event_id'],reason='unqualified_identity_candidate_only') for i,e in zip(anchors,q['events'],strict=True)]
            for row in ledger['rows']:
                row.update(anchor_comparisons=0,update_status='anchor_free_no_update',ratings={s:1300 for s in p.STREAMS})
            ledger['source_sha256']['qualification']=ev['pins']['qualification'];write(ev,'ledger',ledger)
            report=json.loads(ev['report'].read_bytes());report.update(ledger_sha256=ev['pins']['ledger'],omissions=2,source_sha256=ledger['source_sha256']);write(ev,'report',report)
            v=p.validate_provider_ledger(**ev)
            self.assertEqual(len(v['ledger']['omissions']),2)
            self.assertTrue(all(r['ratings']['Elo']==1300 for r in v['ledger']['rows']))


if __name__=='__main__':unittest.main()
