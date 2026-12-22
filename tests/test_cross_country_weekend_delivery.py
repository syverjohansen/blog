"""Supplied model-boundary fixtures; no acquisition, GAM, simulation or publish."""
import copy
import csv
import json
import shutil
import subprocess
import tempfile
import unittest
from datetime import date
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

from openpyxl import Workbook
from pipelines import cross_country_weekend_delivery as delivery
from pipelines import cross_country_weekend_race_export as export
from pipelines.cross_country_weekend_shadow import EXPECTED_HEADERS, FANTASY_EXPECTED_HEADERS, SHADOW_SCHEMA
from pipelines.cross_country_weekend_consumer import RUNTIME_SCHEMA
from pipelines.race_picks_aggregation import build_combined_post

REPO = Path(__file__).resolve().parents[1]
DAY = '2031-01-04'  # A fictional future weekend, never the retained Davos authority.


@unittest.skipUnless(shutil.which('Rscript'), 'actual typed R preflight needs R; dedicated workflow requires it')
class DeliveryTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup)
        base = Path(self.tmp.name)
        self.root = base / 'attempt'; self.root.mkdir()
        self.blog = base / 'blog'; self.blog.mkdir()
        self.ski = base / 'ski'; self.ski.mkdir()
        self.data = self.ski / 'data'; self.data.mkdir()
        for rel in ['content/post/cross-country/drafts/weekly-picks-simulation.R', 'content/post/shared/sport_params.R']:
            dest = self.blog / rel; dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(REPO / rel, dest)
        helper=REPO/'content/post/shared/prediction_csv.R'
        if helper.is_file():shutil.copyfile(helper,self.blog/'content/post/shared/prediction_csv.R')
        (self.root / 'run_metadata.json').write_text(json.dumps(dict(
            logical_date=DAY, n_simulations=1000, random_seed=20261127)))
        for name in ['runtime', 'bundle', 'roster']:
            (self.root / name).mkdir()
        (self.root / 'bundle/report.json').write_text('{}')
        (self.root / 'history-preparation.json').write_text('{}')
        fields=['Date','Race_Date','Sex','City','Distance','Technique','MS','Startlist']
        self.schedule=[]
        self.authority={'schema_version':'nordicnumbers.xc-weekend-phase-plan/v1',
            'logical_date':DAY, 'forecast_deadline_utc':DAY+'T09:00:00Z',
            'fantasy_deadline_utc':DAY+'T06:00:00Z', 'families':[], 'modeled_events':[]}
        for sex, native, final in [('M','901','903'),('L','902','904')]:
            for race_date, distance, ms, native_id in [(DAY,'Sprint','0',native),('2031-01-05','5','1',str(int(native)+10))]:
                event=dict(Date='01/04/2031',Race_Date=date.fromisoformat(race_date).strftime('%m/%d/%Y'),Sex=sex,City='Fictional Venue',Distance=distance,
                    Technique='F',MS=ms,Startlist='https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid='+native_id)
                self.schedule.append(event)
                self.authority['modeled_events'].append(dict(sex=sex,race_date=race_date,source_race_id=native_id,
                    meeting=event['City'],distance=distance,technique='F',ms=ms,earliest_phase_utc=race_date+'T09:00:00Z'))
            self.authority['families'].append(dict(sex=sex,race_date=DAY,
                qualification_roster_native_id=native,final_native_id=final,meeting='Fictional Venue',
                distance='Sprint',technique='F',model_compatible=True,earliest_phase_utc=DAY+'T09:00:00Z'))
        self.source = base / 'weekends.csv'
        for p in [self.source, self.root / 'runtime/weekends.csv']:
            with p.open('w',newline='') as f:
                w=csv.DictWriter(f,fieldnames=fields);w.writeheader();w.writerows(self.schedule)
        modes={s+'/'+n:'official_fis_startlist' for s,n in [('M','901'),('L','902')]}
        (self.root / 'runtime/runtime_report.json').write_text(json.dumps(dict(
            schema_version=RUNTIME_SCHEMA,logical_date=DAY,publication={'status':'disabled'},event_modes=modes)))
        for sex in ['men','ladies']:
            (self.root / f'runtime/startlist_weekend_{sex}.csv').write_text('fixture,only\n')
        evidence = base / 'official-program.txt'; evidence.write_text('FICTIONAL supplied official-program fixture')
        self.authority['sources']=[dict(file=evidence.name,url='https://www.fis-ski.com/example-program.pdf',sha256=export.digest(evidence))]
        self.phase = base / 'phase.json'; self.seal_phase()
        self.args=SimpleNamespace(root=self.root,blog_root=self.blog,data_root=self.data,source_schedule=self.source,
            ski_repository=self.ski,logical_date=DAY,phase_authority=self.phase,phase_authority_sha256=export.digest(self.phase))
        self.masks={'athletes':[dict(sex=s,canonical_athlete_id=str(i),name=f'Athlete {i}',
            events=[dict(race_id=n,probability=1,official=True,announced=False),
                    dict(race_id=str(int(n)+10),probability=1,official=True,announced=False)])
            for s,n in [('M','901'),('L','902')] for i in [1,2]]}
        self.calls=0
        self.gate=dict(status='participation_dependency_validated',public_fantasy_blocked=False,facts={})
        for target, replacement in [
            ('delivery.verify_elevation_histories',lambda *a,**k:None),
            ('delivery.validate_participation',lambda **k:copy.deepcopy(self.gate)),
            ('delivery.inspect_runtime',lambda *a,**k:copy.deepcopy(self.masks)),
            ('delivery.fantasy_product',lambda a: (_ for _ in ()).throw(ValueError('price fixture unavailable'))),
            ('delivery.model_once',self.write_model),
            ('export.admission',self.admission)]:
            module, attr=target.split('.')
            obj=delivery if module=='delivery' else export
            p=patch.object(obj,attr,replacement);p.start();self.addCleanup(p.stop)

    def seal_phase(self):
        self.phase.write_text(json.dumps(self.authority))
        if hasattr(self,'args'):self.args.phase_authority_sha256=export.digest(self.phase)

    def admission(self,args,output):
        # Gate/source graph validation is independently exercised by its own
        # source-replay suite. Here only that boundary is supplied; real plan,
        # pins, typed R, workbook validator, exporter and aggregator are used.
        authority=export.load_authority(args)
        export.validate_modeled_schedule(args.runtime/'weekends.csv',DAY,authority)
        return (dict(n_simulations=1000,random_seed=20261127),self.gate,self.masks,
            export.select_plan(export.rows(args.runtime/'weekends.csv'),DAY,authority))

    def write_model(self,args,report,save):
        self.calls+=1
        report['model']={'state':'started','calls':1};save()
        output=self.root/'predictions'/DAY.replace('-','');output.mkdir(parents=True)
        (output/'shadow_manifest.json').write_text(json.dumps(dict(schema_version=SHADOW_SCHEMA,status='candidate',
            logical_date=DAY,n_simulations=1000,random_seed=20261127,publication={'status':'disabled'})))
        book=Workbook();book.remove(book.active)
        fantasy=Workbook();fantasy.remove(fantasy.active)
        for sex,label in [('M','Men'),('L','Ladies')]:
            sheet=book.create_sheet(label+' Top 30');sheet.append(EXPECTED_HEADERS)
            for i in [1,2]:sheet.append([f'Athlete {i}',str(i),'Norway',sex,120-i,2,60 if i==1 else 40,100])
            fs=fantasy.create_sheet(label+' Full Pool');fs.append(FANTASY_EXPECTED_HEADERS)
            for i in range(1,9):fs.append([str(i),str(3000000+i),f'Athlete {i}','Norway',sex,
                120-i,100-i,140-i,60-i,60,2,1,1,DAY,20261127,1000])
        book.save(output/'weekend_top_30_predicted_points.xlsx');fantasy.save(output/'weekend_fantasy_inputs.xlsx')
        target=self.root/'delivery/exported-races';target.mkdir()
        for event in export.select_plan(self.schedule,DAY,self.authority):
            with (target/event['output_file']).open('w',newline='') as f:
                w=csv.DictWriter(f,fieldnames=export.HEADERS);w.writeheader()
                for i in [1,2]:w.writerow(dict(zip(export.HEADERS,[f'Athlete {i}',str(i),'NOR',event['sex'],100,60 if i==1 else 40,100,100,100,100])))
        report['model'].update(state='completed',completed_at=delivery.now().isoformat());save()

    def test_one_entrypoint_real_typed_prefit_export_aggregator_and_independent_fantasy(self):
        import contextlib, io, os, sys
        argv=['delivery','run','--root',str(self.root),'--blog-root',str(self.blog),
              '--data-root',str(self.data),'--source-schedule',str(self.source),
              '--ski-repository',str(self.ski),'--logical-date',DAY,
              '--phase-authority',str(self.phase),'--phase-authority-sha256',export.digest(self.phase)]
        outputs=self.root/'workflow-outputs.txt'
        with patch.object(sys,'argv',argv),patch.dict(os.environ,{'GITHUB_OUTPUT':str(outputs)}),contextlib.redirect_stdout(io.StringIO()):
            delivery.main()
        report=delivery.read(self.root/'delivery/status.json')
        self.assertIn('race_picks_ready=true',outputs.read_text())
        self.assertIn('fantasy_ready=false',outputs.read_text())
        self.assertEqual(self.calls,1);self.assertEqual(report['state'],'closed')
        self.assertEqual(report['products']['race_picks']['state'],'ready')
        self.assertEqual(report['products']['fantasy']['state'],'failed')
        self.assertEqual(report['products']['weekly']['state'],'ready')
        self.assertEqual((self.root/'delivery/typed-prefit.log').read_text().split(),
                         ['Sprint_F','Distance_F_Ms','Sprint_F','Distance_F_Ms'])
        delivery.stage_races(self.root,self.blog)
        combined=build_combined_post(self.blog,date.fromisoformat(DAY),expected_sports=['cross-country'])
        self.assertEqual(combined['coverage_status'],'complete');self.assertEqual(len(combined['references']),2)
        fragment=(self.blog/f'race-picks/fragments/{DAY.replace("-","")}/cross-country-individual.md').read_text()
        self.assertIn('official-startlists',fragment);self.assertNotIn('Fantasy recommendations',fragment)
        self.assertNotIn('Davos',fragment)

    def test_real_receipts_durable_before_optional_and_late_clock_cannot_erase_candidate(self):
        current=[delivery.datetime(2031,1,4,5,tzinfo=delivery.timezone.utc)]
        def optional(_):
            persisted=delivery.read(self.root/'delivery/event-readiness-generated.json')
            daily=[e for e in persisted if e['event']['race_date']==DAY]
            self.assertTrue(all(e['products']['race_picks']['state']=='ready' for e in daily))
            self.assertTrue(all(e['delivery']=={'generated':True,'published':False,'live_verified':False} for e in daily))
            current[0]=delivery.datetime(2031,1,4,10,tzinfo=delivery.timezone.utc)
            raise ValueError('optional fixture crossed deadline')
        with patch.object(delivery,'now',side_effect=lambda:current[0]),patch.object(delivery,'fantasy_product',side_effect=optional):
            report=delivery.run(self.args)
            self.assertEqual(self.calls,1)
            self.assertEqual(report['products']['fantasy']['state'],'failed')
            daily=[e for e in report['event_readiness'] if e['event']['race_date']==DAY]
            self.assertTrue(all(e['generation']['action']=='no_generation' for e in daily))
            self.assertTrue(all(e['products']['race_picks']['state']=='ready' for e in daily))
            with self.assertRaisesRegex(ValueError,'phase has started'):
                delivery.stage_races(self.root,self.blog)

    def test_actual_receipt_readback_does_not_trust_status_ready(self):
        from pipelines import cross_country_weekend_receipts as actual
        report=delivery.run(self.args)
        self.assertEqual(report['products']['race_picks']['state'],'ready')
        (self.root/'delivery/weekly-validation.json').unlink()
        result=actual.snapshot(self.root,report)
        self.assertEqual(result['weekly']['state'],'failed')
        self.assertFalse(result['delivery']['generated'])

    def test_completed_command_idempotent_never_second_model(self):
        delivery.run(self.args);delivery.run(self.args);self.assertEqual(self.calls,1)

    def test_changed_closed_output_rejected_not_refit(self):
        delivery.run(self.args)
        (self.root/'delivery/export/publication/903-men-position-probabilities.json').write_text('{}')
        with self.assertRaisesRegex(ValueError,'closed output changed'):delivery.run(self.args)
        self.assertEqual(self.calls,1)

    def test_failure_marker_prevents_blind_retry(self):
        def fail(args,report,save):
            self.calls+=1;report['model']={'state':'started','calls':1};save();raise RuntimeError('fit fixture failed')
        with patch.object(delivery,'model_once',fail):
            with self.assertRaisesRegex(RuntimeError,'fit fixture failed'):delivery.run(self.args)
            with self.assertRaisesRegex(ValueError,'no automatic retry'):delivery.run(self.args)
        self.assertEqual(self.calls,1)

    def test_lost_price_deadline_does_not_block_race_output(self):
        del self.authority['fantasy_deadline_utc'];self.seal_phase()
        report=delivery.run(self.args)
        self.assertEqual(report['products']['fantasy']['state'],'pending')
        self.assertEqual(report['products']['race_picks']['state'],'ready')

    def test_no_future_authority_is_pending_zero_models(self):
        self.args.phase_authority=None
        result=delivery.run(self.args)
        self.assertEqual(result['state'],'pending');self.assertEqual(self.calls,0)

    def test_wrong_authority_pin_stops_before_model(self):
        self.args.phase_authority_sha256='0'*64
        with self.assertRaisesRegex(ValueError,'pin differs'):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_changed_phase_evidence_stops_before_model(self):
        (self.phase.parent/'official-program.txt').write_text('changed')
        with self.assertRaisesRegex(ValueError,'evidence changed'):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_davos_authority_not_reused_for_future(self):
        self.args.phase_authority=export.PHASE;self.args.phase_authority_sha256=export.digest(export.PHASE)
        with self.assertRaisesRegex(ValueError,'authority date'):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_future_fallback_delivers_then_official_wins_without_first_forecast_overwrite(self):
        # Supplied normal-admission boundary only: the gate's raw source graph
        # has its own replay tests. Real typed prefit/export/aggregator stay active.
        for athlete in self.masks['athletes']:
            for event in athlete['events']:
                event.update(official=False,announced=True)
        report=delivery.run(self.args)
        self.assertEqual(self.calls,1)
        current=[e for e in report['event_readiness'] if e['event']['race_date']==DAY]
        self.assertTrue(all(e['source']['basis']=='qualified_announced_projected' for e in current))
        self.assertTrue(all(e['products']['race_picks']['state']=='ready' for e in current))
        self.assertTrue(all(e['products']['fantasy']['state']=='failed' for e in current))
        self.assertTrue(all(e['products']['market']['state']=='pending' for e in current))
        paths=delivery.stage_races(self.root,self.blog)
        before={p:export.digest(self.blog/p) for p in paths}
        # A newer official source can select a future generation, but cannot
        # mutate the already closed candidate or overwrite its published table.
        official_masks=copy.deepcopy(self.masks)
        for athlete in official_masks['athletes']:
            for event in athlete['events']:event.update(official=True,announced=False)
        planned=delivery.event_readiness(self.args,self.authority,self.gate,official_masks,report)
        self.assertTrue(all(e['source']['basis']=='official' for e in planned))
        with self.assertRaisesRegex(ValueError,'accepted forecast already exists'):
            delivery.stage_races(self.root,self.blog)
        self.assertEqual(before,{p:export.digest(self.blog/p) for p in paths})
        self.assertEqual(self.calls,1)

    def test_incomplete_per_event_source_is_pending_without_any_model(self):
        for athlete in self.masks['athletes']:
            athlete['events']=[e for e in athlete['events'] if e['race_id']!='911']
        report=delivery.run(self.args)
        self.assertEqual(report['state'],'pending');self.assertEqual(self.calls,0)
        missing=[e for e in report['event_readiness'] if e['event']['source_native_id']=='911'][0]
        self.assertEqual(missing['generation']['state'],'pending')
        self.assertTrue((self.root/'delivery/event-readiness-before.json').is_file())

    def test_failed_normal_admission_never_becomes_a_green_fallback(self):
        self.gate['public_fantasy_blocked']=True
        with self.assertRaisesRegex(ValueError,'participation dependency blocked'):
            delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_missing_sunday_binding_rejected_prefit(self):
        self.authority['modeled_events'].pop();self.seal_phase()
        with self.assertRaisesRegex(ValueError,'every modeled schedule'):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_false_route_stops_real_R_before_any_model(self):
        p=self.root/'runtime/weekends.csv';p.write_text(p.read_text().replace(',F,',',FALSE,'))
        for event in self.authority['modeled_events']:event['technique']='FALSE'
        self.seal_phase()
        with self.assertRaises(subprocess.CalledProcessError):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_unsupported_daily_phase_pending_weekly_still_ready(self):
        self.authority['families']=[];self.seal_phase()
        result=delivery.run(self.args)
        self.assertEqual(result['products']['race_picks']['state'],'pending')
        self.assertEqual(result['products']['weekly']['state'],'ready')

    def test_never_replace_accepted_forecast(self):
        p=self.blog/f'data/cross-country/drafts/race-picks/{DAY.replace("-","")}'
        p.mkdir(parents=True);(p/'accepted.json').write_text('{}')
        with self.assertRaisesRegex(ValueError,'first forecast exists'):delivery.run(self.args)
        self.assertEqual(self.calls,0)

    def test_stage_checks_earliest_phase_again(self):
        delivery.run(self.args)
        with patch.object(delivery,'now',return_value=delivery.datetime(2031,1,4,10,tzinfo=delivery.timezone.utc)):
            with self.assertRaisesRegex(ValueError,'phase has started'):delivery.stage_races(self.root,self.blog)

    def test_real_workflow_uses_single_entrypoint_and_independent_conditions(self):
        import yaml
        workflow=yaml.load((REPO/'.github/workflows/cross-country-weekend-shadow.yml').read_text(),Loader=yaml.BaseLoader)
        # GitHub raised this platform limit to25 on2025-12-04; actionlint1.7.10 agrees.
        # https://blog.github.com/changelog/2025-12-04-actions-workflow-dispatch-workflows-now-support-25-inputs/
        inputs=workflow['on']['workflow_dispatch']['inputs']
        self.assertLessEqual(len(inputs),25)
        self.assertEqual(inputs['result_intake_selection']['type'],'string')
        self.assertEqual(inputs['result_intake_selection']['required'],'false')
        steps=workflow['jobs']['shadow']['steps'];by_name={s.get('name'):s for s in steps}
        calls=[s for s in steps if 'cross_country_weekend_delivery run' in s.get('run','')]
        self.assertEqual(len(calls),1)
        checkouts=[step for step in steps if step.get('uses','').startswith('actions/checkout')]
        for checkout in checkouts:
            sparse=checkout.get('with',{}).get('sparse-checkout','')
            if '/pipelines/cross_country_weekend_delivery.py' in sparse:
                self.assertIn('/pipelines/forecast_event_readiness.py',sparse)
                self.assertIn('/pipelines/cross_country_weekend_receipts.py',sparse)
        all_runs='\n'.join(step.get('run','') for job in workflow['jobs'].values() for step in job.get('steps',[]))
        self.assertIn("pattern='test_forecast_event_readiness.py'",all_runs)
        self.assertIn("pattern='test_cross_country_weekend_receipts.py'",all_runs)
        self.assertFalse(any('Rscript content/post' in s.get('run','') for s in steps))
        race=by_name['Publish ready daily Race Picks independently of Fantasy']
        self.assertIn('steps.delivery.outputs.race_picks_ready',race['if']);self.assertNotIn('fantasy_ready',race['if'])
        self.assertIn('stage-races',race['run'])
        self.assertIn('steps.weekly_render.outcome',by_name['Install validated weekend candidate']['if'])
        # No fallback phase IDs or hidden acquisition in the new entry command.
        self.assertNotIn('5210',calls[0]['run']);self.assertIn('git ls-files',calls[0]['run'])

    def test_successful_fantasy_uses_existing_price_join_and_DP_only(self):
        from pipelines.cross_country_fantasy_prices import capture_and_enrich_prices
        # setUp supplied a failing optional boundary; recover the actual public
        # adapter function while replacing only HTTP with a deterministic fixture.
        import importlib.util
        spec=importlib.util.spec_from_file_location('delivery_actual',REPO/'pipelines/cross_country_weekend_delivery.py')
        actual=importlib.util.module_from_spec(spec);spec.loader.exec_module(actual)
        class Response:
            status=200
            def __enter__(self):return self
            def __exit__(self,*args):return None
            def read(self):return json.dumps([
                dict(athlete_id=3000000+i,name=f'Athlete {i}',price=5000,country='NOR',gender=g,active=True,is_team=False)
                for g,offset in [('m',0),('f',8)] for i in range(1+offset,9+offset)]).encode()
        # Distinct official game IDs by sex, as required by the real contract.
        write = self.write_model
        def model(args,report,save):
            write(args,report,save)
            from openpyxl import load_workbook
            path=self.root/f'predictions/{DAY.replace("-", "")}/weekend_fantasy_inputs.xlsx'
            book=load_workbook(path)
            for row in book['Ladies Full Pool'].iter_rows(min_row=2):row[1].value=str(int(row[1].value)+8)
            book.save(path);book.close()
        def prices(**kwargs):
            return capture_and_enrich_prices(**kwargs,opener=lambda *a,**k:Response(),sleep=lambda _:None)
        def failed_capture(*args,**kwargs):
            persisted=delivery.read(self.root/'delivery/status.json')
            self.assertEqual(persisted['products']['race_picks']['state'],'ready')
            raise ValueError('supplied optional capture failure')
        with patch.object(delivery,'model_once',model), patch.object(delivery,'fantasy_product',actual.fantasy_product),\
             patch('pipelines.cross_country_fantasy_prices.capture_and_enrich_prices',prices),\
             patch('pipelines.cross_country_fantasy_decision_capture.capture',failed_capture):
            result=delivery.run(self.args)
        self.assertEqual(result['products']['fantasy']['state'],'ready')
        self.assertEqual(result['products']['race_picks']['state'],'ready')
        self.assertEqual(result['products']['fantasy']['decision_capture']['state'],'failed_nonblocking')
        teams=delivery.read(self.root/'fantasy/fantasy_teams.json')['teams']
        self.assertEqual(len(teams),5)
        for team in teams.values():
            self.assertEqual(len(team['rows']),16)
        self.assertEqual(self.calls,1)

    def test_optional_capture_import_failure_is_nonblocking(self):
        import builtins
        original=builtins.__import__
        def unavailable(name,*args,**kwargs):
            if name=='pipelines.cross_country_fantasy_decision_capture':
                raise ImportError('supplied optional dependency unavailable')
            return original(name,*args,**kwargs)
        with patch.object(builtins,'__import__',unavailable):
            result=delivery.seal_optional_capture(self.args)
        self.assertEqual(result,{'exit_code':1,'state':'failed_nonblocking','reason':'ImportError'})

    def test_market_admission_uses_exact_forecast_and_null_coverage(self):
        report=delivery.run(self.args)
        event=report['products']['race_picks']['events'][0]
        model=delivery.read(self.root/'delivery/export/publication'/event['json_file'])
        handoff=self.root/'market-input.json'
        supplied=dict(schema_version='nordicnumbers.xc-derived-market-handoff/v1',logical_date=DAY,
            captured_at=delivery.now().isoformat(),tables=[dict(final_native_id=event['event']['final_native_id'],
                target='Win',model_json_sha256=event['json_sha256'],rows=[dict(id='1',model_percent=model['rows'][0][5],
                    median_implied_percent=None,book_count=0)])])
        delivery.write(handoff,supplied)
        result=delivery.admit_market(self.root,handoff,export.digest(handoff))
        self.assertEqual(result['state'],'ready')
        matrix=delivery.read(self.root/'delivery/event-readiness-after.json')
        ready=[e for e in matrix if e['products']['market']['state']=='ready']
        self.assertEqual(len(ready),1)
        self.assertEqual(ready[0]['event']['final_native_id'],event['event']['final_native_id'])
        candidate=delivery.read(self.root/'delivery/market-candidate.json')
        self.assertIsNone(candidate['tables'][0]['rows'][0][4])
        self.assertFalse(candidate['attribution']['nofollow'])
        with self.assertRaisesRegex(ValueError,'already retained'):
            delivery.admit_market(self.root,handoff,export.digest(handoff))

    def test_market_changed_model_or_unknown_actor_rejected(self):
        report=delivery.run(self.args);event=report['products']['race_picks']['events'][0]
        handoff=self.root/'market-input.json'
        supplied=dict(schema_version='nordicnumbers.xc-derived-market-handoff/v1',logical_date=DAY,
            captured_at=delivery.now().isoformat(),tables=[dict(final_native_id=event['event']['final_native_id'],
                target='Win',model_json_sha256=event['json_sha256'],rows=[dict(id='999',model_percent=60,
                    median_implied_percent=70,book_count=2)])])
        delivery.write(handoff,supplied)
        with self.assertRaisesRegex(ValueError,'unmatched'):
            delivery.admit_market(self.root,handoff,export.digest(handoff))
        supplied['tables'][0]['rows'][0]['id']='1'
        supplied['tables'][0]['model_json_sha256']='0'*64;delivery.write(handoff,supplied)
        with self.assertRaisesRegex(ValueError,'hash differs'):
            delivery.admit_market(self.root,handoff,export.digest(handoff))


if __name__=='__main__':unittest.main()
