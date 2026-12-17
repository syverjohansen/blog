import copy
import json
import unittest
from pathlib import Path
from pipelines.cross_country_weekend_race_export import select_plan,validate_table,HEADERS,PHASE

class RaceExportTests(unittest.TestCase):
    def setUp(self):
        self.authority=json.loads(PHASE.read_bytes())
        self.schedule=[dict(Date='12/12/2026',Race_Date='12/12/2026',Sex=s,City='Davos',Distance='Sprint',Technique='F',MS='0',Startlist='https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid='+n) for s,n in [('M','52103'),('L','52102')]]
        self.event=select_plan(self.schedule,'2026-12-12',self.authority)[0]
        self.table=[dict(zip(HEADERS,['One','1','NOR','M','100','60','100','100','100','100'])),dict(zip(HEADERS,['Two','2','SWE','M','20','40','100','100','100','100']))]
    def test_native_family_and_index(self):
        p=select_plan(self.schedule,'2026-12-12',self.authority)
        self.assertEqual([(r['source_race_id'],r['final_native_id'],r['race_index']) for r in p],[('52103','52105',1),('52102','52104',1)])
    def test_qualifier_not_enrolled_as_final(self):
        self.assertNotEqual(self.event['source_race_id'],self.event['final_native_id'])
    def test_wrong_phase(self):
        self.schedule[0]['Startlist']=self.schedule[0]['Startlist'].replace('52103','52102')
        with self.assertRaises(ValueError):select_plan(self.schedule,'2026-12-12',self.authority)
    def test_wrong_date(self):
        with self.assertRaises(ValueError):select_plan(self.schedule,'2026-12-13',self.authority)
    def test_wrong_route(self):
        self.schedule[0]['Technique']='C'
        with self.assertRaises(ValueError):select_plan(self.schedule,'2026-12-12',self.authority)
    def test_unknown_q_separate_no_multiply(self):
        self.assertEqual(validate_table(self.table,{'1':1,'2':None},self.event,1000)[1]['Win'],'40')
    def test_known_zero_reject(self):
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1,'2':0},self.event,1000)
    def test_missing_known_entrant(self):
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1,'2':None,'3':1},self.event,1000)
    def test_no_partial_mass_renormalization(self):
        self.table[0]['Win']='50'
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1,'2':None},self.event,1000)
    def test_wrong_sex(self):
        self.table[0]['Sex']='L'
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1,'2':None},self.event,1000)
    def test_duplicate_actor(self):
        self.table[1]['ID']='1'
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1,'2':None},self.event,1000)
    def test_unknown_actor(self):
        with self.assertRaises(ValueError):validate_table(self.table,{'1':1},self.event,1000)

    def test_original_weekly_source_byte_parity(self):
        import hashlib
        path=Path('content/post/cross-country/drafts/weekly-picks-simulation.R')
        current=path.read_text()
        # Remove only the exact default-off observer signature/hook. Keep the
        # original pre-feature hash so unrelated simulator edits still fail.
        signature='max_points = 100, rank_observer = NULL)'
        self.assertEqual(current.count(signature),1)
        current=current.replace(signature,'max_points = 100)')
        observer_hook='  # Source-only opt-in passive observer. Default has no additional calls/state.\n  if (!is.null(rank_observer)) {\n    nn_observe_original_ranks(rank_observer, athlete_ids, ranks_matrix)\n  }\n'
        self.assertEqual(current.count(observer_hook),1)
        current=current.replace(observer_hook,'')
        # Remove only the optional point-comparison caller/export seam too.
        point_signature='points_system = wc_points, rank_observer_factory = NULL)'
        self.assertEqual(current.count(point_signature),1)
        current=current.replace(point_signature,'points_system = wc_points)')
        point_hook='    # Optional supplied event observer. The factory is read-only and guarded;\n    # no participation law or normal model output is changed.\n    rank_observer <- if (is.null(rank_observer_factory)) NULL else\n      nn_prepare_point_observer(rank_observer_factory, gender, i, race,\n        as.character(race_startlist$ID), athlete_distributions, reference_date)\n\n'
        self.assertEqual(current.count(point_hook),1)
        current=current.replace(point_hook,'')
        call='sd_max = race_params$sd_max,\n      rank_observer = rank_observer'
        self.assertEqual(current.count(call),1)
        current=current.replace(call,'sd_max = race_params$sd_max')
        option=',\n    rank_observer_factory = getOption("nordicnumbers.point_observer_factory", NULL)'
        self.assertEqual(current.count(option),2)
        current=current.replace(option,'')
        begin=current.index('# Optional export of the already-computed per-race matrices.')
        end=current.index('# Print summary',begin)
        original=current[:begin]+current[end:]
        shared_begin=original.index('# BEGIN SHARED PREDICTION CSV CONTRACT')
        shared_end=original.index('# END SHARED PREDICTION CSV CONTRACT',shared_begin)+len('# END SHARED PREDICTION CSV CONTRACT\n\n')
        original=original[:shared_begin]+original[shared_end:]
        original=original.replace('read_prediction_csv(', 'read.csv(')
        start=original.index('# BEGIN WEEKEND SCHEDULE TYPE CONTRACT')
        stop=original.index('# END WEEKEND SCHEDULE TYPE CONTRACT',start)+len('# END WEEKEND SCHEDULE TYPE CONTRACT\n\n')
        original=original[:start]+original[stop:]
        original=original.replace('weekends <- read_weekend_schedule(weekends_file)',
            'weekends <- read.csv(weekends_file, stringsAsFactors = FALSE)')
        original=original.replace("validated_weekend_routes <- validate_weekend_routes(next_weekend_races)\nlog_info(paste('Validated all individual model routes before fitting:',\n               paste(validated_weekend_routes, collapse = ', ')))\n",'')
        self.assertEqual(hashlib.sha256(original.encode()).hexdigest(),'9a3f96529f046e3da4db4109d9a3f1016b92b90f677bb2801c4d6053e4c27be5')

    def test_shared_prediction_CSV_categorical_contract(self):
        import shutil, subprocess
        executable=shutil.which('Rscript')
        if executable is None:
            self.skipTest('Rscript is not installed in this Python-only environment')
        available=subprocess.run([executable,'-e',"quit(status=if(requireNamespace('readr',quietly=TRUE))0 else 1)"],capture_output=True,timeout=30)
        if available.returncode:
            self.skipTest('Dedicated CSV contract CI job requires readr; this Python-only job does not')
        result=subprocess.run([executable,'tests/test_prediction_csv.R'],capture_output=True,text=True,timeout=30)
        self.assertEqual(result.returncode,0,result.stdout+result.stderr)

    def test_actual_R_schedule_csv_to_all_four_routes_before_fitting(self):
        import shutil, subprocess
        executable=shutil.which('Rscript')
        if executable is None:
            self.skipTest('Rscript is not installed in this Python-only environment')
        result=subprocess.run([executable,'tests/test_cross_country_weekend_schedule.R',
            'content/post/cross-country/drafts/weekly-picks-simulation.R'],
            capture_output=True,text=True,timeout=30)
        self.assertEqual(result.returncode,0,result.stdout+result.stderr)

    def test_closed_matrix_to_public_json_without_q_scaling(self):
        import csv,tempfile
        from types import SimpleNamespace
        from unittest.mock import patch
        from pipelines.cross_country_weekend_race_export import finalize,digest
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);output=root/'prepared';output.mkdir();export=root/'export';export.mkdir()
            plan=select_plan(self.schedule,'2026-12-12',self.authority)
            masks={'athletes':[{'canonical_athlete_id':ident,'sex':sex,'events':[{'race_id':native,'probability':known}]} for sex,native in [('M','52103'),('L','52102')] for ident,known in [('1',1),('2',None)]]}
            run={'n_simulations':1000,'random_seed':1729}
            gate={'facts':{'claim_partition':{'certified_no_prediction_history_omissions':16}}}
            (output/'plan.csv').write_text('closed immutable plan')
            (output/'preparation.json').write_text(json.dumps({'status':'prepared','logical_date':'2026-12-12','inputs':{'source':'closed'},'plan_sha256':digest(output/'plan.csv'),'events':plan,'participation_masks':masks}))
            for event in plan:
                table=copy.deepcopy(self.table)
                for row in table:row['Sex']=event['sex']
                with (export/event['output_file']).open('w',newline='') as handle:
                    writer=csv.DictWriter(handle,fieldnames=HEADERS);writer.writeheader();writer.writerows(table)
            args=SimpleNamespace(output=output,logical_date='2026-12-12',runtime=root,prediction_root=root,export_root=export)
            with patch('pipelines.cross_country_weekend_race_export.common_pins',return_value={'source':'closed'}),patch('pipelines.cross_country_weekend_race_export.admission',return_value=(run,gate,masks,plan)),patch('pipelines.cross_country_weekend_shadow.validate_weekend_shadow') as normal_validator:
                result=finalize(args)
                normal_validator.assert_called_once()
            self.assertEqual(result['status'],'validated_publication_candidate')
            document=json.loads((output/'publication/52105-men-position-probabilities.json').read_bytes())
            self.assertEqual(document['rows'][1][4:7],[20,40,100])
            text=(output/'publication/cross-country-individual.md').read_text()
            self.assertIn('16 known source claims',text);self.assertIn('not a confirmed full official start list',text)
            self.assertIn('cross-country/datatable',text);self.assertNotIn('Fantasy recommendations',text)
            self.assertTrue(text.startswith('---\n'))
            self.assertFalse((output/'publication/cross-country.md').exists())
            self.assertEqual(result['publication']['fragment_destination'],
                'race-picks/fragments/20261212/cross-country-individual.md')
            # Exercise the real next consumer, including its filename and
            # front-matter contract, rather than stopping at flat output files.
            import shutil
            from datetime import date
            from pipelines.race_picks_aggregation import build_combined_post
            site=root/'site'
            destination=site/result['publication']['fragment_destination']
            destination.parent.mkdir(parents=True)
            shutil.copyfile(output/'publication/cross-country-individual.md',destination)
            data=site/'data/cross-country/drafts/race-picks/20261212'
            data.mkdir(parents=True)
            for event in plan:
                name=event['output_file'].replace('.csv','.json')
                shutil.copyfile(output/'publication'/name,data/name)
            combined=build_combined_post(site,date(2026,12,12),expected_sports=['cross-country'])
            self.assertEqual(combined['fragments'],['cross-country-individual'])
            self.assertEqual(combined['coverage_status'],'complete')
            self.assertEqual(len(combined['references']),2)

if __name__=='__main__':unittest.main()
