"""Reader/dependency boundaries only; no model run, history, provider or publish."""
import json
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import yaml
from pipelines import cross_country_weekend_race_export as export

ROOT=Path(__file__).resolve().parents[1]

class CSVDependencyTests(unittest.TestCase):
    def test_sparse_workflows_include_reader_and_keep_downstream_gates(self):
        for name in ['cross-country-final-climb-shadow','cross-country-tour-shadow',
                     'cross-country-prediction-elo-shadow','cross-country-weekend-shadow']:
            doc=yaml.load((ROOT/f'.github/workflows/{name}.yml').read_text(),Loader=yaml.BaseLoader)
            steps=next(j['steps'] for j in doc['jobs'].values() if any(
                'sparse-checkout' in s.get('with',{}) for s in j.get('steps',[])))
            checkouts=[s for s in steps if '/content/post/shared/prediction_csv.R' in s.get('with',{}).get('sparse-checkout','')]
            self.assertEqual(len(checkouts),1,name)
        tour=yaml.load((ROOT/'.github/workflows/cross-country-tour-shadow.yml').read_text(),Loader=yaml.BaseLoader)
        self.assertEqual(tour['on']['workflow_dispatch']['inputs']['run_final_climb']['type'],'boolean')
        step=next(s for s in tour['jobs']['shadow']['steps'] if s.get('name')=='Continue with Final Climb predictions')
        self.assertEqual(step['if'],"github.event_name != 'workflow_dispatch' || inputs.run_final_climb != false")
        self.assertEqual(next(s for s in tour['jobs']['shadow']['steps'] if s.get('name')=='Publish validated Tour predictions')['if'],"steps.bundle.outputs.has_work == 'true'")

    def test_standalone_export_hashes_reader_and_stops_on_drift_before_output(self):
        with tempfile.TemporaryDirectory() as temp:
            root=Path(temp);blog=root/'blog';(blog/'pipelines').mkdir(parents=True)
            output=root/'output';output.mkdir()
            args=SimpleNamespace(bundle=root/'bundle',run_metadata=root/'run.json',source_schedule=root/'schedule.csv',
                runtime=root/'runtime',roster=root/'roster',phase_authority=root/'phase.json',output=output,logical_date='2031-01-04')
            for p in [args.bundle,args.runtime,args.roster]:p.mkdir()
            files=[args.bundle/'report.json',args.run_metadata,args.source_schedule,
                   args.runtime/'runtime_report.json',args.runtime/'weekends.csv',
                   args.runtime/'startlist_weekend_men.csv',args.runtime/'startlist_weekend_ladies.csv',
                   args.phase_authority,blog/'pipelines/cross_country_weekend_race_export.R',
                   blog/'pipelines/cross_country_weekend_race_export.py',
                   blog/'pipelines/cross_country_weekend_shadow.py']
            for f in files:f.write_text('fixture\n')
            model=blog/'content/post/cross-country/drafts/weekly-picks-simulation.R';model.parent.mkdir(parents=True)
            model.write_text('source("content/post/shared/prediction_csv.R")\n')
            helper=blog/'content/post/shared/prediction_csv.R';helper.parent.mkdir(parents=True);helper.write_text('version1\n')
            (output/'plan.csv').write_text('fixture\n')
            with patch.object(export,'__file__',str(blog/'pipelines/cross_country_weekend_race_export.py')):
                pins=export.common_pins(args)
                self.assertIn(str(helper.resolve()),pins)
                self.assertIn(str((blog/'pipelines/cross_country_weekend_shadow.py').resolve()),pins)
                before={'status':'prepared','logical_date':args.logical_date,'inputs':pins,
                        'plan_sha256':export.digest(output/'plan.csv')}
                (output/'preparation.json').write_text(json.dumps(before))
                helper.write_text('mutated\n')
                with self.assertRaisesRegex(ValueError,'prepared source changed'):
                    export.finalize(args)
                self.assertFalse((output/'publication').exists())
                helper.unlink()
                with self.assertRaises(FileNotFoundError):export.common_pins(args)

    def test_recap_decision_and_evidence_retain_actual_helper_not_experiment(self):
        self.assertIn('content/post/shared/prediction_csv.R',(ROOT/'pipelines/weekly_recap_inputs.py').read_text())
        self.assertIn('content/post/shared/prediction_csv.R',(ROOT/'pipelines/cross_country_fantasy_decision_capture.py').read_text())
        self.assertIn('code/content/post/shared/prediction_csv.R',(ROOT/'pipelines/model_run_evidence.py').read_text())
        workflow=yaml.load((ROOT/'.github/workflows/model-run-evidence-tests.yml').read_text(),Loader=yaml.BaseLoader)
        for event in ['push','pull_request']:
            self.assertIn('content/post/shared/prediction_csv.R',workflow['on'][event]['paths'])

if __name__=='__main__':unittest.main()
