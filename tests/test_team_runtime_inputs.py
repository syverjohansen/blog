import hashlib
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from pipelines.cross_country_team_publication import prepare_team_runtime, TeamPublicationError

ROOT=Path(__file__).resolve().parents[1]

class TeamRuntimeInputTests(unittest.TestCase):
    def inputs(self,root):
        primary=root/'primary';team=root/'team';primary.mkdir();team.mkdir()
        for folder in [primary,team]:
            for gender in ['men','ladies']:
                (folder/f'{gender}_chrono.csv').write_bytes(b'Date,ID,Season,Elo\r\n2026-12-04,1,2027,1500\r\n')
        return primary,team

    def test_exact_primary_copies_and_all_input_hashes_without_source_changes(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);primary,team=self.inputs(root)
            originals={p:p.read_bytes() for p in [*primary.iterdir(),*team.iterdir()]}
            receipt=root/'receipt.json';result=prepare_team_runtime(primary,team,receipt)
            self.assertEqual(len(result['sources']),4);self.assertEqual(len(result['derived_copies']),2)
            for source,body in originals.items():self.assertEqual(source.read_bytes(),body)
            for gender in ['men','ladies']:
                source=primary/f'{gender}_chrono.csv';target=primary/f'{gender}_chrono_pred.csv'
                self.assertEqual(target.read_bytes(),source.read_bytes())
                row=next(r for r in result['derived_copies'] if r['file']==str(target))
                self.assertEqual(row['sha256'],hashlib.sha256(source.read_bytes()).hexdigest())
            self.assertEqual(json.loads(receipt.read_text()),result)
            self.assertIs(result['ratings_computed'],False)

    def test_missing_required_source_fails_before_any_derived_file(self):
        for role in ['primary','team']:
            with tempfile.TemporaryDirectory() as directory:
                root=Path(directory);primary,team=self.inputs(root)
                ((primary if role=='primary' else team)/'ladies_chrono.csv').unlink()
                receipt=root/'receipt.json'
                with self.assertRaises(TeamPublicationError):prepare_team_runtime(primary,team,receipt)
                self.assertFalse(receipt.exists());self.assertFalse(list(primary.glob('*_pred.csv')))

    def test_actual_cli_prepares_only_derived_files(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);primary,team=self.inputs(root);schedule=primary/'races.csv'
            schedule.write_text('Date,Sex,Distance\n12/11/2026,M,Ts\n12/11/2026,L,Ts\n')
            receipt=root/'runtime.json'
            result=subprocess.run([sys.executable,'-m','pipelines.cross_country_team_publication','prepare-runtime','--schedule',str(schedule),'--logical-date','2026-12-11','--data-root',str(primary),'--team-data-root',str(team),'--receipt',str(receipt)],cwd=ROOT,capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr);self.assertTrue(receipt.is_file())
            self.assertEqual(schedule.read_text(),'Date,Sex,Distance\n12/11/2026,M,Ts\n12/11/2026,L,Ts\n')

    def test_workflow_preflights_before_dependencies_and_acquisition(self):
        source=(ROOT/'.github/workflows/cross-country-team-predictions.yml').read_text()
        prepare=source.index('- name: Prepare complete event-specific schedule inputs')
        self.assertLess(prepare,source.index('- name: Install GLPK runtime'))
        self.assertLess(prepare,source.index('- name: Build, validate, and predict team events'))
        step=source[prepare:].split('      - uses:',1)[0]
        self.assertIn('working-directory: blog',step);self.assertIn('prepare-runtime',step)
        self.assertIn('$RUNNER_TEMP/team-event-inputs/runtime-preparation.json',step)
        self.assertNotIn('git add',step)

if __name__=='__main__':unittest.main()
