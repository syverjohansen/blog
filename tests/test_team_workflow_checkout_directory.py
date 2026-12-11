"""Reproduce nested checkout module discovery without acquisition or models."""
import csv
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT=Path(__file__).resolve().parents[1]

class TeamCheckoutDirectoryTests(unittest.TestCase):
    def test_every_team_publication_module_runs_in_blog_checkout(self):
        source=(ROOT/'.github/workflows/cross-country-team-predictions.yml').read_text()
        steps=source.split('      - name: ')
        count=0
        for step in steps:
            if 'python3 -m pipelines.' in step:
                self.assertIn('        working-directory: blog\n',step)
                count+=1
        self.assertGreaterEqual(count,2)

    def test_preparation_fails_at_workspace_root_and_succeeds_in_nested_blog(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);blog=root/'blog';package=blog/'pipelines';package.mkdir(parents=True)
            shutil.copyfile(ROOT/'pipelines/cross_country_team_publication.py',package/'cross_country_team_publication.py')
            schedule=root/'races.csv';columns=['Date','Sex','Distance','Startlist']
            rows=[{'Date':'12/11/2026','Sex':s,'Distance':'Ts','Startlist':'https://example.invalid/'+s} for s in ['M','L']]
            rows += [{'Date':'12/12/2026','Sex':'M','Distance':'Ts','Startlist':'https://example.invalid/future'}]
            with schedule.open('w',newline='') as handle:
                writer=csv.DictWriter(handle,fieldnames=columns);writer.writeheader();writer.writerows(rows)
            output=root/'inputs';command=[sys.executable,'-m','pipelines.cross_country_team_publication','prepare','--schedule',str(schedule),'--logical-date','2026-12-11','--output-root',str(output)]
            env={k:v for k,v in os.environ.items() if k!='PYTHONPATH'}
            failed=subprocess.run(command,cwd=root,env=env,capture_output=True,text=True)
            self.assertNotEqual(failed.returncode,0);self.assertIn('No module named',failed.stderr)
            passed=subprocess.run(command,cwd=blog,env=env,capture_output=True,text=True)
            self.assertEqual(passed.returncode,0,passed.stderr)
            with (output/'team_sprint.csv').open(newline='') as handle:
                actual=list(csv.DictReader(handle))
            self.assertEqual(actual,rows[:2])
            self.assertEqual({p.name for p in output.iterdir()},{'team_sprint.csv'})

if __name__=='__main__':unittest.main()
