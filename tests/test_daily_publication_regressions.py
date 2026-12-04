"""Small declaration/metadata controls; no model, history, network or RNG."""
import shutil
import subprocess
import unittest
from pathlib import Path
from pipelines.model_run_evidence import EvidenceError, public_safety
ROOT=Path(__file__).resolve().parents[1]

class DailyPublicationRegressions(unittest.TestCase):
    def test_source_dual_city_labels_remain_literal_metadata(self):
        for label in ['Toblach / Dobbiaco', 'Östersund / Åre']:
            with self.subTest(label=label):
                public_safety({'events':[{'model_artifact':{'training_rows':[{'City':label}]}}]})

    def test_city_exception_rejects_actual_private_paths(self):
        for label in ['/home/runner/private', '/Users/person/file', r'C:\Users\person',
                      r'\\host\private', '~/private', 'Town / ../private',
                      'Town / Users / private', 'Town / /home', '/ Town / Other']:
            with self.subTest(label=label),self.assertRaises(EvidenceError):
                public_safety({'City':label})
        with self.assertRaises(EvidenceError):
            public_safety({'unrelated_field':'Toblach / Dobbiaco'})

    @unittest.skipUnless(shutil.which('Rscript'),'optional R declaration check requires Rscript')
    def test_alpine_actual_date_predicate_accepts_all_supported_formats(self):
        source=(ROOT/'content/post/alpine/drafts/race-picks-simulation.R').read_text()
        block=source.split("# Filter to today's races",1)[1].split('# Try short year',1)[0]
        line=next(line.strip()for line in block.splitlines()if line.strip().startswith('filter('))
        predicate=line[len('filter('):-1]
        program='''current_date <- as.Date("2026-12-04")
today_mmddyyyy <- format(current_date,"%m/%d/%Y")
Date <- c("2026-12-04","12/04/2026","12/04/26","2026-12-05","not-a-date")
answer <- '''+predicate+'''
stopifnot(identical(answer,c(TRUE,TRUE,TRUE,FALSE,FALSE)))
cat("actual date predicate: ISO/long/short accepted; other/invalid excluded\\n")
'''
        p=subprocess.run(['Rscript','--vanilla','-e',program],text=True,capture_output=True,timeout=20)
        self.assertEqual(p.returncode,0,p.stderr)

if __name__=='__main__':unittest.main()
