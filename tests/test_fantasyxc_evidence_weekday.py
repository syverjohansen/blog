"""Execute the actual bounded workflow date bootstrap; no network/evidence/model."""
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/cross-country-fantasyxc-evidence.yml'

class EvidenceWeekday(unittest.TestCase):
    def bootstrap(self, requested, rows, as_of='2026-12-05'):
        source=WORKFLOW.read_text();start=source.index("<<'PY'\n",source.index('- name: Resolve logical weekend')) if '- name: Resolve logical weekend' in source else -1
        if start==-1:
            start=source.index("          import csv\n",source.index('LOGICAL_DATE_INPUT:'))
        else:start+=len("<<'PY'\n")
        end=source.index('\n          PY',start)
        block='\n'.join(line[10:] if line.startswith('          ') else line for line in source[start:end].splitlines())
        with tempfile.TemporaryDirectory() as name:
            root=Path(name);(root/'excel365').mkdir();(root/'excel365/weekends.csv').write_text('Date,Race_Date,Distance,Stage\n'+rows)
            output=root/'output';p=subprocess.run([sys.executable,'-c',block,as_of,requested,str(output)],cwd=root,text=True,capture_output=True,timeout=5)
            return p,output.read_text() if output.exists() else ''

    def test_friday_group_and_saturday_sunday_race_dates_use_same_weekend(self):
        rows='12/04/2026,12/04/2026,10,0\n12/04/2026,12/05/2026,Sprint,0\n12/04/2026,12/06/2026,20,0\n'
        for value in ('2026-12-04','2026-12-05','2026-12-06',''):
            p,out=self.bootstrap(value,rows)
            self.assertEqual(p.returncode,0,p.stderr);self.assertIn('logical_date=2026-12-04',out)
            self.assertIn('as_of=2026-12-05',out)

    def test_missing_ambiguous_team_and_stage_requests_do_not_guess(self):
        base='12/04/2026,12/05/2026,Sprint,0\n'
        for rows,date in [(base,'2026-12-07'),
            (base+'12/03/2026,12/05/2026,Sprint,0\n','2026-12-05'),
            ('12/04/2026,12/05/2026,Rel,0\n','2026-12-05'),
            ('12/04/2026,12/05/2026,Sprint,1\n','2026-12-05')]:
            p,out=self.bootstrap(date,rows)
            self.assertNotEqual(p.returncode,0);self.assertNotIn('has_work=true',out)

    def test_no_email_input_guards_smtp_and_sent_marker_preserving_default(self):
        source=WORKFLOW.read_text()
        self.assertIn('      send_email:\n',source)
        self.assertIn('default: true\n        type: boolean\n      continue_prediction_chain:',source)
        for name in ('Restore sent-digest marker','Email changed roster digest','Save sent-digest marker'):
            section=source.split('- name: '+name,1)[1].split('\n      - name:',1)[0]
            self.assertIn('inputs.send_email != false',section)
        self.assertIn('disabled for this run',source)
        self.assertIn("success() && inputs.continue_prediction_chain == true",source)

    def test_daily_only_recovery_stops_team_weekend_chain_but_keeps_combined_gate(self):
        source=(ROOT/'.github/workflows/cross-country-individual-predictions.yml').read_text()
        self.assertIn('continue_prediction_chain:',source)
        self.assertIn('default: true\n        type: boolean',source)
        team=source.split('- name: Continue with team predictions',1)[1].split('\n      - name:',1)[0]
        self.assertIn('if: inputs.continue_prediction_chain != false',team)
        combined=source.split('- name: Refresh combined Race Picks',1)[1].split('\n      - name:',1)[0]
        self.assertNotIn('continue_prediction_chain',combined)
        self.assertIn('--ref main',combined)
        self.assertIn('if: steps.detect.outputs.has_individual_event',combined)

if __name__=='__main__':unittest.main()
