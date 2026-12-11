"""Execute the real XC bootstrap; evaluate the whole NC notification guard."""
import json
import os
import re
import subprocess
import sys
import tempfile
import textwrap
import unittest
from datetime import datetime,timezone
from pathlib import Path

ROOT=Path(__file__).resolve().parents[1]
XC=ROOT/'.github/workflows/cross-country-individual-predictions.yml'
NC=ROOT/'.github/workflows/nordic-combined-prediction-shadow.yml'

class PredictionWorkflowControls(unittest.TestCase):
 def bootstrap(self,requested):
  source=XC.read_text();code=textwrap.dedent(source.split("python3 - <<'PYPREFLIGHT'\n",1)[1].split('          PYPREFLIGHT',1)[0])
  with tempfile.TemporaryDirectory() as d:
   p=Path(d);env=dict(os.environ,RUNNER_TEMP=str(p/'runner'),GITHUB_ENV=str(p/'env'),GITHUB_OUTPUT=str(p/'output'),MODEL_EVIDENCE_RUN_ID='fictional:1',REQUESTED_LOGICAL_DATE=requested)
   start=datetime.now(timezone.utc);r=subprocess.run([sys.executable,'-I','-B','-c',code],env=env,capture_output=True,text=True)
   ledger=json.loads((p/'runner/cross-country-model-evidence/attempt-ledger.json').read_text())
   output=dict(line.split('=',1) for line in (p/'output').read_text().splitlines()) if (p/'output').exists() else {}
   return r,ledger,output,start
 def test_requested_day_controls_ledger_and_output_key(self):
  result,ledger,out,start=self.bootstrap('2026-12-12');self.assertEqual(result.returncode,0,result.stderr)
  self.assertEqual(ledger['logical_date'],'2026-12-12');self.assertEqual(out,{'logical_date':'2026-12-12','date_key':'20261212'})
  self.assertGreaterEqual(datetime.fromisoformat(ledger['generated_at']['value']),start)
 def test_default_uses_actual_utc_day(self):
  result,ledger,out,_=self.bootstrap('');self.assertEqual(result.returncode,0,result.stderr)
  self.assertEqual(ledger['logical_date'],datetime.fromisoformat(ledger['generated_at']['value']).date().isoformat())
  self.assertEqual(out['date_key'],ledger['logical_date'].replace('-',''))
 def test_invalid_days_fail_before_source_with_receipt(self):
  for value in ('2026-02-30','2026-2-3','2026-W50-6','2026-12-12T00:00:00Z','20261212'):
   with self.subTest(value=value):
    r,ledger,out,_=self.bootstrap(value);self.assertNotEqual(r.returncode,0);self.assertEqual(ledger['state'],'failed_parameter_validation');self.assertFalse(ledger['export_ready']);self.assertEqual(out,{})
 def test_all_existing_downstream_date_consumers_share_parameter(self):
  source=XC.read_text();self.assertIn("REQUESTED_LOGICAL_DATE: ${{ inputs.logical_date || '' }}",source)
  self.assertGreaterEqual(source.count('steps.parameters.outputs.logical_date'),7)
  self.assertIn('NORDIC_LOGICAL_DATE: ${{ steps.parameters.outputs.logical_date }}',source)
  self.assertLess(source.index('id: parameters'),source.index('id: source'))
 def test_nc_manual_false_skips_email_and_issue_sync_whole_step(self):
  source=NC.read_text();step=source.split('- name: Notify identity reviews independently of model success',1)[1].split('- name: Upload complete shadow evidence',1)[0]
  expression=re.search(r'^\s*if: (.+)$',step,re.M).group(1)
  self.assertIn('--sync-issues --send',step)
  for event,send,work,expected in [('workflow_dispatch',False,True,False),('workflow_dispatch',True,True,True),('schedule',False,True,True),('workflow_dispatch',False,False,False),('schedule',None,True,True)]:
   expr=expression.replace('always()','True').replace('steps.plan.outputs.has_work',repr('true' if work else 'false')).replace('github.event_name',repr(event)).replace('inputs.send_email',repr(send)).replace('&&',' and ').replace('||',' or ')
   expr=re.sub(r'\bfalse\b','False',expr)
   self.assertEqual(eval(expr,{'__builtins__':{}},{}),expected)
  inputs=source.split('send_email:',1)[1].split('logical_date:',1)[0];self.assertIn('default: true',inputs)
 def test_notification_control_does_not_gate_models_or_publication(self):
  source=NC.read_text();self.assertEqual(source.count('inputs.send_email'),1)
  self.assertIn('python3 -m pipelines.nordic_combined_prediction_shadow',source)
  self.assertIn('publish_predictions:',source)

if __name__=='__main__':unittest.main()
