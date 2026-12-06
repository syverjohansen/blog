"""Actual notification shell/CLI with a local SMTP stub; no network or models."""
import ast
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest
import yaml

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/cross-country-fantasyxc-evidence.yml'


def condition(step, *, valid=True, email=True, hit=False, outcome='skipped'):
    values={'inputs.send_email':email,'inputs.continue_prediction_chain':True,
            'steps.parameters.outputs.has_work':'true','steps.sent_digest.outputs.cache-hit':'true' if hit else 'false',
            'steps.roster_email.outcome':outcome}
    expression=step.get('if','success()')
    explicit='success()' in expression
    for name,value in sorted(values.items(),key=lambda x:-len(x[0])):expression=expression.replace(name,repr(value))
    expression=expression.replace('success()',repr(valid)).replace('&&',' and ').replace('||',' or ')
    expression=re.sub(r'\btrue\b','True',expression);expression=re.sub(r'\bfalse\b','False',expression)
    # Restore quoted GitHub output strings; only boolean literals are uppercase.
    expression=expression.replace("'True'","'true'").replace("'False'","'false'")
    tree=ast.parse(expression.strip(),mode='eval')
    allowed=(ast.Expression,ast.BoolOp,ast.And,ast.Or,ast.Compare,ast.Eq,ast.NotEq,ast.Constant)
    if any(not isinstance(n,allowed) for n in ast.walk(tree)):raise AssertionError(expression)
    return (valid or explicit) and bool(eval(compile(tree,'workflow-if','eval'),{'__builtins__':{}}))


class NotificationReceiptTests(unittest.TestCase):
 def setUp(self):
  self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
  steps=yaml.safe_load(WORKFLOW.read_text())['jobs']['evidence']['steps'];self.steps={s.get('name'):s for s in steps}
  self.email=self.steps['Email changed roster digest'];self.cache=self.steps['Save sent-digest marker'];self.chain=self.steps['Continue automatic prediction chain']
  self.evidence=self.root/'evidence';self.evidence.mkdir();self.bin=self.root/'bin';self.bin.mkdir()
  (self.evidence/'roster-email-metadata.json').write_text(json.dumps({'subject':'Fixture roster','logical_date':'2026-12-04','digest_sha256':'a'*64}))
  (self.evidence/'roster-email.txt').write_text('Fixture roster\n');(self.evidence/'roster-email.html').write_text('<p>Fixture roster</p>')
  shim=self.bin/'python3';shim.write_text('#!'+sys.executable+'\n'+'''import os,sys,runpy,smtplib
class SMTP:
 def __init__(self,*a,**k):pass
 def __enter__(self):return self
 def __exit__(self,*a):return False
 def login(self,*a):
  if os.environ['SMTP_FIXTURE_MODE'] in ('failure','failed_receipt_write'):
   if os.environ['SMTP_FIXTURE_MODE']=='failed_receipt_write':
    import tempfile
    def denied(**kw):raise OSError('SECRET-RECEIPT-PATH')
    tempfile.NamedTemporaryFile=denied
   raise smtplib.SMTPAuthenticationError(535,b'SECRET-SERVER-BODY')
 def send_message(self,message):
  with open(os.environ['SMTP_FIXTURE_LOG'],'a') as out:out.write('submitted\\n')
  if os.environ['SMTP_FIXTURE_MODE']=='sent_receipt_write':
   import tempfile
   def denied(**kw):raise OSError('SECRET-RECEIPT-PATH')
   tempfile.NamedTemporaryFile=denied
  return {}
smtplib.SMTP_SSL=SMTP
sys.argv=sys.argv[1:]
runpy.run_path(sys.argv[0],run_name='__main__')
''');shim.chmod(0o755)
 def execute_email(self,mode):
  env={**os.environ,'PATH':str(self.bin)+os.pathsep+os.environ['PATH'],'EVIDENCE_ROOT':str(self.evidence),
       'RUNNER_TEMP':str(self.root),'FANTASYXC_EMAIL_ADDRESS':'fixture@example.invalid',
       'FANTASYXC_SMTP_PASSWORD':'fixture-secret-not-retained','SMTP_FIXTURE_MODE':mode,
       'SMTP_FIXTURE_LOG':str(self.root/'submissions'),'GITHUB_RUN_ID':'777','GITHUB_RUN_ATTEMPT':'1'}
  return subprocess.run(['bash','-e','-c',self.email['run']],cwd=ROOT,env=env,capture_output=True,text=True,timeout=10)
 def test_smtp_failure_is_visible_retryable_nonblocking_and_never_marks_sent(self):
  self.assertTrue(condition(self.email));result=self.execute_email('failure');self.assertNotEqual(0,result.returncode)
  status=json.loads((self.evidence/'roster-email-status.json').read_text());self.assertEqual('failed',status['status']);self.assertEqual('not_confirmed',status['delivery']);self.assertTrue(status['retry_eligible'])
  self.assertNotIn('fixture-secret',json.dumps(status));self.assertFalse((self.root/'fantasyxc-email-state/sent.json').exists())
  self.assertIs(self.email['continue-on-error'],True);self.assertTrue(condition(self.chain,valid=self.email['continue-on-error']))
  self.assertFalse(condition(self.cache,outcome='failure'));self.assertFalse((self.root/'submissions').exists())
 def test_success_sets_marker_and_cached_digest_suppresses_second_send(self):
  result=self.execute_email('success');self.assertEqual(0,result.returncode,result.stderr)
  status=json.loads((self.evidence/'roster-email-status.json').read_text());self.assertEqual('sent',status['status']);self.assertEqual('smtp_submission_confirmed',status['delivery']);self.assertFalse(status['retry_eligible'])
  self.assertTrue((self.root/'fantasyxc-email-state/sent.json').is_file());self.assertTrue(condition(self.cache,outcome='success'))
  self.assertFalse(condition(self.email,hit=True));self.assertFalse(condition(self.cache,hit=True,outcome='skipped'))
  self.assertEqual(['submitted'],(self.root/'submissions').read_text().splitlines());self.assertTrue(condition(self.chain))
 def test_invalid_roster_blocks_email_and_prediction_chain(self):
  (self.evidence/'automated-announced-rosters.json').write_text('{"logical_date":"2026-11-27"}')
  env={**os.environ,'EVIDENCE_ROOT':str(self.evidence),'LOGICAL_DATE':'2026-12-04','GITHUB_OUTPUT':str(self.root/'output')}
  render=self.steps['Render country and event roster digest']
  result=subprocess.run(['bash','-e','-c',render['run']],cwd=ROOT,env=env,capture_output=True,text=True,timeout=10)
  self.assertNotEqual(0,result.returncode);self.assertIn('roster logical date does not match',result.stderr)
  valid=result.returncode==0
  self.assertFalse(condition(self.email,valid=valid));self.assertFalse(condition(self.chain,valid=valid));self.assertFalse((self.root/'submissions').exists())
 def test_explicit_no_email_keeps_notifications_and_cache_disabled(self):
  self.assertFalse(condition(self.email,email=False));self.assertFalse(condition(self.cache,email=False));self.assertTrue(condition(self.chain,email=False))
 def test_compound_smtp_and_failure_receipt_errors_never_print_exception_context(self):
  result=self.execute_email('failed_receipt_write');self.assertNotEqual(0,result.returncode)
  output=result.stdout+result.stderr
  for value in ('SECRET-SERVER-BODY','SECRET-RECEIPT-PATH','fixture-secret-not-retained','Traceback',str(self.root)):
   self.assertNotIn(value,output)
  pending=json.loads((self.evidence/'roster-email-status.json').read_text())
  self.assertEqual('pending',pending['status']);self.assertEqual('not_confirmed',pending['delivery']);self.assertFalse(pending['retry_eligible'])
  self.assertIn('failure receipt could not be retained',output);self.assertFalse((self.root/'fantasyxc-email-state/sent.json').exists())
  self.assertFalse(condition(self.cache,outcome='failure'));self.assertFalse((self.root/'submissions').exists())
 def test_confirmed_submission_receipt_error_does_not_enable_duplicate_retry(self):
  result=self.execute_email('sent_receipt_write');self.assertEqual(0,result.returncode,result.stderr)
  output=result.stdout+result.stderr
  for value in ('SECRET-RECEIPT-PATH','fixture-secret-not-retained','Traceback',str(self.root)):self.assertNotIn(value,output)
  pending=json.loads((self.evidence/'roster-email-status.json').read_text())
  self.assertEqual('pending',pending['status']);self.assertFalse(pending['retry_eligible'])
  self.assertIn('email was submitted; final receipt is incomplete',output)
  self.assertTrue((self.root/'fantasyxc-email-state/sent.json').is_file());self.assertTrue(condition(self.cache,outcome='success'))
  self.assertFalse(condition(self.email,hit=True));self.assertEqual(['submitted'],(self.root/'submissions').read_text().splitlines())
 def test_artifact_retains_status_and_metadata_reports_actual_failure(self):
  result=self.execute_email('failure');self.assertNotEqual(0,result.returncode)
  step=self.steps['Record immutable run metadata'];block=step['run'].split("<<'PY'\n",1)[1].rsplit('\nPY',1)[0]
  (self.evidence/'roster-candidates.json').write_text('{"candidates":[],"review_exceptions":[]}');(self.evidence/'automated-announced-rosters.json').write_text('{"entries":[],"unresolved":[]}')
  env={**os.environ,'EVIDENCE_ROOT':str(self.evidence),'AS_OF':'2026-12-06','LOGICAL_DATE':'2026-12-04','LEDGER_STATUS':'success','SEND_EMAIL':'true','SMTP_OUTCOME':'failure','SMTP_CACHE_HIT':'false','GITHUB_SHA':'b'*40,'SKI_SHA':'c'*40,'GITHUB_RUN_ID':'777','GITHUB_STEP_SUMMARY':str(self.root/'summary')}
  p=subprocess.run([sys.executable,'-c',block],env=env,capture_output=True,text=True);self.assertEqual(0,p.returncode,p.stderr)
  metadata=json.loads((self.evidence/'run-metadata.json').read_text());self.assertEqual('failed',metadata['roster_notification']['status']);self.assertEqual('roster-email-status.json',metadata['roster_notification']['receipt'])
  self.assertIn('Email: **failed**',(self.root/'summary').read_text());retain=self.steps['Retain roster evidence and review checklist'];self.assertEqual('${{ env.EVIDENCE_ROOT }}/',retain['with']['path']);self.assertIn('always()',retain['if'])

if __name__=='__main__':unittest.main()
