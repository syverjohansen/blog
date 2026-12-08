"""Offline only. No sudo, kernel queries, mounts, cgroups, R or child creation."""
import contextlib
import errno
import importlib.util
import io
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import Mock,patch

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location('rank_probe',ROOT/'deployment/rank-linux/probe.py')
p=importlib.util.module_from_spec(spec);spec.loader.exec_module(p)


def resource(code=0,cleanup=True,reason=None):
    return {'returncode':code,'cleanup_verified_empty':cleanup,'termination_reason':reason,
            'kernel_stats':{'memory_events':'oom 1\noom_kill 1','pids_events':'max 1'}}


class Probe(unittest.TestCase):
    def test_merged_backend_exact_pins(self):p.authenticate(ROOT)

    def test_no_default_execution(self):
        with patch.object(p,'authenticate') as auth,patch.object(p.os,'geteuid') as uid,contextlib.redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit):p.main([])
            auth.assert_not_called();uid.assert_not_called()

    def test_unsupported_host_before_source_or_kernel_access(self):
        with patch.object(p.sys,'platform','darwin'),patch.object(p,'authenticate') as auth,patch.object(p,'run_case') as run:
            with self.assertRaises(SystemExit):p.main(['--execute-synthetic'])
            auth.assert_not_called();run.assert_not_called()

    def test_internal_child_cli_cannot_bypass_kernel_preflight(self):
        with patch.object(p,'verify_child',side_effect=RuntimeError('unconfined')),patch.object(p,'child') as child:
            with self.assertRaises(RuntimeError):p.main(['--child','memory','/unused'])
            child.assert_not_called()

    def test_positive_verdict_requires_cleanup_returncode_exact_marker(self):
        payload=json.dumps({'fixture':'basic','ok':True})
        self.assertTrue(p.evaluate('basic',resource(),payload,0))
        for r in [resource(cleanup=False),resource(code=1),resource(reason='timeout')]:
            self.assertFalse(p.evaluate('basic',r,payload,0))
        self.assertFalse(p.evaluate('basic',resource(),json.dumps({'fixture':'wrong','ok':True}),0))
        self.assertFalse(p.evaluate('basic',resource(),json.dumps({'fixture':'basic','ok':1}),0))

    def test_memory_needs_new_kernel_oom_evidence(self):
        self.assertTrue(p.evaluate('memory',resource(code=-9),'',0))
        self.assertFalse(p.evaluate('memory',resource(code=-9),'',1))
        self.assertFalse(p.evaluate('memory',resource(code=0),'',0))
        self.assertFalse(p.evaluate('memory',resource(code=-9,cleanup=False),'',0))

    def test_deadline_does_not_accept_arbitrary_kill(self):
        self.assertTrue(p.evaluate('deadline',resource(code=-9,reason='shared_wall_deadline'),'',0))
        self.assertFalse(p.evaluate('deadline',resource(code=-9),'',0))

    def test_task_refusal_requires_cgroup_event_not_just_error(self):
        payload=json.dumps({'fixture':'process_refusal','ok':True})
        self.assertTrue(p.evaluate('process_refusal',resource(),payload,0,0))
        self.assertFalse(p.evaluate('process_refusal',resource(),payload,0,1))

    def test_report_is_bounded_atomic_synthetic_metadata(self):
        with tempfile.TemporaryDirectory() as folder:
            root=Path(folder);p.write_report(root,{'synthetic_only':True,'cases':[]})
            self.assertEqual(json.loads((root/'report.json').read_text())['cases'],[])
            self.assertFalse((root/'report.new').exists())
            with self.assertRaises(ValueError):p.write_report(root,{'too_big':'x'*65536})

    def test_R_requires_startup_marker_and_exact_declared_version(self):
        self.assertTrue(p.evaluate('r_startup',resource(),'R_PROBE_OK\n'+p.R_VERSION,0))
        for raw in ['R_PROBE_OK\nother R',p.R_VERSION]:self.assertFalse(p.evaluate('r_startup',resource(),raw,0))

    def test_fork_refusal_and_unexpected_fork_are_distinct_no_real_fork(self):
        with patch.object(p.os,'fork',create=True,side_effect=OSError(errno.EAGAIN,'fixture')),contextlib.redirect_stdout(io.StringIO()) as out:
            p.child('process_refusal','/unused')
        self.assertTrue(json.loads(out.getvalue())['ok'])
        with patch.object(p.os,'fork',create=True,return_value=12345),contextlib.redirect_stdout(io.StringIO()) as out:
            p.child('process_refusal','/unused')
        self.assertFalse(json.loads(out.getvalue())['ok'])

    def test_thread_refusal_no_real_thread(self):
        with patch('threading.Thread') as cls,contextlib.redirect_stdout(io.StringIO()) as out:
            cls.return_value.start.side_effect=RuntimeError('fixture refusal');p.child('thread_refusal','/unused')
        self.assertTrue(json.loads(out.getvalue())['ok'])

    def test_provision_incompatibility_keeps_terminal_case_and_cleanup(self):
        api=Mock();provision=Mock(side_effect=SystemExit('missing controller'))
        with tempfile.TemporaryDirectory() as folder,patch.object(p,'cleanup') as cleanup,patch.object(Path,'read_text',return_value='cpu cpuset memory pids'):
            result=p.run_case('basic',Path(folder),Path(folder),api,provision,65534,0,10**20)
        self.assertEqual(result['status'],'incompatible');self.assertTrue(result['cleanup_verified'])
        self.assertEqual(result['error_type'],'SystemExit');cleanup.assert_called_once();api.run_phase.assert_not_called()

    def test_missing_controller_is_reported_without_provision_or_cleanup(self):
        api=Mock();api.UnsupportedEnvelope=RuntimeError;provision=Mock()
        with tempfile.TemporaryDirectory() as folder,patch.object(Path,'read_text',return_value='cpu memory pids'),patch.object(p,'cleanup') as cleanup:
            result=p.run_case('basic',Path(folder),Path(folder),api,provision,65534,0,10**20)
        self.assertEqual(result['missing_controllers'],['cpuset']);self.assertEqual(result['status'],'incompatible')
        provision.assert_not_called();cleanup.assert_not_called();self.assertIsNone(result['cleanup_verified'])

    def test_cleanup_failure_overrides_success_no_host_operations(self):
        api=Mock();provision=Mock(side_effect=SystemExit('fixture'))
        with tempfile.TemporaryDirectory() as folder,patch.object(p,'cleanup',side_effect=RuntimeError('fixture')),patch.object(Path,'read_text',return_value='cpu cpuset memory pids'):
            result=p.run_case('basic',Path(folder),Path(folder),api,provision,65534,0,10**20)
        self.assertEqual(result['status'],'failed');self.assertFalse(result['cleanup_verified'])

    def test_R_layout_small_synthetic_only(self):
        with tempfile.TemporaryDirectory() as folder,patch.object(p.os,'chown'):
            out=Path(folder);p.r_layout(out,65534,65534)
            self.assertEqual(len(list(out.rglob('*'))),11)
            self.assertLess(sum(x.stat().st_size for x in out.rglob('*') if x.is_file()),200)

    def test_workflow_manual_no_secret_install_schedule_or_data_artifact(self):
        text=(ROOT/'.github/workflows/rank-linux-capability-probe.yml').read_text()
        self.assertIn('on:\n  workflow_dispatch:',text)
        for forbidden in ['schedule:','pull_request:','secrets.','apt-get','setup-r','workflow_run:','push:']:
            self.assertNotIn(forbidden,text)
        self.assertIn('persist-credentials: false',text);self.assertIn('timeout-minutes: 8',text)
        self.assertIn('path: ${{ runner.temp }}/rank-capability-report.json',text)
        self.assertNotIn('path: /srv',text)

if __name__=='__main__':unittest.main()
