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
        self.assertEqual(result['status'],'incompatible');self.assertFalse(result['cleanup_verified'])
        self.assertEqual(result['cleanup_status'],'unowned_partial_setup_HOLD_no_cleanup')
        self.assertEqual(result['error_type'],'SystemExit');cleanup.assert_not_called();api.run_phase.assert_not_called()

    def test_missing_controller_is_reported_without_provision_or_cleanup(self):
        api=Mock();api.UnsupportedEnvelope=RuntimeError;provision=Mock()
        with tempfile.TemporaryDirectory() as folder,patch.object(Path,'read_text',return_value='cpu memory pids'),patch.object(p,'cleanup') as cleanup:
            result=p.run_case('basic',Path(folder),Path(folder),api,provision,65534,0,10**20)
        self.assertEqual(result['missing_controllers'],['cpuset']);self.assertEqual(result['status'],'incompatible')
        provision.assert_not_called();cleanup.assert_not_called();self.assertIsNone(result['cleanup_verified'])

    def test_cleanup_failure_overrides_success_no_host_operations(self):
        api=Mock();api.LinuxEnvelope.from_file.side_effect=RuntimeError('fixture backend unavailable')
        provision=Mock()
        with tempfile.TemporaryDirectory() as folder,patch.object(p,'acquire_resources',return_value={'config_sha256':'a'*64}), \
             patch.object(p,'cleanup',side_effect=RuntimeError('fixture')) as cleanup, \
             patch.object(Path,'read_text',return_value='cpu cpuset memory pids'):
            result=p.run_case('basic',Path(folder),Path(folder),api,provision,65534,0,10**20)
        self.assertEqual(result['status'],'failed');self.assertFalse(result['cleanup_verified']);cleanup.assert_called_once()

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


class TrustAndOwnership(unittest.TestCase):
    def release_args(self,approved='a'*40):
        return ['--execute-synthetic','--run-label','123-1','--source-revision','a'*40,
          '--claimed-revision','a'*40,'--approved-revision',approved,'--ref','refs/heads/main',
          '--workflow-ref','syverjohansen/blog/.github/workflows/rank-linux-capability-probe.yml@refs/heads/main',
          '--repository','syverjohansen/blog']

    def test_matching_caller_revision_unapproved_rejects_before_privileged_work(self):
        for approved in ['', 'b'*40]:
            with patch.object(p.sys,'platform','linux'),patch.object(p.os,'geteuid',return_value=0), \
                 patch.object(p,'authenticate') as auth,patch.object(p,'stage_sources') as stage,patch.object(p,'load') as load:
                with self.assertRaises(ValueError):p.main(self.release_args(approved))
                auth.assert_not_called();stage.assert_not_called();load.assert_not_called()

    def test_exact_external_approval_and_main_context_required(self):
        sha='a'*40;workflow='syverjohansen/blog/.github/workflows/rank-linux-capability-probe.yml@refs/heads/main'
        p.release_gate(sha,sha,sha,'refs/heads/main',workflow,'syverjohansen/blog')
        for ref,wf,repo in [('refs/heads/other',workflow,'syverjohansen/blog'),
                           ('refs/heads/main',workflow.replace('@refs/heads/main','@refs/heads/other'),'syverjohansen/blog'),
                           ('refs/heads/main',workflow,'fork/blog')]:
            with self.assertRaises(ValueError):p.release_gate(sha,sha,sha,ref,wf,repo)

    def test_untrusted_ancestry_zero_stage_write_or_import(self):
        with patch.object(p.sys,'platform','linux'),patch.object(p.os,'geteuid',return_value=0), \
             patch.object(p.os,'umask'),patch.object(p,'authenticate'), \
             patch.object(p,'protected_directory',side_effect=ValueError('untrusted ancestor')) as check, \
             patch.object(p,'stage_sources') as stage,patch.object(p,'load') as load,patch.object(Path,'mkdir') as mkdir, \
             patch.object(Path,'write_bytes') as write:
            with self.assertRaises(ValueError):p.main(self.release_args())
            check.assert_called_once_with(Path('/srv'));stage.assert_not_called();load.assert_not_called()
            mkdir.assert_not_called();write.assert_not_called()

    def test_staging_itself_checks_ancestor_before_exclusive_creation(self):
        with patch.object(p,'protected_directory',side_effect=ValueError('unsafe')) as check, \
             patch.object(p,'new_directory') as mkdir,patch.object(Path,'write_bytes') as write,patch.object(p,'load') as load:
            with self.assertRaises(ValueError):p.stage_sources(Path('/source'),'123-1')
            check.assert_called_once_with(Path('/srv'));mkdir.assert_not_called();write.assert_not_called();load.assert_not_called()

    def test_symlink_writable_or_nonroot_ancestor_rejected_before_open(self):
        for mode,uid in [(0o120777,0),(0o40777,0),(0o40755,501)]:
            with patch.object(Path,'lstat',return_value=Mock(st_mode=mode,st_uid=uid)),patch.object(p.os,'open') as opened:
                with self.assertRaises(ValueError):p.protected_directory(Path('/srv'))
                opened.assert_not_called()

    def test_exclusive_creation_is_fd_relative_and_collision_stops(self):
        with patch.object(p,'protected_directory'),patch.object(p.os,'open',return_value=42), \
             patch.object(p.os,'close'),patch.object(p.os,'mkdir',side_effect=FileExistsError) as mkdir:
            with self.assertRaises(FileExistsError):p.new_directory(Path('/srv'),'fixed')
            mkdir.assert_called_once_with('fixed',0o755,dir_fd=42)

    def test_staged_verification_must_precede_executable_import(self):
        with patch.object(p,'verify_staged',side_effect=ValueError('changed bytes/inode')) as verify,patch.object(p,'load') as load:
            with self.assertRaises(ValueError):p.load_staged(Path('/stage'),'module.py','test',{'module.py':{'inode':1}})
            verify.assert_called_once();load.assert_not_called()

    def test_real_staged_small_bytes_and_inode_controls_with_uid_only_mocked(self):
        with tempfile.TemporaryDirectory() as folder:
            path=Path(folder)/'source.py';path.write_bytes(b'pass\n');path.chmod(0o644);st=path.stat()
            pin={'device':st.st_dev,'inode':st.st_ino,'sha256':p.digest(path.read_bytes())}
            real_fstat=p.os.fstat
            def root_stat(fd):
                values=list(real_fstat(fd));values[4]=0;return p.os.stat_result(values)
            with patch.object(p,'protected_directory'),patch.object(p.os,'fstat',side_effect=root_stat):
                p.verify_staged(path,pin)
                with self.assertRaises(ValueError):p.verify_staged(path,{**pin,'inode':st.st_ino+1})
                with self.assertRaises(ValueError):p.verify_staged(path,{**pin,'sha256':'0'*64})

    def test_successful_receipt_acquires_exact_directory_and_mount_identities(self):
        cg={'device':1,'inode':2,'uid':0,'mode':0o755};out={'device':3,'inode':4,'uid':65534,'mode':0o700}
        state={'device':5,'inode':6,'uid':0,'mode':0o700}
        with tempfile.TemporaryDirectory() as folder:
            config=Path(folder)/'config.json'
            value={'cgroup':'/group','output':'/output','state_directory':'/state','worker_uid':65534,
                   'cgroup_dev':1,'cgroup_ino':2,'output_dev':3,'output_ino':4,'output_mount_id':7}
            config.write_text(json.dumps(value));config.chmod(0o644)
            real=p.os.fstat
            def root_stat(fd):
                values=list(real(fd));values[4]=0;return p.os.stat_result(values)
            with patch.object(p,'protected_directory',return_value=state),patch.object(p.os,'fstat',side_effect=root_stat), \
                 patch.object(p,'identity',side_effect=lambda path,uid:cg if str(path)=='/group' else out),patch.object(p,'output_mount_id',return_value=7):
                acquired=p.acquire_resources(Path('/group'),Path('/output'),Path('/state'),config,65534)
                self.assertEqual(acquired['cgroup'],cg);self.assertEqual(acquired['mount_id'],7)
                for key,bad in [('output_ino',99),('output_mount_id',8),('cgroup','/other')]:
                    config.write_text(json.dumps({**value,key:bad}))
                    with self.assertRaises(ValueError):p.acquire_resources(Path('/group'),Path('/output'),Path('/state'),config,65534)

    def test_no_acquisition_receipt_no_cleanup_actions(self):
        backend=Mock()
        with patch.object(p.subprocess,'run') as run,patch.object(Path,'write_text') as write:
            with self.assertRaises(RuntimeError):p.cleanup(Path('/group'),Path('/output'),None,backend)
            run.assert_not_called();write.assert_not_called();backend.cleanup.assert_not_called()

    def test_changed_acquired_object_or_mount_blocks_kill_and_unmount(self):
        cg={'device':1,'inode':2,'uid':0,'mode':0o755};out={'device':3,'inode':4,'uid':65534,'mode':0o700}
        receipt={'cgroup':cg,'output':out,'mount_id':7}
        for wrong_inode,actual_mount in [(True,7),(False,8)]:
            backend=Mock()
            def ident(path,uid):return ({**cg,'inode':99} if wrong_inode else cg) if str(path)=='/group' else out
            with patch.object(p,'protected_directory'),patch.object(p,'identity',side_effect=ident), \
                 patch.object(p,'output_mount_id',return_value=actual_mount),patch.object(p.subprocess,'run') as run:
                with self.assertRaises(RuntimeError):p.cleanup(Path('/group'),Path('/output'),receipt,backend)
                run.assert_not_called();backend.cleanup.assert_not_called()

    def test_cleanup_removes_only_acquired_group_retains_underlying_mountpoint(self):
        cg={'device':1,'inode':2,'uid':0,'mode':0o755};out={'device':3,'inode':4,'uid':65534,'mode':0o700};backend=Mock()
        with patch.object(p,'protected_directory'),patch.object(p,'identity',side_effect=lambda path,uid:cg if str(path)=='/group' else out), \
             patch.object(p,'output_mount_id',return_value=7),patch.object(p.subprocess,'run') as run,patch.object(Path,'rmdir',autospec=True) as rmdir:
            p.cleanup(Path('/group'),Path('/output'),{'cgroup':cg,'output':out,'mount_id':7},backend)
            backend.cleanup.assert_called_once();run.assert_called_once_with(['/usr/bin/umount','/output'],check=True,timeout=5)
            rmdir.assert_called_once_with(Path('/group'))

    def test_workflow_declares_external_gate_all_privileged_steps_gated(self):
        text=(ROOT/'.github/workflows/rank-linux-capability-probe.yml').read_text()
        self.assertIn('environment: rank-linux-probe',text)
        self.assertIn('vars.RANK_PROBE_APPROVED_SHA',text)
        self.assertIn("github.ref == 'refs/heads/main'",text)
        self.assertIn('--check-release',text)
        self.assertEqual(text.count("if: always() && steps.release.outcome == 'success'"),2)
        self.assertNotIn('inputs.approved',text)

if __name__=='__main__':unittest.main()
