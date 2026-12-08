"""No kernel provisioning/probe: fake control plane and ordinary safe child only."""
import io
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import patch, Mock
from pipelines import rank_linux_envelope as e


class Fake:
    def __init__(self):
        self.fd=42;self.config={'cpu':0};self.cleaned=0;self.checks=0
    def check(self,**kw):self.checks+=1
    def read(self,name):return 'populated 0' if name=='cgroup.events' else ''
    def child_setup(self):raise AssertionError('fake setup must never execute')
    def cleanup(self):self.cleaned+=1;return {'cleanup_verified_empty':True}
    def stats(self):return {'memory_peak_bytes':12345}


class Envelope(unittest.TestCase):
    def test_unsupported_platform_before_metadata_or_process(self):
        with patch.object(e.sys,'platform','darwin'),patch.object(e.os,'open') as opened,patch.object(e.subprocess,'Popen') as launched:
            with self.assertRaises(e.UnsupportedEnvelope):e.LinuxEnvelope.from_file('/never','a'*64)
            opened.assert_not_called();launched.assert_not_called()

    def test_unprivileged_linux_before_metadata(self):
        with patch.object(e.sys,'platform','linux'),patch.object(e.os,'geteuid',return_value=501),patch.object(e.os,'open') as opened:
            with self.assertRaises(e.UnsupportedEnvelope):e.LinuxEnvelope.from_file('/never','a'*64)
            opened.assert_not_called()

    def test_exact_old_exploit_commands_cannot_start_without_envelope(self):
        for text in ["import os,time;os.setsid();time.sleep(5)","open('huge','wb').write(b'x'*2097152)"]:
            with patch.object(e.subprocess,'Popen') as launched:
                with self.assertRaises(e.UnsupportedEnvelope):e.run_phase([sys.executable,'-c',text],io.BytesIO(),None,{},deadline=time.monotonic()+1)
                launched.assert_not_called()

    def test_early_parent_exit_still_cleans_group_and_kernel_peak(self):
        backend=Fake();child=Mock();child.poll.return_value=0;child.wait.return_value=0
        with patch.object(e.subprocess,'Popen',return_value=child) as launched:
            result=e.run_phase(['synthetic'],io.BytesIO(),backend,{},deadline=time.monotonic()+1)
        self.assertEqual(backend.cleaned,1)
        self.assertTrue(result['cleanup_verified_empty']);self.assertEqual(result['kernel_stats']['memory_peak_bytes'],12345)
        self.assertEqual(launched.call_args.kwargs['pass_fds'],(42,))
        self.assertEqual(result['kernel_limits']['pids.max'],1)
        self.assertTrue(result['peaks_are_kernel_accounted_not_sampled'])

    def test_cleanup_failure_not_retried_or_reported_empty(self):
        backend=Fake();backend.cleanup=Mock(side_effect=e.CleanupFailure('still populated'))
        child=Mock();child.poll.return_value=0
        with patch.object(e.subprocess,'Popen',return_value=child):
            with self.assertRaises(e.CleanupFailure):e.run_phase(['synthetic'],io.BytesIO(),backend,{},deadline=time.monotonic()+1)
        backend.cleanup.assert_called_once()

    def test_cleanup_failure_survives_wait_timeout_and_receipt_is_false(self):
        from pipelines.paired_rank_one_event import control_outcome
        for during_monitor in (False, True):
            with self.subTest(during_monitor=during_monitor):
                backend=Fake()
                backend.cleanup=Mock(side_effect=e.CleanupFailure('still populated'))
                if during_monitor:
                    backend.check=Mock(side_effect=[None, RuntimeError('monitor failed')])
                child=Mock();child.poll.return_value=None if during_monitor else 0
                child.wait.side_effect=subprocess.TimeoutExpired(['synthetic'],3)
                with patch.object(e.subprocess,'Popen',return_value=child):
                    try:e.run_phase(['synthetic'],io.BytesIO(),backend,{},deadline=time.monotonic()+1)
                    except e.CleanupFailure as error:
                        with tempfile.TemporaryDirectory() as directory:
                            marker=Path(directory)/'terminal'
                            marker.write_bytes(b'');marker.chmod(0o600)
                            real_fstat=os.fstat
                            def controller_stat(fd):
                                values=list(real_fstat(fd));values[4]=0
                                return os.stat_result(values)
                            with patch.object(os,'fstat',side_effect=controller_stat):
                                control_outcome(marker,'failed_no_retry',False if isinstance(error,e.CleanupFailure) else None)
                            self.assertIn(b'"cleanup_verified":false',marker.read_bytes())
                    else:self.fail('cleanup failure must remain primary')
                backend.cleanup.assert_called_once()
                child.wait.assert_called_once_with(timeout=3)

    def test_launch_failure_checks_group_even_before_child_handle(self):
        backend=Fake()
        with patch.object(e.subprocess,'Popen',side_effect=OSError('exec failed')):
            with self.assertRaises(OSError):e.run_phase(['synthetic'],io.BytesIO(),backend,{},deadline=time.monotonic()+1)
        self.assertEqual(backend.cleaned,1)

    def test_deadline_always_kills_backend_not_process_group(self):
        backend=Fake();child=Mock();child.poll.return_value=None;child.wait.return_value=-9
        with patch.object(e.subprocess,'Popen',return_value=child),patch.object(e.time,'monotonic',side_effect=[0,0,2,2]):
            result=e.run_phase(['synthetic'],io.BytesIO(),backend,{},deadline=1)
        self.assertEqual(result['termination_reason'],'shared_wall_deadline');self.assertEqual(backend.cleaned,1)

    def test_multithreaded_controller_rejected_before_launch(self):
        with patch.object(e.threading,'active_count',return_value=2),patch.object(e.subprocess,'Popen') as launched:
            with self.assertRaises(e.UnsupportedEnvelope):e.run_phase([],io.BytesIO(),Fake(),{},deadline=time.monotonic()+1)
            launched.assert_not_called()

    def test_cleanup_membership_uses_both_kernel_interfaces(self):
        obj=object.__new__(e.LinuxEnvelope);obj.write=Mock()
        obj.read=Mock(side_effect=lambda name:'populated 0' if name=='cgroup.events' else '')
        self.assertTrue(obj.cleanup()['cleanup_verified_empty']);obj.write.assert_called_once_with('cgroup.kill',b'1')
        obj.read=Mock(side_effect=OSError('unavailable'))
        with self.assertRaises(e.CleanupFailure):obj.cleanup()

    def test_output_bound_and_mount_metadata(self):
        self.assertEqual(e.INODES,16);self.assertLessEqual(e.INODES*e.FILE_SIZE+65536,e.OUTPUT)
        m=e.mounts('21 1 0:9 / /srv/private rw - tmpfs tmpfs rw,size=131072k,nr_inodes=16')[0]
        self.assertEqual((m['id'],m['fstype'],m['path']),(21,'tmpfs','/srv/private'))

    def test_sticky_or_worker_owned_ancestors_rejected(self):
        fake=Mock(st_mode=0o41777,st_uid=0)
        with patch.object(Path,'resolve',lambda self:self),patch.object(Path,'lstat',return_value=fake):
            with self.assertRaises(e.UnsupportedEnvelope):e.trusted_root_path('/tmp/leaf')
        fake.st_mode=0o40755;fake.st_uid=501
        with patch.object(Path,'resolve',lambda self:self),patch.object(Path,'lstat',return_value=fake):
            with self.assertRaises(e.UnsupportedEnvelope):e.trusted_root_path('/srv/leaf')

    def test_child_setup_order_no_real_syscalls(self):
        from contextlib import ExitStack
        backend=object.__new__(e.LinuxEnvelope);backend.fd=42;backend.abi=3
        backend.config={'cpu':2,'worker_uid':1001,'worker_gid':1001};backend.output=Path('/srv/private')
        order=[];backend.write=lambda *a:order.append('join')
        with ExitStack() as stack:
            for owner,name,label in [(e.resource,'setrlimit','fsize'),(e.os,'sched_setaffinity','cpu'),
                    (e.os,'setgroups','groups'),(e.os,'setresgid','gid'),(e.os,'setresuid','uid'),
                    (e,'restrict_files','landlock'),(e,'restrict_syscalls','seccomp'),(e.os,'close','close')]:
                stack.enter_context(patch.object(owner,name,create=True,side_effect=lambda *a,label=label:order.append(label)))
            libc=Mock();libc.prctl.return_value=0
            stack.enter_context(patch.object(e.ctypes,'CDLL',return_value=libc))
            backend.child_setup()
        self.assertEqual(order,['join','fsize','cpu','groups','gid','uid','landlock','seccomp','close'])
        libc.prctl.assert_called_once_with(38,1,0,0,0)

    def test_false_cleanup_receipt_is_failure(self):
        backend=Fake();backend.cleanup=Mock(return_value={'cleanup_verified_empty':False})
        child=Mock();child.poll.return_value=0
        with patch.object(e.subprocess,'Popen',return_value=child):
            with self.assertRaises(e.CleanupFailure):e.run_phase([],io.BytesIO(),backend,{},deadline=time.monotonic()+1)
        backend.cleanup.assert_called_once()

    def test_safe_ordinary_child_is_not_a_kernel_capability_claim(self):
        answer=subprocess.run([sys.executable,'-B','-c','print("ordinary fixture")'],capture_output=True,timeout=3,check=True)
        self.assertEqual(answer.stdout,b'ordinary fixture\n')

if __name__=='__main__':unittest.main()
