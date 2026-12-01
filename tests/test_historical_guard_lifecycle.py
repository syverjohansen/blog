"""Real OS process lifecycle, Python children only: no R, fits or draws."""
import json
import os
from pathlib import Path
import signal
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from unittest.mock import patch

from pipelines import historical_xc_benchmark as h


class NestedGuardTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory(prefix='guard-lifecycle-')
        self.root=Path(self.temp.name);self.pids=[]
        # An unrelated session is deliberately alive throughout cancellation.
        self.unrelated=subprocess.Popen([sys.executable,'-c','import time;time.sleep(20)'],start_new_session=True)
    def tearDown(self):
        for pid in self.pids:
            if self.active(pid):
                try:os.kill(pid,signal.SIGKILL)
                except ProcessLookupError:pass
        self.unrelated.kill();self.unrelated.wait(timeout=5);self.temp.cleanup()
    @staticmethod
    def active(pid):
        row=h.process_snapshot().get(pid)
        return row is not None and not row['state'].startswith('Z')
    def command(self,mode):
        grand="import os,time;from pathlib import Path;p=Path("+repr(str(self.root))+ ");(p/'grand.pid').write_text(str(os.getpid()));time.sleep(2);(p/'grand-late.marker').write_text('BAD')"
        child="import os,time,subprocess,sys;from pathlib import Path;p=Path("+repr(str(self.root))+");(p/'child.pid').write_text(str(os.getpid()));(p/'child-scope.txt').write_text(os.environ['NN_GUARD_SCOPE']);subprocess.Popen([sys.executable,'-c',"+repr(grand)+"],start_new_session=True)\nwhile not (p/'grand.pid').exists():time.sleep(.01)\n"
        if mode=='rss':child+="block=bytearray(160*1024**2);block[::4096]=b'x'*(len(block)//4096)\n"
        child+="time.sleep(2);(p/'child-late.marker').write_text('BAD')\n"
        worker=self.root/'worker.py'
        worker.write_text('''import os,sys,time,threading
from pathlib import Path
sys.path.insert(0,sys.argv[1])
from pipelines import historical_xc_benchmark as h
p=Path(sys.argv[2]);(p/'worker.pid').write_text(str(os.getpid()));(p/'worker-scope.txt').write_text(os.environ['NN_GUARD_SCOPE'])
def inner():
 with (p/'inner.log').open('w')as log:
  result=h.run_guarded([sys.executable,'-c',CHILD],log,wall_seconds=10)
 (p/'inner-result.json').write_text(__import__('json').dumps(result))
if MODE=='clean':
 threading.Thread(target=inner).start()
 while not (p/'grand.pid').exists():time.sleep(.01)
 os._exit(0)
else:inner()
'''.replace('CHILD',repr(child)).replace('MODE',repr(mode)))
        return [sys.executable,str(worker),str(h.ROOT),str(self.root)]
    def assert_contained(self):
        for name in ['worker','child','grand']:
            path=self.root/(name+'.pid');self.assertTrue(path.exists(),name+' actually launched')
            pid=int(path.read_text());self.pids.append(pid)
            self.assertFalse(self.active(pid),name+' must not execute after guard returns')
        self.assertIsNone(self.unrelated.poll(),'unrelated user process must remain alive')
        time.sleep(2.1)
        self.assertFalse((self.root/'child-late.marker').exists())
        self.assertFalse((self.root/'grand-late.marker').exists())
    def run_guard(self,mode,**kwargs):
        with (self.root/'outer.log').open('w')as log:
            return h.run_guarded(self.command(mode),log,**kwargs)
    def test_nested_separate_session_timeout_stops_child_and_grandchild(self):
        result=self.run_guard('timeout',wall_seconds=.7)
        self.assertEqual(result['termination_reason'],'parent_wall_timeout');self.assertNotEqual(result['returncode'],0)
        self.assertTrue(result['cleanup']['termination_confirmed']);self.assertTrue(result['cleanup']['direct_child_reaped'])
        self.assertGreaterEqual(result['cleanup']['terminated_descendant_count'],2);self.assert_contained()
    def test_nested_real_RSS_cap_stops_child_and_grandchild(self):
        result=self.run_guard('rss',wall_seconds=5,memory_bytes=128*1024**2)
        self.assertEqual(result['termination_reason'],'monitored_process_tree_RSS_exceeded');self.assertTrue(result['cleanup']['termination_confirmed']);self.assert_contained()
    def check_monitor_exception(self,error):
        original=h.process_tree_rss
        def monitor(pid):
            if (self.root/'grand.pid').exists():raise error
            return original(pid)
        with patch.object(h,'process_tree_rss',side_effect=monitor):
            with self.assertRaises(type(error))as caught:self.run_guard('exception',wall_seconds=5)
        self.assertTrue(caught.exception.guard_cleanup['termination_confirmed']);self.assert_contained()
    def test_nested_monitor_exception_stops_all_owned_sessions(self):self.check_monitor_exception(RuntimeError('injected monitor failure'))
    def test_nested_keyboard_cancellation_stops_all_owned_sessions(self):self.check_monitor_exception(KeyboardInterrupt())
    def test_clean_parent_exit_cannot_leave_registered_stage_active(self):
        result=self.run_guard('clean',wall_seconds=5)
        self.assertEqual(result['returncode'],0)
        self.assertEqual(result['termination_reason'],'descendants_active_after_child_exit')
        self.assertTrue(result['cleanup']['termination_confirmed']);self.assert_contained()
    def test_PID_identity_change_is_never_treated_as_owned_root(self):
        # Pure safety counterexample; no signal is sent to either process.
        known={900001:{'pid':900001,'start':'original','parent':1,'group':900001,'rss':1,'state':'S'}}
        snapshot={900001:{**known[900001],'start':'unrelated later process'},900002:{'pid':900002,'start':'later child','parent':900001,'group':900001,'rss':1,'state':'S'}}
        h.observe_owned(900001,snapshot,known)
        self.assertEqual(set(known),{900001});self.assertEqual(known[900001]['start'],'original')
        self.assertEqual(h.observe_owned(900001,snapshot,{}),{},'unknown root with unrelated parent is never owned')


    def target_command(self,name='must-not-exec.marker'):
        return [sys.executable,'-c',"from pathlib import Path;Path("+repr(str(self.root/name))+").write_text('BAD')"]
    def test_registration_scheduler_pause_blocks_target_then_preserves_one_scope(self):
        original=h.register_guard_child;observed=[]
        def delayed(scope,child):
            observed.append({'scope':str(scope),'pid':child.pid});time.sleep(.35)
            self.assertFalse((self.root/'worker.pid').exists(),'target cannot execute before registration')
            original(scope,child)
            self.assertFalse((self.root/'worker.pid').exists(),'durable record alone is not an ACK')
        with patch.object(h,'register_guard_child',side_effect=delayed):result=self.run_guard('clean',wall_seconds=4)
        self.assertTrue(result['cleanup']['termination_confirmed']);self.assert_contained()
        self.assertEqual(int((self.root/'worker.pid').read_text()),observed[0]['pid'],'exec preserves registered PID');self.assertEqual((self.root/'worker-scope.txt').read_text(),observed[0]['scope']);self.assertEqual((self.root/'child-scope.txt').read_text(),observed[0]['scope'])
    def test_registration_failure_and_cancellation_never_execute_target(self):
        for error in [RuntimeError('injected registration failure'),KeyboardInterrupt()]:
            launched=[]
            def fail(scope,child):launched.append(child.pid);raise error
            with patch.object(h,'register_guard_child',side_effect=fail):
                with (self.root/'registration-error.log').open('w')as log:
                    with self.assertRaises(type(error))as caught:h.run_guarded(self.target_command(),log,wall_seconds=2)
            self.assertTrue(caught.exception.guard_cleanup['termination_confirmed']);self.assertFalse(self.active(launched[0]));self.assertFalse((self.root/'must-not-exec.marker').exists())
    def test_cancellation_after_registration_before_ACK_never_executes_target(self):
        with patch.object(h,'acknowledge_guard_child',side_effect=KeyboardInterrupt()):
            with (self.root/'ack-cancel.log').open('w')as log:
                with self.assertRaises(KeyboardInterrupt)as caught:h.run_guarded(self.target_command(),log,wall_seconds=2)
        self.assertTrue(caught.exception.guard_cleanup['termination_confirmed']);self.assertFalse((self.root/'must-not-exec.marker').exists())
    def test_mismatched_registration_identity_never_ACKs_or_executes_target(self):
        original=h.register_guard_child
        def mismatch(scope,child):
            original(scope,child)
            for path in scope.glob('child-*.json'):
                record=json.loads(path.read_text())
                if record['child']['pid']==child.pid:
                    record['child']['start']='not this bootstrap generation';path.write_text(json.dumps(record))
        with patch.object(h,'register_guard_child',side_effect=mismatch),patch.object(h,'acknowledge_guard_child')as ack:
            with (self.root/'bad-identity.log').open('w')as log:
                with self.assertRaisesRegex(RuntimeError,'ownership registration')as caught:h.run_guarded(self.target_command(),log,wall_seconds=2)
            ack.assert_not_called()
        self.assertTrue(caught.exception.guard_cleanup['termination_confirmed']);self.assertFalse((self.root/'must-not-exec.marker').exists())
    def test_registration_wall_timeout_never_ACKs_expired_launch(self):
        original=h.register_guard_child
        def stalled(scope,child):time.sleep(.35);original(scope,child)
        with patch.object(h,'register_guard_child',side_effect=stalled):
            with (self.root/'launch-timeout.log').open('w')as log:
                with self.assertRaises(TimeoutError)as caught:h.run_guarded(self.target_command(),log,wall_seconds=.15)
        self.assertTrue(caught.exception.guard_cleanup['termination_confirmed']);self.assertFalse((self.root/'must-not-exec.marker').exists())
    def test_malformed_partial_missing_or_extra_ACK_refuses_target(self):
        for payload in [b'',b'BAD',h.GUARD_ACK[:4],h.GUARD_ACK+b'extra']:
            def malformed(fd,deadline):
                if payload:os.write(fd,payload)
            with self.subTest(payload=payload),patch.object(h,'acknowledge_guard_child',side_effect=malformed):
                with (self.root/'bad-ack.log').open('w')as log:result=h.run_guarded(self.target_command(),log,wall_seconds=2)
                self.assertEqual(result['returncode'],125);self.assertTrue(result['cleanup']['termination_confirmed']);self.assertFalse((self.root/'must-not-exec.marker').exists())
    def test_inherited_scope_without_registration_never_silently_detaches(self):
        scope=self.root/'invalid-scope';scope.mkdir(mode=0o700);(scope/'owner.json').write_text(json.dumps({'pid':1,'start':'not this worker'}))
        with patch.dict(os.environ,{'NN_GUARD_SCOPE':str(scope)}),patch.object(h.tempfile,'mkdtemp',side_effect=AssertionError('cannot create detached scope')):
            with self.assertRaisesRegex(RuntimeError,'acknowledged ownership'):h.guard_registry()
    def test_parent_death_or_partial_ACK_before_exec_is_fail_closed(self):
        for mode in ['before_registration','before_ACK','partial_ACK']:
            directory=self.root/mode;directory.mkdir();controller=directory/'controller.py'
            controller.write_text("""import os,sys
from pathlib import Path
from unittest.mock import patch
sys.path.insert(0,sys.argv[1])
from pipelines import historical_xc_benchmark as h
p=Path(sys.argv[2]);mode=sys.argv[3];original=h.register_guard_child
def registration(scope,child):
 (p/'bootstrap.pid').write_text(str(child.pid));(p/'scope.txt').write_text(str(scope))
 if mode=='before_registration':os._exit(0)
 original(scope,child)
def no_ACK(fd,deadline):
 if mode=='partial_ACK':os.write(fd,h.GUARD_ACK[:4])
 os._exit(0)
with patch.object(h,'register_guard_child',side_effect=registration),patch.object(h,'acknowledge_guard_child',side_effect=no_ACK):
 with (p/'controller.log').open('w')as log:h.run_guarded([sys.executable,'-c',"from pathlib import Path;Path("+repr(str(p/'target.marker'))+").write_text('BAD')"],log,wall_seconds=2)
""")
            result=subprocess.run([sys.executable,str(controller),str(h.ROOT),str(directory),mode],capture_output=True,text=True,timeout=5,start_new_session=True)
            self.assertEqual(result.returncode,0,result.stderr);pid=int((directory/'bootstrap.pid').read_text());self.pids.append(pid)
            deadline=time.monotonic()+2
            while self.active(pid)and time.monotonic()<deadline:time.sleep(.01)
            self.assertFalse(self.active(pid),mode+' bootstrap stops on parent EOF');self.assertFalse((directory/'target.marker').exists());self.assertIsNone(self.unrelated.poll())
            scope=Path((directory/'scope.txt').read_text());owner=json.loads((scope/'owner.json').read_text());self.assertNotEqual(owner['pid'],os.getpid());shutil.rmtree(scope) #only this dead test controller's private scope


if __name__=='__main__':unittest.main()
