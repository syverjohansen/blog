"""Real OS process lifecycle, Python children only: no R, fits or draws."""
import json
import os
from pathlib import Path
import signal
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
        child="import os,time,subprocess,sys;from pathlib import Path;p=Path("+repr(str(self.root))+");(p/'child.pid').write_text(str(os.getpid()));subprocess.Popen([sys.executable,'-c',"+repr(grand)+"],start_new_session=True)\nwhile not (p/'grand.pid').exists():time.sleep(.01)\n"
        if mode=='rss':child+="block=bytearray(160*1024**2);block[::4096]=b'x'*(len(block)//4096)\n"
        child+="time.sleep(2);(p/'child-late.marker').write_text('BAD')\n"
        worker=self.root/'worker.py'
        worker.write_text('''import os,sys,time,threading
from pathlib import Path
sys.path.insert(0,sys.argv[1])
from pipelines import historical_xc_benchmark as h
p=Path(sys.argv[2]);(p/'worker.pid').write_text(str(os.getpid()))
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


if __name__=='__main__':unittest.main()
