import json,os,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import artifact_publication_retry as m

class RetryTests(unittest.TestCase):
    def run_case(self,mode):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);seed=root/'seed';remote=root/'origin.git';worker=root/'worker'
            def git(cwd,*args):return subprocess.check_output(['git','-C',str(cwd),*args],stderr=subprocess.DEVNULL).decode().strip()
            seed.mkdir();git(seed,'init','-b','main');git(seed,'config','user.name','Fixture');git(seed,'config','user.email','fixture@example.invalid')
            (seed/'source.py').write_text('accepted');git(seed,'add','.');git(seed,'commit','-m','base');subprocess.run(['git','clone','--bare',str(seed),str(remote)],check=True,capture_output=True)
            subprocess.run(['git','clone',str(remote),str(worker)],check=True,capture_output=True);git(worker,'config','user.name','Fixture');git(worker,'config','user.email','fixture@example.invalid')
            git(worker,'switch','-c','feature');(worker/'source.py').write_text('UNMERGED');git(worker,'add','.');git(worker,'commit','-m','source')
            path='output.json';(worker/path).write_text('{"validated":true}');git(worker,'add',path);git(worker,'commit','-m','artifact');artifact=git(worker,'rev-parse','HEAD')
            original_index=(worker/'.git/index').read_bytes();original_head=git(worker,'rev-parse','HEAD')
            real=m.git;pushes=[]
            def wrapped(repo,*args,**kwargs):
                if args[0]=='push':
                    pushes.append(args)
                    if mode=='always' or len(pushes)==1:
                        if mode=='conflict':(seed/path).write_text('{"conflict":true}')
                        else:(seed/'concurrent.txt').write_text(str(len(pushes)))
                        git(seed,'add','.');git(seed,'commit','-m','concurrent');git(seed,'push',str(remote),'HEAD:main')
                return real(repo,*args,**kwargs)
            with patch.object(m,'git',side_effect=wrapped):
                if mode in ('always','conflict'):
                    with self.assertRaises((ValueError,RuntimeError)):m.publish(worker,artifact,[path],'fixture')
                else:self.assertEqual(2,m.publish(worker,artifact,[path],'fixture')['attempts'])
            self.assertEqual(original_index,(worker/'.git/index').read_bytes());self.assertEqual(original_head,git(worker,'rev-parse','HEAD'))
            self.assertEqual('accepted',git(remote,'show','main:source.py'))
            self.assertLessEqual(len(pushes),3)
            if mode=='success':self.assertEqual('{"validated":true}',git(remote,'show','main:'+path))
    def test_concurrent_main_advance_recovers_without_source_or_index_mutation(self):self.run_case('success')
    def test_content_conflict_hard_fails(self):self.run_case('conflict')
    def test_retry_bound_terminates(self):self.run_case('always')
    def test_index_preserves_concurrent_entries_and_rejects_collision(self):
        def raw(rows):return json.dumps({'schema_id':'nordicnumbers.model-run-evidence-index/v1','entries':rows}).encode()
        row={'run_id':'new','hash':'a'};other={'run_id':'other','hash':'b'}
        result=json.loads(m.merge_index(raw([]),raw([row]),raw([other]),'new'));self.assertEqual([other,row],result['entries'])
        with self.assertRaises(ValueError):m.merge_index(raw([]),raw([row]),raw([{'run_id':'new','hash':'conflict'}]),'new')
