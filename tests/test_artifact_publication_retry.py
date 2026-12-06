import json,os,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import artifact_publication_retry as m
try: from .artifact_retry_fixture import receipt
except ImportError: from artifact_retry_fixture import receipt

class RetryTests(unittest.TestCase):
    def run_case(self,mode):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);seed=root/'seed';remote=root/'origin.git';worker=root/'worker'
            def git(cwd,*args):return subprocess.check_output(['git','-C',str(cwd),*args],stderr=subprocess.DEVNULL).decode().strip()
            seed.mkdir();git(seed,'init','-b','main');git(seed,'config','user.name','Fixture');git(seed,'config','user.email','fixture@example.invalid')
            (seed/'unchanged.json').write_text('{}');(seed/'source.py').write_text('accepted');git(seed,'add','.');git(seed,'commit','-m','base');git(seed,'commit','--allow-empty','-m','second base');subprocess.run(['git','clone','--bare',str(seed),str(remote)],check=True,capture_output=True)
            subprocess.run(['git','clone',str(remote),str(worker)],check=True,capture_output=True);git(worker,'config','user.name','Fixture');git(worker,'config','user.email','fixture@example.invalid')
            git(worker,'switch','-c','feature');(worker/'source.py').write_text('UNMERGED');git(worker,'add','.');git(worker,'commit','-m','source')
            path='output.json';(worker/path).write_text('{"validated":true}');paths=[path,'unchanged.json','absent.json',m.INDEX,'static/data/models/run-evidence/fixture/model-run-evidence.json','static/data/models/run-evidence/fixture/model_run_evidence.schema.json']
            (worker/paths[-1]).parent.mkdir(parents=True,exist_ok=True);(worker/paths[-1]).write_text('{}')
            proof,sha=receipt(worker,paths,'fixture')
            if mode=='tamper':(worker/path).write_text('{"changed":true}')
            if mode=='proof':(worker/paths[-2]).write_text('{}')
            if mode in ('wrong_run','wrong_date','wrong_source'):
                manifest=worker/paths[-2];value=json.loads(manifest.read_text())
                if mode=='wrong_run':value['run_id']='other'
                elif mode=='wrong_date':value['invocation']['logical_date']='1999-01-01'
                else:value['invocation']['ski_revision']='d'*40
                manifest.write_text(json.dumps(value))
                # Even a self-consistent new inventory/index cannot replace source/date/run authority.
                import hashlib
                data=json.loads(proof.read_text());index=json.loads((worker/m.INDEX).read_text());index['entries'][0]['manifest_sha256']=hashlib.sha256(manifest.read_bytes()).hexdigest();(worker/m.INDEX).write_text(json.dumps(index))
                for name in (paths[-2],m.INDEX):data['inventory'][name]=hashlib.sha256((worker/name).read_bytes()).hexdigest()
                proof.write_text(json.dumps(data));sha=hashlib.sha256(proof.read_bytes()).hexdigest()
            if mode=='binding':
                data=json.loads(proof.read_text());data['logical_date']='1999-01-01';proof.write_text(json.dumps(data))
            git(worker,'add','.');git(worker,'commit','-m','artifact');artifact=git(worker,'rev-parse','HEAD')
            if mode=='hook':
                hook=remote/'hooks/pre-receive';hook.write_text('#!/bin/sh\nenv -u GIT_QUARANTINE_PATH -u GIT_OBJECT_DIRECTORY -u GIT_ALTERNATE_OBJECT_DIRECTORIES git --git-dir=. update-ref refs/heads/main "$(cat policy-next)"\necho policy-denied >&2\nexit 1\n');hook.chmod(0o755)
            original_index=(worker/'.git/index').read_bytes();original_head=git(worker,'rev-parse','HEAD')
            real=m.git;pushes=[]
            def wrapped(repo,*args,**kwargs):
                if args[0]=='push':
                    pushes.append(args)
                    if mode=='rewind':
                        git(remote,'update-ref','refs/heads/main',git(remote,'rev-parse','main^'))
                        return subprocess.CompletedProcess(args,1,b'',b' ! [rejected] HEAD -> main (non-fast-forward)')
                    if mode=='always' or len(pushes)==1:
                        if mode=='absent':(seed/'absent.json').write_text('{}')
                        elif mode=='unchanged':(seed/'unchanged.json').write_text('{"conflict":true}')
                        elif mode=='conflict':(seed/path).write_text('{"conflict":true}')
                        else:(seed/'concurrent.txt').write_text(str(len(pushes)))
                        git(seed,'add','.');git(seed,'commit','-m','concurrent');
                        if mode=='hook':
                            new=git(seed,'rev-parse','HEAD');git(remote,'fetch',str(seed),new);(remote/'policy-next').write_text(new)
                        else:git(seed,'push',str(remote),'HEAD:main')
                return real(repo,*args,**kwargs)
            with patch.object(m,'git',side_effect=wrapped):
                if mode in ('always','conflict','unchanged','tamper','proof','binding','hook','absent','wrong_run','wrong_date','wrong_source','rewind'):
                    with self.assertRaises((ValueError,RuntimeError)):m.publish(worker,artifact,paths,'fixture',receipt=proof,receipt_sha256=sha)
                else:self.assertEqual(2,m.publish(worker,artifact,paths,'fixture',receipt=proof,receipt_sha256=sha)['attempts'])
            self.assertEqual(original_index,(worker/'.git/index').read_bytes());self.assertEqual(original_head,git(worker,'rev-parse','HEAD'))
            self.assertEqual('accepted',git(remote,'show','main:source.py'))
            self.assertLessEqual(len(pushes),3)
            if mode in ('hook','rewind'):self.assertEqual(1,len(pushes))
            if mode=='success':self.assertEqual('{"validated":true}',git(remote,'show','main:'+path))
    def test_concurrent_main_advance_recovers_without_source_or_index_mutation(self):self.run_case('success')
    def test_policy_rejection_never_retries_even_when_main_advances(self):self.run_case('hook')
    def test_tampered_output_rejects_before_push(self):self.run_case('tamper')
    def test_tampered_proof_rejects_before_push(self):self.run_case('proof')
    def test_changed_receipt_rejects_before_push(self):self.run_case('binding')
    def test_explicit_absent_output_cannot_appear_on_retry(self):self.run_case('absent')
    def test_unchanged_output_conflict_hard_fails(self):self.run_case('unchanged')
    def test_content_conflict_hard_fails(self):self.run_case('conflict')
    def test_retry_bound_terminates(self):self.run_case('always')
    def test_index_preserves_concurrent_entries_and_rejects_collision(self):
        def raw(rows):return json.dumps({'schema_id':'nordicnumbers.model-run-evidence-index/v1','entries':rows}).encode()
        row={'run_id':'new','hash':'a'};other={'run_id':'other','hash':'b'}
        result=json.loads(m.merge_index(raw([]),raw([row]),raw([other]),'new'));self.assertEqual([other,row],result['entries'])
        with self.assertRaises(ValueError):m.merge_index(raw([]),raw([row]),raw([{'run_id':'new','hash':'conflict'}]),'new')

    def test_self_consistent_wrong_proof_bindings_reject(self):
        for mode in ('wrong_run','wrong_date','wrong_source'):
            with self.subTest(mode=mode):self.run_case(mode)

    def test_remote_rewind_never_retries(self):self.run_case('rewind')
