"""Real local bare-Git publication boundaries; synthetic bytes, no ratings or networks."""
import hashlib
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch
from pipelines import biathlon_publication_retry as m


def write(path, data):
    path.parent.mkdir(parents=True, exist_ok=True);path.write_text(data)


def dump(path, obj):
    write(path, json.dumps(obj))


def git(root, *args):
    return subprocess.check_output(['git','-C',str(root),*map(str,args)],stderr=subprocess.DEVNULL).decode().strip()


def target(relative):
    _,policy,name=relative.split('/')
    return m.BIO+{'individual':'excel365/','relay':'relay/excel365/','identity':''}[policy]+name


def results(root, evidence, as_of='2026-12-06', included=None):
    artifacts=[]
    for i,relative in enumerate(sorted(m.promotion_paths() if included is None else included)):
        data='fixture\n'+('before\n' if i==0 else 'after\n')
        write(evidence/'promotion_bundle'/relative,data);write(root/target(relative),data)
        artifacts.append({'file':relative,'sha256':hashlib.sha256(data.encode()).hexdigest(),'bytes':len(data.encode()),'rows':1})
    core={'schema_version':'nordicnumbers.biathlon-results-update/v1','status':'applied','as_of':as_of,'application':{'status':'passed','performed':True},'publication':{'status':'disabled'},'season_id':'2627','race_ids':['SYNTHETIC-RACE'],'target_count':len(artifacts),
          'stages':{k:'passed' for k in ('gap_audit','capture_final_results','adapt_additive_results','rebuild_derived_artifacts','apply_promotion')}}
    core['stages']['build_promotion_bundle']='promotion_candidate'
    dump(evidence/'report.json',core)
    dump(evidence/'promotion_bundle/promotion_report.json',{'schema_version':m.PROMOTION,'status':'promotion_candidate','apply_ready':True,'publication':{'status':'disabled'},'application':{'status':'disabled','performed':False},'race_ids':core['race_ids'],'season_id':'2627','target_count':len(artifacts),'artifacts':artifacts})


class PublicationTests(unittest.TestCase):
    def case(self,mode,role='ski-results'):
        with tempfile.TemporaryDirectory() as directory:
            tmp=Path(directory);seed=tmp/'seed';root=tmp/'worker';remote=tmp/'origin.git';seed.mkdir()
            git(seed,'init','-b','main');git(seed,'config','user.name','Fixture');git(seed,'config','user.email','fixture@example.invalid')
            if role=='ski-results':
                for relative in m.promotion_paths():
                    if mode not in ('first-checkpoints','individual-first-checkpoints') or not relative.endswith('/rating_append_checkpoint.json'):
                        write(seed/target(relative),'fixture\nbefore\n')
                unchanged=target(sorted(m.promotion_paths())[0]);absent=m.BIO+'excel365/absent.csv';changed=target(sorted(m.promotion_paths())[1])
            else:
                unchanged=m.SITE+'M/seasons.json';changed=m.SITE+'M/2027/summary.json';absent=m.SITE+'absent.json'
                write(seed/unchanged,'{}');write(seed/changed,'{"old":1}');write(seed/(m.SITE+'M/2027/deleted.json'),'{}')
            write(seed/'source.py','accepted');git(seed,'add','.');git(seed,'commit','-m','base');git(seed,'commit','--allow-empty','-m','second')
            subprocess.run(['git','clone','--bare',str(seed),str(remote)],capture_output=True,check=True)
            subprocess.run(['git','clone',str(remote),str(root)],capture_output=True,check=True)
            git(root,'config','user.name','Fixture');git(root,'config','user.email','fixture@example.invalid')
            git(root,'switch','-c','feature');write(root/'source.py','UNMERGED SOURCE');git(root,'add','.');git(root,'commit','-m','source')
            source=git(root,'rev-parse','HEAD');receipt=tmp/'seal.json';evidence=tmp/'evidence'
            if role=='ski-results':
                included = (m.promotion_paths()-m.optional_team_paths() if mode in ('individual-only','individual-first-checkpoints')
                            else m.promotion_paths())
                results(root,evidence,included=included);digest=m.seal(root,role,source,'2026-12-06','123:1',receipt,evidence=evidence)
                if mode in ('first-checkpoints','individual-first-checkpoints'):
                    inventory=json.loads(receipt.read_text())['inventory']
                    for directory in ('excel365','relay/excel365'):
                        self.assertIsNone(inventory[m.BIO+directory+'/rating_append_checkpoint.json']['before'])
                        self.assertIsNotNone(inventory[m.BIO+directory+'/rating_append_checkpoint.json']['after'])
            else:
                candidate=tmp/'candidate';write(candidate/'M/seasons.json','{}');write(candidate/'M/2027/summary.json','{"new":1}')
                digest=m.seal(root,role,source,'2026-12-06','123:1',receipt,candidate=candidate,season='2027',ski_sha='a'*40)
                (root/(m.SITE+'M/2027/deleted.json')).unlink();write(root/changed,'{"new":1}')
            if mode=='tamper':write(root/changed,'CORRUPT')
            if mode=='proof':write(evidence/'report.json','{}')
            if mode=='receipt':write(receipt,'{}')
            # The helper never commits this staged source or mutates the runtime index/HEAD.
            write(root/'staged.py','private runtime staging');git(root,'add','staged.py')
            index=(root/'.git/index').read_bytes();head=git(root,'rev-parse','HEAD');calls=[];real=m.git
            hook=remote/'hooks/pre-receive'
            if mode in ('cas','policy','rewind','bound'):
                hook.write_text('#!/bin/sh\nif test -f next; then\n next=$(cat next); rm next\n env -u GIT_QUARANTINE_PATH -u GIT_OBJECT_DIRECTORY -u GIT_ALTERNATE_OBJECT_DIRECTORIES git --git-dir=. update-ref refs/heads/main "$next"\nfi\n'+('echo policy-denied >&2\nexit 1\n' if mode=='policy' else 'exit 0\n'));hook.chmod(0o755)
            def wrapped(repo,*args,**kwargs):
                if args[0]=='push':
                    calls.append(args)
                    if mode=='bound' or len(calls)==1:
                        if mode=='rewind':new=git(remote,'rev-parse','main^')
                        else:
                            if mode=='conflict':write(seed/changed,'CONCURRENT CONFLICT')
                            elif mode=='unchanged':write(seed/unchanged,'CONCURRENT UNCHANGED CONFLICT')
                            elif mode=='absent':write(seed/absent,'UNSEALED NEW FILE')
                            else:write(seed/'concurrent.txt',str(len(calls)))
                            git(seed,'add','.');git(seed,'commit','-m','concurrent');new=git(seed,'rev-parse','HEAD')
                        if mode in ('cas','policy','rewind','bound'):
                            if mode!='rewind':git(remote,'fetch',str(seed),new)
                            (remote/'next').write_text(new)
                        else:
                            git(seed,'push',str(remote),'HEAD:main')
                            if mode=='transport':return subprocess.CompletedProcess(args,128,b'',b'fatal: transport failure')
                result=real(repo,*args,**kwargs)
                if args[0]=='push' and result.returncode:
                    # Retain actual bare Git stderr for the ref-CAS classifier regression.
                    self.errors.append(result.stderr.decode())
                return result
            self.errors=[]
            def diagnostic():
                # Only synthetic local repositories are exercised here. Preserve escaped
                # backend bytes while removing temporary absolute path prefixes.
                transcripts=[e.replace(str(tmp),'<fixture-root>')[:8192] for e in self.errors[-3:]]
                version=subprocess.check_output(['git','--version'],text=True).strip()
                return 'Synthetic publication '+mode+'; '+version+'; push_count='+str(len(calls))+'; stderr='+json.dumps(transcripts,ensure_ascii=True)
            bad=mode in ('conflict','unchanged','absent','policy','rewind','bound','tamper','proof','receipt','transport')
            with patch.object(m,'git',side_effect=wrapped):
                if bad:
                    with self.assertRaises((ValueError,RuntimeError)):m.publish(root,receipt,digest,role,source,'2026-12-06','123:1')
                else:
                    try:
                        result=m.publish(root,receipt,digest,role,source,'2026-12-06','123:1')
                    except (ValueError,RuntimeError) as error:
                        self.fail(str(error)+'; '+diagnostic())
                    self.assertEqual(2,result['attempts'],diagnostic())
                    self.assertEqual('accepted',git(remote,'show','main:source.py'))
                    self.assertFalse(git(remote,'ls-tree','main','--','staged.py'))
                    self.assertEqual('1',git(remote,'show','main:concurrent.txt'))
                    if mode in ('first-checkpoints','individual-first-checkpoints'):
                        for directory in ('excel365','relay/excel365'):
                            self.assertEqual((root/(m.BIO+directory+'/rating_append_checkpoint.json')).read_text().strip(),
                                             git(remote,'show','main:'+m.BIO+directory+'/rating_append_checkpoint.json'))
                    self.assertEqual(1,len(git(remote,'rev-list','--parents','-n','1','main').split())-1)
            self.assertEqual(index,(root/'.git/index').read_bytes());self.assertEqual(head,git(root,'rev-parse','HEAD'))
            if mode in ('policy','rewind','transport','conflict','unchanged','absent'):self.assertEqual(1,len(calls))
            if mode in ('tamper','proof','receipt'):self.assertEqual(0,len(calls))
            if mode=='bound':self.assertEqual(3,len(calls),diagnostic())
            if mode in ('cas','rewind','bound'):self.assertTrue(any('cannot lock ref' in e for e in self.errors))
            return self.errors

    def test_nonfastforward_recovers_original_outputs_only(self):self.case('advance')
    def test_first_checkpoint_creation_is_sealed_and_published_atomically(self):self.case('first-checkpoints')
    def test_individual_only_results_publish_without_relay_aggregate_outputs(self):self.case('individual-only')
    def test_first_individual_only_batch_creates_checkpoints_and_preserves_prior_team_files(self):self.case('individual-first-checkpoints')
    def test_real_ref_cas_recovers(self):self.case('cas')
    def test_site_snapshot_retains_absent_deleted_and_unchanged_outputs(self):self.case('advance','blog-site')
    def test_policy_reject_with_concurrent_advance_stops(self):self.case('policy')
    def test_ref_race_rewind_stops(self):self.case('rewind')
    def test_actual_ref_races_terminate_after_three_attempts(self):self.case('bound')
    def test_transport_failure_with_advance_stops(self):self.case('transport')
    def test_changed_unchanged_and_absent_scope_conflicts_stop(self):
        for mode in ('conflict','unchanged','absent'):
            for role in ('ski-results','blog-site'):
                with self.subTest(mode=mode,role=role):self.case(mode,role)
    def test_candidate_receipt_and_seal_tampering_stop_before_push(self):
        for mode in ('tamper','proof','receipt'):
            with self.subTest(mode=mode):self.case(mode)

    def test_actual_hosted_ref_status_exact_expected_tip_only(self):
        old='a'*40;new='b'*40
        line=f" ! [remote rejected] HEAD -> main (cannot lock ref 'refs/heads/main': is at {new} but expected {old})"
        self.assertEqual(('cas',new),m.rejection(line,old))
        for wrong in (line.replace(old,'c'*40),line.replace(new,old),line.replace('refs/heads/main','refs/heads/dev'),'remote: '+line,line.replace('cannot lock ref','policy says cannot lock ref'),line+'\nfatal: authentication failed',line+'\nerror: RPC failed; transport lost'):
            with self.assertRaises(RuntimeError):m.rejection(wrong,old)

    def test_original_application_and_promotion_receipts_fail_closed(self):
        for mutation in (None,'asof','stage','application','inventory','duplicate','artifact_bytes','applied_bytes','race_binding'):
            with self.subTest(mutation=mutation),tempfile.TemporaryDirectory() as d:
                root=Path(d)/'root';evidence=Path(d)/'evidence';root.mkdir();results(root,evidence)
                report=evidence/'report.json';promotion=evidence/'promotion_bundle/promotion_report.json'
                a=json.loads(report.read_text());b=json.loads(promotion.read_text())
                if mutation=='asof':a['as_of']='2026-12-05'
                elif mutation=='stage':a['stages']['adapt_additive_results']='failed'
                elif mutation=='application':a['application']['performed']=False
                elif mutation=='inventory':b['artifacts'].pop()
                elif mutation=='duplicate':b['artifacts'][-1]=b['artifacts'][0]
                elif mutation=='race_binding':b['race_ids']=['ANOTHER-RACE']
                elif mutation=='artifact_bytes':write(evidence/'promotion_bundle'/b['artifacts'][0]['file'],'CORRUPT')
                elif mutation=='applied_bytes':write(root/target(b['artifacts'][0]['file']),'CORRUPT')
                dump(report,a);dump(promotion,b)
                if mutation:
                    with self.assertRaises(ValueError):m.results_targets(root,evidence,'2026-12-06')
                else:self.assertEqual(len(m.promotion_paths()),len(m.results_targets(root,evidence,'2026-12-06')[0]))

    def test_typed_noop_is_only_unchanged_data(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d)/'root';root.mkdir();git(root,'init','-b','main');git(root,'config','user.name','Fixture');git(root,'config','user.email','fixture@example.invalid')
            path=m.BIO+'excel365/fixture.csv';write(root/path,'fixture');git(root,'add','.');git(root,'commit','-m','base')
            evidence=Path(d)/'evidence';dump(evidence/'report.json',{'schema_version':'nordicnumbers.biathlon-results-update/v1','status':'no_op','as_of':'2026-12-06','application':{'status':'disabled','performed':False},'publication':{'status':'disabled'},'schedule_missing':0,'final_results_missing':0})
            source=git(root,'rev-parse','HEAD');receipt=Path(d)/'seal.json'
            self.assertEqual(64,len(m.seal(root,'ski-results',source,'2026-12-06','123:1',receipt,evidence=evidence)))
            write(root/path,'UNVALIDATED')
            with self.assertRaises(ValueError):m.seal(root,'ski-results',source,'2026-12-06','123:1',receipt,evidence=evidence)

    def test_actual_ski_publish_shell_uses_seal_and_returns_published_sha(self):
        import os,textwrap
        with tempfile.TemporaryDirectory() as d:
            tmp=Path(d);seed=tmp/'seed';root=tmp/'worker';remote=tmp/'origin.git';seed.mkdir()
            git(seed,'init','-b','main');git(seed,'config','user.name','Fixture');git(seed,'config','user.email','fixture@example.invalid')
            for relative in m.promotion_paths():write(seed/target(relative),'fixture\nbefore\n')
            write(seed/'source.py','accepted');git(seed,'add','.');git(seed,'commit','-m','base')
            subprocess.run(['git','clone','--bare',str(seed),str(remote)],check=True,capture_output=True);subprocess.run(['git','clone',str(remote),str(root)],check=True,capture_output=True)
            git(root,'config','user.name','Fixture');git(root,'config','user.email','fixture@example.invalid')
            git(root,'switch','-c','unmerged');write(root/'source.py','MUST NOT LEAK');git(root,'add','.');git(root,'commit','-m','source')
            source=git(root,'rev-parse','HEAD');evidence=tmp/'evidence';results(root,evidence)
            receipt=evidence/'publication-seal.json';digest=m.seal(root,'ski-results',source,'2026-12-06','123:1',receipt,evidence=evidence)
            write(seed/'outside.txt','concurrent');git(seed,'add','.');git(seed,'commit','-m','outside');git(seed,'push',str(remote),'HEAD:main')
            workflow=(Path(__file__).resolve().parents[1]/'.github/workflows/biathlon-site-data-update.yml').read_text()
            section=workflow.split('      - name: Publish validated accepted biathlon data',1)[1].split('      - name:',1)[0]
            shell=textwrap.dedent(section.split('        run: |\n',1)[1])
            shell=shell.replace('${{ steps.ski.outputs.sha }}',source).replace('${{ steps.parameters.outputs.as_of }}','2026-12-06').replace('${{ steps.parameters.outputs.results_root }}',str(evidence))
            output=tmp/'github-output';original_index=(root/'.git/index').read_bytes()
            env=dict(os.environ,GITHUB_WORKSPACE=str(Path(__file__).resolve().parents[1]),GITHUB_RUN_ID='123',GITHUB_RUN_ATTEMPT='1',BIO_RESULTS_PUBLICATION_SHA256=digest,GITHUB_OUTPUT=str(output))
            subprocess.run(['bash','-e','-c',shell],cwd=root,env=env,check=True,capture_output=True)
            published=git(remote,'rev-parse','main')
            self.assertEqual('sha='+published,output.read_text().strip());self.assertEqual(published,json.loads((evidence/'publication-result.json').read_text())['sha'])
            self.assertEqual('accepted',git(remote,'show','main:source.py'));self.assertEqual('concurrent',git(remote,'show','main:outside.txt'))
            self.assertEqual(source,git(root,'rev-parse','HEAD'));self.assertEqual(original_index,(root/'.git/index').read_bytes())

    def test_original_output_bytes_do_not_pass_through_git_filters(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d);git(root,'init','-b','main')
            write(root/'.gitattributes','*.csv text eol=lf\n')
            path=root/'output.csv';raw=b'fixture\r\n';path.write_bytes(raw)
            oid=m.blob_oid(root,path)
            self.assertEqual(raw,subprocess.check_output(['git','-C',str(root),'cat-file','blob',oid]))

    def test_unexpected_cas_rejection_diagnostic_is_bounded_and_synthetic(self):
        with patch.object(m,'rejection',side_effect=RuntimeError('forced classifier rejection')):
            with self.assertRaises(AssertionError) as raised:
                self.case('cas')
        message=str(raised.exception)
        self.assertIn('forced classifier rejection',message)
        self.assertIn('stderr=',message)
        self.assertIn('git version',message)
        self.assertIn('<fixture-root>',message)
        self.assertNotIn('/var/folders/',message)
        self.assertNotIn('/tmp/tmp',message)
        self.assertLess(len(message),25000)

    def test_captured_git256_cas_transcripts_require_exact_witness(self):
        fixture=Path(__file__).parent/'fixtures/biathlon_publication/git256-cas.json'
        document=json.loads(fixture.read_text())
        self.assertEqual(2,len(document['transcripts']))
        for row in document['transcripts']:
            with self.subTest(case=row['case']):
                self.assertEqual('2.56.1',row['git_version'])
                stderr=row['stderr'];expected=row['expected_tip'];observed=row['observed_tip']
                self.assertEqual(('cas',observed),m.rejection(stderr,expected))
                witness=stderr.splitlines()[0]
                variants={
                    'missing witness':'\n'.join(stderr.splitlines()[1:]),
                    'wrong expected argument':stderr,
                    'no actual movement':stderr.replace(observed,expected),
                    'duplicate witness':witness+'\n'+stderr,
                    'policy rejection':stderr.replace('(incorrect old value provided)','(pre-receive hook declined)'),
                    'wrong reference':stderr.replace("ref 'refs/heads/main'","ref 'refs/heads/other'"),
                    'transport fatal':stderr+'\nfatal: transport failure\n',
                }
                for label,value in variants.items():
                    with self.subTest(negative=label):
                        with self.assertRaises(RuntimeError):
                            m.rejection(value,'f'*40 if label=='wrong expected argument' else expected)


class AppendCheckpointScopeTests(unittest.TestCase):
    def test_producer_inventory_requires_core_and_accepts_each_optional_team_subset(self):
        core=m.promotion_paths()-m.optional_team_paths()
        self.assertEqual(len(core),35)
        self.assertEqual(len(m.optional_team_paths()),4)
        for count in range(5):
            with self.subTest(optional_count=count), tempfile.TemporaryDirectory() as directory:
                root=Path(directory)/'root';evidence=Path(directory)/'evidence'
                included=core|set(sorted(m.optional_team_paths())[:count])
                results(root,evidence,included=included)
                desired,_=m.results_targets(root,evidence,'2026-12-06')
                self.assertEqual(len(desired),35+count)

    def test_missing_core_duplicate_unknown_and_unreceipted_outputs_still_fail(self):
        core=m.promotion_paths()-m.optional_team_paths()
        for failure in ('missing-core','duplicate','unknown','unreceipted','missing-file'):
            with self.subTest(failure=failure), tempfile.TemporaryDirectory() as directory:
                root=Path(directory)/'root';evidence=Path(directory)/'evidence'
                results(root,evidence,included=core)
                path=evidence/'promotion_bundle/promotion_report.json'
                report=json.loads(path.read_text())
                if failure=='missing-core':
                    removed=report['artifacts'].pop()
                    (evidence/'promotion_bundle'/removed['file']).unlink()
                elif failure=='duplicate':report['artifacts'].append(report['artifacts'][0])
                elif failure=='unknown':report['artifacts'][0]['file']='promotion/relay/unexpected.csv'
                elif failure=='unreceipted':write(evidence/'promotion_bundle/promotion/relay/unexpected.csv','x')
                else:(evidence/'promotion_bundle'/report['artifacts'][0]['file']).unlink()
                # Keep counts internally consistent: the actual set must still be checked.
                report['target_count']=len(report['artifacts']);path.write_text(json.dumps(report))
                top=evidence/'report.json';value=json.loads(top.read_text());value['target_count']=len(report['artifacts']);top.write_text(json.dumps(value))
                with self.assertRaises(ValueError):m.results_targets(root,evidence,'2026-12-06')

    def test_exact_checkpoints_share_publication_inventory_with_all_results(self):
        for directory in ('excel365','relay/excel365'):
            self.assertTrue(m.allowed('ski-results',m.BIO+directory+'/rating_append_checkpoint.json'))
            self.assertFalse(m.allowed('ski-results',m.BIO+directory+'/other.json'))
            self.assertFalse(m.allowed('ski-results',m.BIO+directory+'/../rating_append_checkpoint.json'))
        self.assertFalse(m.allowed('ski-results',m.BIO+'rating_append_checkpoint.json'))
        self.assertEqual(len(m.promotion_paths()),39)
        self.assertEqual({p for p in m.promotion_paths() if p.endswith('.json')},
            {'promotion/individual/rating_append_checkpoint.json','promotion/relay/rating_append_checkpoint.json'})
