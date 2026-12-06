"""Actual continuation provenance/readiness functions; all services fictional/mocked."""
import base64
import copy
from datetime import date
import hashlib
import importlib.util
import io
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch
import zipfile

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location('continuation_fixtures',ROOT/'tests/test_results_identity_continuation.py')
f=importlib.util.module_from_spec(spec);spec.loader.exec_module(f);m=f.m
REPO='fixture/repo';CONTROLLER='c'*40


class EvidenceBoundaries(unittest.TestCase):
    def fixture(self,sport='alpine'):
        case=f.ContinuationTests();case.setUp();self.addCleanup(case.doCleanups)
        args=case.case(sport)
        decision=m.decide(**args);dp=case.root/'decision.json';case.save(dp,decision)
        with patch.dict(os.environ,{'GITHUB_RUN_ID':'777','GITHUB_RUN_ATTEMPT':'1','GITHUB_SHA':CONTROLLER,'GITHUB_REPOSITORY':REPO}):
            proof=m.seal_quarantine(sport=sport,snapshot_path=args['snapshot_path'],decision_path=dp)
        return case,args,proof

    def api(self,sport='alpine',role='update',mutate=None):
        path=m._controller_hashes(sport,role)['workflow_path']
        def api(repository,suffix):
            self.assertEqual(REPO,repository)
            if suffix.startswith('actions/workflows/'):
                value={'id':22,'path':path}
            elif suffix.startswith('actions/runs/'):
                value={'id':777,'run_attempt':1,'workflow_id':22,'path':path,'head_sha':CONTROLLER,
                       'repository':{'full_name':REPO},'head_repository':{'full_name':REPO},'event':'workflow_dispatch','status':'completed'}
                if mutate: value.update(mutate)
            elif suffix.startswith('contents/'):
                file=suffix[len('contents/'):].split('?')[0]
                value={'encoding':'base64','content':base64.b64encode((ROOT/file).read_bytes()).decode()}
            else:raise AssertionError(suffix)
            return value
        return api

    def test_actual_cli_scope_seal_and_authenticated_annotation(self):
        case,args,proof=self.fixture(); output=case.root/'scope.json'
        env={'GITHUB_RUN_ID':'777','GITHUB_RUN_ATTEMPT':'1','GITHUB_SHA':CONTROLLER,'GITHUB_REPOSITORY':REPO,
             'FORECAST_INPUTS_JSON':'{"logical_date":"2026-12-06","ski_ref":"main"}'}
        with patch.dict(os.environ,env),patch.object(sys,'argv',['continuation','record-scope','--sport','alpine',
                  '--logical-date','2026-12-06','--ski-commit',case.sha,'--output',str(output)]):m.main()
        self.assertEqual('2026-12-06',json.loads(output.read_text())['logical_date'])
        sealed=case.root/'sealed.json'
        with patch.dict(os.environ,env),patch.object(sys,'argv',['continuation','seal-quarantine','--sport','alpine',
                  '--snapshot-path',str(args['snapshot_path']),'--decision-path',str(case.root/'decision.json'),'--output',str(sealed)]):m.main()
        fragment=case.root/'post.md';fragment.write_text('## Alpine\n\nfixture\n')
        with patch.object(m,'_api_json',side_effect=self.api()),patch.object(m,'_artifact_json',return_value=json.loads(sealed.read_text())), \
             patch.object(sys,'argv',['continuation','annotate','--sport','alpine','--fragment',str(fragment),'--run-id','777',
                  '--attempt','1','--logical-date','2026-12-06','--repository',REPO,'--ski-commit',case.sha]):m.main()
        self.assertIn('Results-update warning',fragment.read_text())

    def test_actual_valid_proof_annotation_both_sports_and_idempotence(self):
        for sport,heading in [('alpine','Alpine'),('nordic-combined','Nordic Combined')]:
            with self.subTest(sport=sport):
                case,args,proof=self.fixture(sport);fragment=case.root/'post.md';fragment.write_text('## '+heading+'\n\nfixture\n')
                with patch.object(m,'_api_json',side_effect=self.api(sport)),patch.object(m,'_artifact_json',return_value=proof):
                    m.annotate(fragment,sport,'777',case.sha,attempt='1',logical_date='2026-12-06',repository=REPO)
                    first=fragment.read_bytes();m.annotate(fragment,sport,'777',case.sha,attempt='1',logical_date='2026-12-06',repository=REPO)
                self.assertEqual(first,fragment.read_bytes());self.assertIn(b'/actions/runs/777/attempts/1',first)
                self.assertIn(case.sha.encode(),first)

    def test_wrong_run_workflow_attempt_repository_and_controller_reject_before_annotation(self):
        case,args,proof=self.fixture();fragment=case.root/'post.md';fragment.write_text('## Alpine\n\nfixture\n');before=fragment.read_bytes()
        for mutation in [{'id':778},{'run_attempt':2},{'workflow_id':23},{'path':'.github/workflows/other.yml'},
                         {'head_sha':'d'*40},{'repository':{'full_name':'foreign/repo'}},
                         {'head_repository':{'full_name':'foreign/repo'}},{'event':'pull_request'},{'status':'unknown'}]:
            with self.subTest(mutation=mutation),patch.object(m,'_api_json',side_effect=self.api(mutate=mutation)),patch.object(m,'_artifact_json',return_value=proof):
                with self.assertRaises(ValueError):m.annotate(fragment,'alpine','777',case.sha,attempt='1',logical_date='2026-12-06',repository=REPO)
                self.assertEqual(before,fragment.read_bytes())

    def test_upstream_controller_git_bytes_must_match_retained_receipt(self):
        case,args,proof=self.fixture(); original_api=self.api()
        def changed_source(repo, path):
            value=original_api(repo,path)
            if path.startswith('contents/'):
                value['content']=base64.b64encode(b'UNREVIEWED SOURCE').decode()
            return value
        with patch.object(m,'_api_json',side_effect=changed_source),patch.object(m,'_artifact_json',return_value=proof):
            with self.assertRaisesRegex(ValueError,'Git source mismatch'):
                m.verify_quarantine(REPO,'alpine','777','1','2026-12-06',case.sha)

    def test_tampered_scope_original_snapshot_decision_and_hash_reject(self):
        case,args,original=self.fixture();fragment=case.root/'post.md';fragment.write_text('## Alpine\n\nfixture\n');before=fragment.read_bytes()
        for mutation in ['sport','origin-attempt','controller','helper','date','ski','receipt-hash','snapshot-hash','snapshot-origin','decision-eligible','identity-hash']:
            proof=copy.deepcopy(original)
            if mutation=='sport':proof['sport']='nordic-combined'
            elif mutation=='origin-attempt':proof['origin']['attempt']='2'
            elif mutation=='controller':proof['origin']['controller_sha']='d'*40
            elif mutation=='helper':proof['origin']['helper_sha256']='0'*64
            elif mutation in {'date','ski','snapshot-origin'}:
                value=json.loads(base64.b64decode(proof['snapshot']['base64']))
                value[{'date':'logical_date','ski':'ski_commit','snapshot-origin':'origin_run_id'}[mutation]]={'date':'2026-12-07','ski':'d'*40,'snapshot-origin':'778'}[mutation]
                raw=json.dumps(value).encode();proof['snapshot']={'base64':base64.b64encode(raw).decode(),'sha256':m.digest(raw)}
                decision=json.loads(base64.b64decode(proof['decision']['base64']));decision['accepted_snapshot_sha256']=m.digest(raw)
                raw=json.dumps(decision).encode();proof['decision']={'base64':base64.b64encode(raw).decode(),'sha256':m.digest(raw)}
            elif mutation in {'decision-eligible','identity-hash'}:
                value=json.loads(base64.b64decode(proof['decision']['base64']))
                value['eligible' if mutation=='decision-eligible' else 'identity_report_sha256']=False if mutation=='decision-eligible' else 'invalid'
                raw=json.dumps(value).encode();proof['decision']={'base64':base64.b64encode(raw).decode(),'sha256':m.digest(raw)}
            else:proof['decision' if mutation=='receipt-hash' else 'snapshot']['sha256']='0'*64
            with self.subTest(mutation=mutation),patch.object(m,'_api_json',side_effect=self.api()),patch.object(m,'_artifact_json',return_value=proof):
                with self.assertRaises(ValueError):m.annotate(fragment,'alpine','777',case.sha,attempt='1',logical_date='2026-12-06',repository=REPO)
                self.assertEqual(before,fragment.read_bytes())

    def test_zip_digest_role_members_and_run_binding(self):
        for mutation in [None,'digest','head','extra','size']:
            stream=io.BytesIO()
            with zipfile.ZipFile(stream,'w') as archive:
                archive.writestr('forecast-scope.json','{"scope":"fixture"}')
                if mutation=='extra':archive.writestr('unexpected.csv','MUST NOT READ')
            raw=stream.getvalue();artifact={'id':4,'name':'forecast-scope-777-1','expired':False,'size_in_bytes':len(raw),'digest':'sha256:'+m.digest(raw),'workflow_run':{'id':777,'head_sha':CONTROLLER}}
            if mutation=='digest':artifact['digest']='sha256:'+'0'*64
            elif mutation=='head':artifact['workflow_run']['head_sha']='d'*40
            elif mutation=='size':artifact['size_in_bytes']=m.MAX_PROOF_BYTES+1
            with self.subTest(mutation=mutation),patch.object(m,'_api_json',return_value={'artifacts':[artifact],'total_count':1}),patch.object(m.subprocess,'check_output',return_value=raw):
                if mutation:
                    with self.assertRaises(ValueError):m._artifact_json(REPO,{'id':777,'head_sha':CONTROLLER},'forecast-scope-777-1','forecast-scope.json')
                else:self.assertEqual({'scope':'fixture'},m._artifact_json(REPO,{'id':777,'head_sha':CONTROLLER},'forecast-scope-777-1','forecast-scope.json'))

    def test_readiness_paginated_cross_midnight_and_other_date_attempts(self):
        rows=[{'id':i,'run_attempt':1,'created_at':'2026-12-06T01:00:00Z','status':'completed','logical_date':'2026-12-05'} for i in range(1,101)]
        rows.append({'id':101,'run_attempt':1,'created_at':'2026-12-05T23:59:00Z','status':'waiting','logical_date':'2026-12-06'})
        calls=[]
        def api(repository,path):
            calls.append(path)
            return {'total_count':101,'workflow_runs':rows[:100] if path.endswith('page=1') else rows[100:]}
        missing=subprocess.CompletedProcess([],1,'','gh: Not Found (HTTP 404)')
        with patch.object(m,'_api_json',side_effect=api),patch.object(m,'_run_scope',side_effect=lambda repo,sport,row,attempt:row['logical_date']),patch.object(m.subprocess,'run',return_value=missing):
            self.assertFalse(m.dispatch_readiness(REPO,'alpine','2026-12-06')[0])
            self.assertEqual(2,len(calls))
            rows[-1]['logical_date']='2026-12-04';calls.clear()
            self.assertTrue(m.dispatch_readiness(REPO,'alpine','2026-12-06')[0])
            self.assertEqual(2,len(calls))

    def test_scope_records_actual_inputs_date_and_attempt_authentication(self):
        with patch.dict(os.environ,{'GITHUB_RUN_ID':'777','GITHUB_RUN_ATTEMPT':'1','GITHUB_SHA':CONTROLLER,'GITHUB_REPOSITORY':REPO,'FORECAST_INPUTS_JSON':'{"logical_date":"2026-12-06","ski_ref":"main"}'}):
            scope=m.record_scope(sport='alpine',logical_date=date(2026,12,6),ski_commit='b'*40)
        row={'id':777,'run_attempt':1,'head_sha':CONTROLLER}
        with patch.object(m,'_artifact_json',return_value=scope),patch.object(m,'_api_json',side_effect=self.api(role='prediction')):
            self.assertEqual('2026-12-06',m._run_scope(REPO,'alpine',row,1))
            scope['inputs']['logical_date']='2026-12-05'
            with self.assertRaises(ValueError):m._run_scope(REPO,'alpine',row,1)

    def test_unknown_scope_truncation_and_prior_attempt_block_without_fragment_call(self):
        rows=[{'id':123,'run_attempt':2}]
        with patch.object(m,'_api_json',return_value={'total_count':1,'workflow_runs':rows}),patch.object(m,'_run_scope',side_effect=lambda repo,sport,row,attempt:'2026-12-06' if attempt==1 else '2026-12-05'),patch.object(m.subprocess,'run',side_effect=AssertionError('must not infer fragment absence')):
            self.assertFalse(m.dispatch_readiness(REPO,'alpine','2026-12-06')[0])
        with patch.object(m,'_api_json',return_value={'total_count':1,'workflow_runs':rows}),patch.object(m,'_run_scope',side_effect=ValueError('scope unavailable')):
            self.assertIn('scope_unknown',m.dispatch_readiness(REPO,'alpine','2026-12-06')[1])
        with patch.object(m,'_api_json',return_value={'total_count':101,'workflow_runs':[]}):
            self.assertIn('scope_unknown',m.dispatch_readiness(REPO,'alpine','2026-12-06')[1])


class UploadedDispatchTests(unittest.TestCase):
    def test_terminal_pagination_requires_exact_stable_counts(self):
        cases=[([{'total_count':0,'workflow_runs':[]}],True),
               ([{'total_count':1,'workflow_runs':[]}],False),
               ([{'total_count':2,'workflow_runs':[{}]}],False),
               ([{'total_count':101,'workflow_runs':[{}]*100},{'total_count':101,'workflow_runs':[]}],False),
               ([{'total_count':101,'workflow_runs':[{}]*100},{'total_count':102,'workflow_runs':[{},{}]}],False),
               ([{'total_count':101,'workflow_runs':[{}]*100},{'total_count':101,'workflow_runs':[{}]}],True)]
        for responses, valid in cases:
            with self.subTest(valid=valid,responses=len(responses)),patch.object(m,'_api_json',side_effect=responses):
                if valid:list(m._pages(REPO,'runs','workflow_runs'))
                else:
                    with self.assertRaises(ValueError):list(m._pages(REPO,'runs','workflow_runs'))

    def test_failed_actual_verify_operation_blocks_dispatch_wiring(self):
        with tempfile.TemporaryDirectory() as temp:
            output=Path(temp)/'verification.json'
            for valid in (True,False):
                with patch.object(sys,'argv',['continuation','verify-quarantine','--sport','alpine','--run-id','777','--attempt','1',
                        '--logical-date','2026-12-06','--ski-commit','b'*40,'--repository',REPO,'--output',str(output)]), \
                     patch.object(m,'verify_quarantine',return_value={'fixture':'verified'},side_effect=None if valid else ValueError('artifact digest mismatch')) as verify:
                    if valid:m.main()
                    else:
                        with self.assertRaises(SystemExit):m.main()
                    verify.assert_called_once_with(sport='alpine',run_id='777',attempt='1',logical_date='2026-12-06',ski_commit='b'*40,repository=REPO)
                self.assertEqual('verified' if valid else 'blocked',json.loads(output.read_text())['status'])
        for sport in ('alpine','nordic-combined'):
            source=(ROOT/'.github/workflows'/m.UPDATE_WORKFLOWS[sport]).read_text()
            before=source.index('Verify uploaded identity continuation proof before dispatch')
            after=source.index('Continue forecast only from verified accepted identity-quarantine source')
            self.assertLess(before,after)
            dispatch=source[after:].split('      - name:',1)[0]
            required="steps.continuation_verified.outcome == 'success'"
            self.assertIn(required,dispatch)
            for outcome in ('failure','skipped','cancelled'):
                self.assertFalse(outcome=='success', 'failed verification must not satisfy dispatch condition')
