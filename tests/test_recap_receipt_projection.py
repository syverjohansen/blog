from copy import deepcopy
from datetime import date
import hashlib
import io
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch
import zipfile

from pipelines import recap_receipt_projection as p
from pipelines import weekly_recap_readiness as r
from pipelines import weekly_recap_publication as pub

FIXTURE=Path(__file__).parent/'fixtures/recap_receipt_projection'


class NormalReceiptProjectionTests(unittest.TestCase):
    def setUp(self):
        self.authority=json.loads((FIXTURE/'normal-50383899473-authority.json').read_text())
        self.members={p.REPORT:(FIXTURE/'normal-50383899473-report.json').read_bytes(),
                      p.SCHEDULE:(FIXTURE/'normal-50383899473-races.csv').read_bytes()}
        self.run=self.authority['run'];self.artifact=self.authority['artifact']
        self.schedule=self.members[p.SCHEDULE]
    def project(self,**kwargs):
        args=dict(members=self.members,run=self.run,artifact=self.artifact,
            accepted_schedule=self.schedule,accepted_ski_sha=self.authority['accepted_ski_sha'],
            logical_date='2026-12-21',clock='2026-12-18T22:00:00Z')
        args.update(kwargs);return p.normal_alpine_projection(**args)
    def transport_fixture(self):
        # Repacked synthetic transport contains exact genuine member bytes, not
        # the original artifact ZIP. Actual provider digest stays in authority.
        out=io.BytesIO()
        with zipfile.ZipFile(out,'w') as z:
            for name,raw in self.members.items():z.writestr(name,raw)
        raw=out.getvalue();a=deepcopy(self.artifact);a['digest']='sha256:'+p.digest(raw);a['size_in_bytes']=len(raw)
        return raw,a
    def test_real_normal_receipt_native_join_is_pending_not_job_green_complete(self):
        result=self.project()
        target=next(e for e in result['events'] if e['event']['source_native_id']=='135921')
        self.assertEqual(target['event']['event_key'],'alpine:M:2026-12-17:source-135921')
        self.assertIsNone(target['event']['final_native_id']);self.assertIsNone(target['event']['phase_sha256'])
        self.assertEqual(target['format_literal'],'Downhill');self.assertEqual(target['normal_report_status'],'no_changes')
        self.assertEqual(target['weekly_recap']['state'],'pending')
        self.assertEqual(target['weekly_recap']['lifecycle'],'not_generated')
        self.assertEqual(result['event_complete_count'],0)
        self.assertFalse(result['whole_week_cutoff_covered']);self.assertEqual(result['receipt_as_of'],'2026-12-17')
        self.assertFalse(result['execution_authority'])
    def test_normal_readiness_collector_calls_real_projector_using_genuine_member_bytes(self):
        raw,artifact=self.transport_fixture();api=unittest.mock.Mock();api.content.return_value=self.schedule
        collect=r.normal_event_projector(api,self.authority['accepted_ski_sha'],date(2026,12,21))
        with patch.object(r.subprocess,'check_output',return_value=raw) as fetch:
            result=collect('alpine',self.run,artifact)
        self.assertEqual(result['run_id'],50383899473)
        self.assertEqual(result['normal_report_sha256'],p.digest(self.members[p.REPORT]))
        self.assertEqual(result['event_complete_count'],0)
        fetch.assert_called_once();api.content.assert_called_once_with('syverjohansen/ski','elo/python/alpine/polars/excel365/races.csv',self.authority['accepted_ski_sha'])
    def test_oversized_optional_selected_member_is_pending_without_decompression(self):
        for member in p.MEMBERS:
            with self.subTest(member=member):
                buffer=io.BytesIO()
                with zipfile.ZipFile(buffer,'w',compression=zipfile.ZIP_DEFLATED) as archive:
                    for name,body in self.members.items():
                        archive.writestr(name,b'x'*(1024*1024+1) if name==member else body)
                raw=buffer.getvalue();artifact=deepcopy(self.artifact)
                artifact.update(digest='sha256:'+p.digest(raw),size_in_bytes=len(raw))
                self.assertLess(len(raw),64*1024*1024)
                api=unittest.mock.Mock()
                collect=r.normal_event_projector(api,self.authority['accepted_ski_sha'],date(2026,12,21))
                with patch.object(r.subprocess,'check_output',return_value=raw) as fetch,patch.object(zipfile.ZipFile,'read',side_effect=AssertionError('oversized member must not decompress')) as read:
                    result=collect('alpine',self.run,artifact)
                self.assertEqual(result,{'status':'pending','reason':'normal selected receipt exceeds bound','events':None,'no_event_claim':False})
                fetch.assert_called_once();read.assert_not_called();api.content.assert_not_called()

    def test_selected_member_exact_limit_is_not_treated_as_oversize(self):
        buffer=io.BytesIO()
        with zipfile.ZipFile(buffer,'w',compression=zipfile.ZIP_DEFLATED) as archive:
            archive.writestr(p.REPORT,self.members[p.REPORT])
            archive.writestr(p.SCHEDULE,b'x'*(1024*1024))
        raw=buffer.getvalue();artifact={**self.artifact,'digest':'sha256:'+p.digest(raw)}
        self.assertEqual(len(p.receipt_members(raw,artifact)[p.SCHEDULE]),1024*1024)

    def test_oversize_does_not_mask_digest_or_unsafe_inventory_corruption(self):
        for corrupt in ('digest','path','duplicate'):
            with self.subTest(corrupt=corrupt):
                buffer=io.BytesIO()
                import warnings
                with warnings.catch_warnings(),zipfile.ZipFile(buffer,'w',compression=zipfile.ZIP_DEFLATED) as archive:
                    warnings.simplefilter('ignore',UserWarning)
                    archive.writestr(p.REPORT,self.members[p.REPORT])
                    archive.writestr(p.SCHEDULE,b'x'*(1024*1024+1))
                    if corrupt=='path':archive.writestr('../outside.txt',b'unsafe')
                    if corrupt=='duplicate':archive.writestr(p.REPORT,self.members[p.REPORT])
                raw=buffer.getvalue();artifact={**self.artifact,'digest':'sha256:'+p.digest(raw)}
                if corrupt=='digest':artifact['digest']='sha256:'+'0'*64
                with self.assertRaises(ValueError) as caught:p.receipt_members(raw,artifact)
                self.assertNotIsInstance(caught.exception,p.ProjectionUnavailable)

    def test_other_sports_do_not_get_an_alpine_projection(self):
        api=unittest.mock.Mock();collect=r.normal_event_projector(api,self.authority['accepted_ski_sha'],date(2026,12,21))
        self.assertIsNone(collect('biathlon',self.run,self.artifact));api.content.assert_not_called()
    def test_bad_source_or_artifact_identity_rejects_before_download(self):
        collect=r.normal_event_projector(unittest.mock.Mock(),self.authority['accepted_ski_sha'],date(2026,12,21))
        for field,value in [('head_branch','feature'),('conclusion','failure'),('head_repository',{'full_name':'fork/blog'}),('path','wrong.yml')]:
            with self.subTest(field=field),patch.object(r.subprocess,'check_output') as fetch:
                run={**self.run,field:value}
                with self.assertRaises(ValueError):collect('alpine',run,self.artifact)
                fetch.assert_not_called()
        artifact=deepcopy(self.artifact);artifact['workflow_run']['head_sha']='a'*40
        with self.assertRaises(ValueError):self.project(artifact=artifact)
    def test_hash_source_cutoff_and_schema_tamper_reject(self):
        raw,artifact=self.transport_fixture()
        with self.assertRaises(ValueError):p.receipt_members(raw+b'changed',artifact)
        with self.assertRaises(ValueError):self.project(accepted_schedule=self.schedule+b'changed')
        for field,value in [('schema_version','different'),('as_of','2026-12-20'),('missing_race_count',False)]:
            with self.subTest(field=field):
                members=deepcopy(self.members);body=json.loads(members[p.REPORT]);body[field]=value;members[p.REPORT]=json.dumps(body).encode()
                with self.assertRaises(ValueError):self.project(members=members)
    def test_failed_report_contradicts_success_and_unimplemented_shape_is_pending(self):
        for status in ('failure','applied'):
            members=deepcopy(self.members);body=json.loads(members[p.REPORT]);body['status']=status
            members[p.REPORT]=json.dumps(body).encode()
            with self.subTest(status=status),self.assertRaises(ValueError if status=='failure' else p.ProjectionUnavailable):
                self.project(members=members)

    def test_unrecognized_event_claim_in_aggregate_report_is_not_complete_proof(self):
        members=deepcopy(self.members);body=json.loads(members[p.REPORT])
        body.update(event_complete_count=99,events=[{'native_id':'135921','complete_context':True}])
        members[p.REPORT]=json.dumps(body).encode()
        result=self.project(members=members)
        self.assertEqual(result['event_complete_count'],0)
        self.assertTrue(all(e['weekly_recap']['state']=='pending' for e in result['events']))

    def test_unknown_phase_and_aggregate_gaps_do_not_invent_event_states(self):
        members=deepcopy(self.members);body=json.loads(members[p.REPORT]);body['missing_race_count']=1;members[p.REPORT]=json.dumps(body).encode()
        result=self.project(members=members)
        self.assertEqual(result['event_complete_count'],0)
        self.assertTrue(all(e['weekly_recap']['state']=='pending' for e in result['events']))
        self.assertFalse(result['no_event_claim'])
    def test_mixed_team_rows_visible_without_hiding_other_events(self):
        schedule=b'Date,Startlist,Sex,Distance,Entity_Kind\n12/17/2026,https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=1,M,Downhill,individual\n12/17/2026,https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=2,Mixed,Team,team\n'
        members={**self.members,p.SCHEDULE:schedule};result=self.project(members=members,accepted_schedule=schedule)
        self.assertEqual(len(result['events']),2)
        self.assertEqual([x['weekly_recap']['state'] for x in result['events']],['pending','unsupported'])
        self.assertEqual(result['events'][1]['event']['event_key'],'alpine:Mixed:2026-12-17:source-2')
    def test_no_matching_events_is_unknown_scope_not_no_event_claim(self):
        result=self.project(logical_date='2027-05-03')
        self.assertEqual(result['events'],[]);self.assertFalse(result['no_event_claim'])
    def test_partial_week_receipt_cannot_satisfy_normal_whole_week_selector(self):
        with tempfile.TemporaryDirectory() as temp:
            output=Path(temp)/'report.json';calls=[]
            def response(cmd,**kwargs):
                endpoint=cmd[-1]
                value={'workflow_runs':[dict(self.run,html_url='https://github.com/syverjohansen/blog/actions/runs/50383899473')]} if '/runs?' in endpoint else {'artifacts':[self.artifact]}
                return subprocess.CompletedProcess(cmd,0,stdout=json.dumps(value),stderr='')
            with patch.object(pub.subprocess,'run',side_effect=response):
                with self.assertRaises(pub.WeeklyRecapError):
                    pub.verify_results_receipts('syverjohansen/blog',date(2026,12,21),('alpine',),output,event_projector=lambda *args:calls.append(args))
            self.assertEqual(calls,[])
            self.assertEqual(json.loads(output.read_text())['receipts'],{})
    def test_original_result_selector_invokes_projection_only_for_matching_success(self):
        artifact=deepcopy(self.artifact);artifact['name']='alpine-daily-pipeline-2026-12-20-50383899473'
        with tempfile.TemporaryDirectory() as temp:
            output=Path(temp)/'report.json'
            def response(cmd,**kwargs):
                value={'workflow_runs':[dict(self.run,html_url='https://github.com/syverjohansen/blog/actions/runs/50383899473')]} if '/runs?' in cmd[-1] else {'artifacts':[artifact]}
                return subprocess.CompletedProcess(cmd,0,stdout=json.dumps(value),stderr='')
            projected={'events':None,'status':'pending','no_event_claim':False}
            with patch.object(pub.subprocess,'run',side_effect=response):
                callback=unittest.mock.Mock(return_value=projected)
                pub.verify_results_receipts('syverjohansen/blog',date(2026,12,21),('alpine',),output,event_projector=callback)
            callback.assert_called_once_with('alpine',dict(self.run,html_url='https://github.com/syverjohansen/blog/actions/runs/50383899473'),artifact)
            self.assertEqual(json.loads(output.read_text())['receipts']['alpine']['event_projection'],projected)
