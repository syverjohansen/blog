import copy,json,unittest
from datetime import datetime,timezone
from pipelines.cross_country_source_identity_curation import inspection_markers,SOURCE_INSPECTION_SCHEMA
from pipelines.cross_country_participation_gate import validate_participation,ParticipationGateError
import test_cross_country_participation_gate as gate_fixture
H=gate_fixture.H

class SourceInspectionGateTests(unittest.TestCase):
    def setUp(self):
        self.f=gate_fixture.ParticipationGateTests();self.f.setUp();self.addCleanup(self.f.doCleanups);f=self.f
        f.report.update(inspection_markers());f.handoff.update(inspection_markers())
        f.handoff['status']='validated_source_identity_inspection';f.handoff['public_fantasy_blocked']=True
        run=json.loads(f.run.read_bytes());run['participation_only']=True;f.run.write_text(json.dumps(run))
        self.doc={'schema_version':SOURCE_INSPECTION_SCHEMA,'status':'source_inspection','logical_date':'2026-12-04',
                  'publication':{'status':'disabled'},'automation':{},'entries':[],'unresolved':[],
                  'eligibility_holds':[],**inspection_markers()};self.save()
    def save(self):
        f=self.f;p=f.roster/'automated-announced-rosters.json';p.write_text(json.dumps(self.doc));digest=H(p.read_bytes())
        f.handoff['inputs']['announced_roster']=digest;f.report['input_sha256']['automated-announced-rosters.json']=digest;f.save()
    def call(self,mode=True):
        f=self.f
        return validate_participation(bundle_report=f.bundle,roster_root=f.roster,source_schedule=f.schedule,run_metadata=f.run,output=f.out,now=datetime(2026,12,4,0,2,tzinfo=timezone.utc),participation_only=mode)
    def test_same_payload_inspection_only_not_full_forecast(self):
        result=self.call();self.assertTrue(result['inspection_validated']);self.assertTrue(result['public_fantasy_blocked'])
        self.assertTrue(all(v is False for v in result['permissions'].values()))
        with self.assertRaises(ParticipationGateError):self.call(False)
        self.assertEqual(json.loads(self.f.out.read_bytes())['status'],'blocked')
    def test_closed_flags_reject_coherently_rebound_permissions(self):
        for key in self.doc['permissions']:
            self.doc['permissions'][key]=True;self.save()
            with self.subTest(key=key),self.assertRaises(ParticipationGateError):self.call()
            self.doc['permissions'][key]=False
        for value in ['true',1,0,None]:
            with self.subTest(value=value),self.assertRaises(ParticipationGateError):self.call(value)
    def test_run_mode_mismatch_cannot_escalate(self):
        run=json.loads(self.f.run.read_bytes());run['participation_only']='true';self.f.run.write_text(json.dumps(run))
        with self.assertRaises(ParticipationGateError):self.call()
if __name__=='__main__':unittest.main()
