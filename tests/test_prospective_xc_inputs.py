"""Input-only collection contracts. Synthetic network bytes and synthetic keys only."""
import copy
import io
import json
from pathlib import Path
import tarfile
import tempfile
import unittest
from unittest.mock import patch

from cryptography.hazmat.primitives import serialization
from cryptography.hazmat.primitives.asymmetric import rsa
from pipelines import prospective_xc_inputs as p
from pipelines.model_capture_crypto import unseal


class ProspectiveInputTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.keys = tempfile.TemporaryDirectory()
        key = rsa.generate_private_key(public_exponent=65537, key_size=3072)
        cls.private = Path(cls.keys.name) / 'synthetic-private.pem'
        cls.public = Path(cls.keys.name) / 'synthetic-public.pem'
        cls.private.write_bytes(key.private_bytes(serialization.Encoding.PEM, serialization.PrivateFormat.PKCS8, serialization.NoEncryption()))
        cls.public.write_bytes(key.public_key().public_bytes(serialization.Encoding.PEM, serialization.PublicFormat.SubjectPublicKeyInfo))
    @classmethod
    def tearDownClass(cls):cls.keys.cleanup()
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.request = {'schema_id':'nordicnumbers.prospective-input-request/v1','run_id':'synthetic-inputs-001','cohort':'dec4-classic-observation','declared_stage':None,'declared_target':None,'requested_information_cutoff':None,'recipient_sha256':p.evidence.digest(self.public),'roster_url':None,'identity_mapping':None,'inputs':[]}
    def acquire(self,url):
        rid,date,technique,_=p.COHORTS[self.request['cohort']]
        data=(f'''<option value="{rid}" selected>Men's 10km Interval Start {technique}</option><span data-date="{date}" data-time="12:15">PRIVATE-ATHLETE-NAME</span>''').encode()
        return data,{'observed_at':'2026-12-01T12:00:00+00:00','requested_url':url,'body_sha256':p.hashlib.sha256(data).hexdigest(),'clock_status':'producer_clock'}
    def collect(self,**kwargs):return p.collect(self.request,self.root/'out',self.public,acquire=kwargs.get('acquire',self.acquire))
    def raw(self):
        envelope=json.loads((self.root/'out/private-inputs.nncapture').read_text())
        with tarfile.open(fileobj=io.BytesIO(unseal(envelope,self.private)),mode='r:gz')as t:return {m.name:t.extractfile(m).read()for m in t}
    def test_observe_encrypt_and_never_enable(self):
        s=self.collect();p.validate_public(s);self.assertFalse(s['ready']);self.assertFalse(s['model_execution_enabled']);self.assertIsNone(s['independent_retention']);self.assertIsNone(s['requested_information_cutoff']);self.assertEqual(s['facts']['page_clock'],'12:15');self.assertEqual(s['facts']['page_clock_timezone'],'unknown');self.assertIsNone(s['facts']['scheduled_start_utc']);self.assertIsNone(s['facts']['actual_start_utc'])
        self.assertIn(b'PRIVATE-ATHLETE-NAME',self.raw()['official-event.html'])
        self.assertNotIn('PRIVATE-ATHLETE-NAME',(self.root/'out/summary.json').read_text());self.assertEqual((self.root/'out').stat().st_mode&0o777,0o700);self.assertEqual((self.root/'out/private-inputs.nncapture').stat().st_mode&0o777,0o600)
    def test_jan29_is_separate_observation_no_scope_change(self):
        self.request['cohort']='jan29-freestyle-candidate';s=self.collect();self.assertEqual(s['source_event_id'],'52139');self.assertEqual(s['route'],'Distance_F_Ind');self.assertFalse(s['ready'])
    def test_missing_stages_all_retained(self):
        s=self.collect();self.assertEqual([a['status']for a in s['attempts']],['collected','missing','missing','missing','collected'])
    def test_source_failure_still_sealed_and_other_inputs_attempted(self):
        s=self.collect(acquire=lambda _: (_ for _ in ()).throw(RuntimeError('/private/secret athlete')))
        self.assertEqual(s['status'],'acquisition_failed_unready');self.assertEqual(s['attempts'][0]['status'],'failed');self.assertEqual(s['attempts'][-1]['status'],'collected');self.assertIn('input-context.json',self.raw());self.assertNotIn('secret',(self.root/'out/summary.json').read_text())
    def test_event_mismatch_preserves_original_body_without_facts(self):
        data=b'<option value="52093" selected>Mass Start Free</option>'
        s=self.collect(acquire=lambda u:(data,{'observed_at':'2026-12-01T12:00:00+00:00'}));self.assertEqual(s['attempts'][0]['status'],'failed');self.assertEqual(self.raw()['official-event.html'],data);self.assertIsNone(s['facts']['page_date'])
    def test_invalid_recipient_no_network_or_plaintext(self):
        self.request['recipient_sha256']='0'*64
        with patch.object(p,'fetch')as f:
            s=self.collect(acquire=f);f.assert_not_called()
        self.assertTrue(all(a['status']=='blocked'for a in s['attempts']));self.assertFalse((self.root/'out/private-inputs.nncapture').exists())
    def test_encryption_failure_never_writes_plaintext(self):
        with patch.object(p,'seal',side_effect=RuntimeError('private')):s=self.collect()
        self.assertEqual(s['attempts'][-1]['status'],'failed');self.assertFalse((self.root/'out/private-inputs.nncapture').exists());self.assertEqual({x.name for x in(self.root/'out').iterdir()},{'summary.json','index.json','attempt-ledger.json'})
    def test_projection_failure_after_encrypt_preserves_raw(self):
        original=p.validate_public;count=0
        def broken(s):
            nonlocal count
            count+=1
            if count==2:raise ValueError('projection')
            return original(s)
        with patch.object(p,'validate_public',side_effect=broken):
            with self.assertRaises(ValueError):self.collect()
        self.assertIn('official-event.html',self.raw());ledger=json.loads((self.root/'out/attempt-ledger.json').read_text());self.assertTrue(all(a['status']!='pending'for a in ledger['attempts']))
    def test_identity_namespace_and_leading_zero_retention(self):
        path=self.root/'map.json';rows=[{'source_namespace':'FIS:CC','source_athlete_id':'00123','canonical_namespace':'ski:legacy','canonical_athlete_id':'00234'}];path.write_text(json.dumps(rows));self.request['identity_mapping']={'path':str(path),'revision':'synthetic-map-v1','sha256':p.evidence.digest(path)}
        s=self.collect();self.assertEqual(s['attempts'][2]['status'],'collected');self.assertEqual(json.loads(self.raw()['identity-map.json']),rows);self.assertNotIn('00123',(self.root/'out/summary.json').read_text())
    def test_all_file_hash_failures_ledgered(self):
        path=self.root/'history.csv';path.write_text('synthetic')
        for name in ['one','two']:self.request['inputs'].append({'name':name,'role':'history','path':str(path),'revision':'synthetic','sha256':'0'*64})
        s=self.collect();d=json.loads(self.raw()['input-context.json']);self.assertEqual(len(d['inputs']),2);self.assertTrue(all(x['status']=='failed'for x in d['inputs']));self.assertEqual(s['attempts'][3]['status'],'failed')
    def test_closed_public_schema_and_own_index_hashes(self):
        s=self.collect();bad=copy.deepcopy(s);bad['raw_names']=['SECRET']
        with self.assertRaises(Exception):p.validate_public(bad)
        index=json.loads((self.root/'out/index.json').read_text());self.assertNotIn('index.json',index['files'])
        for name,digest in index['files'].items():self.assertEqual(p.evidence.digest(self.root/'out'/name),digest)
    def test_no_overwrite_or_git_output(self):
        self.collect()
        with self.assertRaises(FileExistsError):self.collect()
        other=self.root/'repo';other.mkdir();(other/'.git').mkdir()
        with self.assertRaisesRegex(ValueError,'Git'):p.collect(self.request,other/'out',self.public,acquire=self.acquire)
    def test_url_redirect_and_cutoff_rejections(self):
        for u in ['http://www.fis-ski.com/x','https://evil.example/x','https://www.fis-ski.com.evil.example/x','https://user@www.fis-ski.com/x','https://127.0.0.1/x','https://www.fis-ski.com:8443/x']:
            with self.subTest(url=u),self.assertRaises(ValueError):p.validate_url(u)
        with self.assertRaises(ValueError):p.SourceRedirect().redirect_request(None,None,302,'',{},'https://evil.example/x')
        self.request['requested_information_cutoff']='2026-12-04T10:00:00'
        with self.assertRaises(ValueError):p.validate_request(self.request)
    def test_approval_or_real_execution_switch_rejected(self):
        self.request['approved']=True
        with self.assertRaises(ValueError):p.validate_request(self.request)
if __name__=='__main__':unittest.main()
