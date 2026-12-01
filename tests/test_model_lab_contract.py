"""Fast Python-only lab contracts; real R integration has a dedicated no-skip job."""
import copy
import json
import unittest
from pipelines import model_lab as lab

class ModelLabContractTests(unittest.TestCase):
    def setUp(self):self.m=json.loads(lab.MANIFEST.read_text());self.data=lab.synthetic_fixture()
    def rehash(self):self.data['input_receipt']={k+'_sha256':lab.digest(self.data[k]) for k in ('history','events','outcomes')}
    def test_builtin_registry_and_availability(self):lab.validate_fixture(self.data,self.m)
    def test_changed_input_hash_rejects(self):
        self.data['history'][0]['Period']=2
        with self.assertRaisesRegex(lab.LabError,'hash'):lab.validate_fixture(self.data,self.m)
    def test_future_label_not_saved_by_old_event_date(self):
        self.data['history'][0]['available_at']='2020-01-01T00:00:00Z';self.rehash()
        with self.assertRaisesRegex(lab.LabError,'availability'):lab.validate_fixture(self.data,self.m)
    def test_registry_order_is_frozen(self):
        self.data['events'].reverse();self.rehash()
        with self.assertRaisesRegex(lab.LabError,'event registry'):lab.validate_fixture(self.data,self.m)
    def test_overlap_before_adapter_or_source_IO(self):
        self.m['windows']['calibration']['start']='2019-01-01'
        with self.assertRaisesRegex(lab.LabError,'Overlapping'):lab.validate_manifest(self.m)
    def test_no_manual_or_public_model_config(self):
        for key,value in [('automatic_adoption',True),('visibility','public')]:
            m=copy.deepcopy(self.m);m[key]=value
            with self.assertRaises(lab.LabError):lab.validate_manifest(m)
        m=copy.deepcopy(self.m);m['variants'][0]['weights']=[1]
        with self.assertRaises(lab.LabError):lab.validate_manifest(m)
    def test_known_nonfinish_is_not_unknown(self):
        rows=self.data['outcomes']['synthetic:selection'];targets=lab.validate_outcomes(rows,list(lab.IDS))
        self.assertEqual(targets[lab.IDS[-1]],float('inf'))
        rows[-1]['Status']='UNKNOWN'
        with self.assertRaisesRegex(lab.LabError,'unresolved'):lab.validate_outcomes(rows,list(lab.IDS))

if __name__=='__main__':unittest.main()
