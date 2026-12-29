"""Consumer regressions support the separately qualified real-model E2E.

These fixtures do not fit or stub a model and make no model execution claim.
"""
import copy
import json
from datetime import datetime, UTC
from pathlib import Path
import tempfile
import unittest
from pipelines.alpine_recorded_participant_131607 import publish, NAMESPACE

class RecordedParticipantConsumerTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup)
        self.root=Path(self.tmp.name)
        self.table={'headers':['Skier','ID','Nation','Sex','Participation','Win','Podium','Top-5','Top-10','Top-30'], 'rows':[['Fictional A',1,'FRA','L',100,50,100,100,100,100],['Fictional B',2,'AUT','L',100,50,100,100,100,100]]}
        self.coverage={'count':2,'ids':['1','2'],'no_prior_classified_history':['2']}
        self.model={'feature_mode':'legacy-classified','simulations':250,'seed':20260325,'r_sha256':'a'*64,'parameters_sha256':'b'*64}
        self.now=datetime(2026,12,29,18,0,tzinfo=UTC)
    def run_consumer(self,table=None):
        return publish(self.root,table or self.table,self.coverage,self.now,self.model)
    def test_real_post_writer_repeat_and_small_field(self):
        result=self.run_consumer();post=self.root/result['post'];before=post.read_bytes()
        self.assertEqual(self.run_consumer()['status'],'unchanged');self.assertEqual(post.read_bytes(),before)
        self.assertIn('not an as-issued forecast',post.read_text());self.assertNotIn('predicted_winners:',post.read_text())
        saved=json.loads((self.root/'data'/NAMESPACE/'ladies_position_probabilities.json').read_text())
        self.assertEqual([r[1] for r in saved['rows']],['1','2'])
    def test_invalid_ids_sex_schema_and_field_preserve_post(self):
        result=self.run_consumer();post=self.root/result['post'];before=post.read_bytes()
        cases=[]
        for value in (1.5,True,float('inf'),9007199254740992.0,'01','1.0'):
            bad=copy.deepcopy(self.table);bad['rows'][0][1]=value;cases.append(bad)
        bad=copy.deepcopy(self.table);bad['rows'][0][3]='M';cases.append(bad)
        bad=copy.deepcopy(self.table);bad['headers'].append('TargetRank')
        for row in bad['rows']:row.append(1)
        cases.append(bad)
        bad=copy.deepcopy(self.table);bad['rows'].pop();cases.append(bad)
        for bad in cases:
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):self.run_consumer(bad)
                self.assertEqual(post.read_bytes(),before)
    def test_nested_mass_corruption_rejected(self):
        # The rows stay finite, bounded and nested: Win mass alone is wrong.
        bad=copy.deepcopy(self.table)
        for row in bad['rows']:row[5]=75
        with self.assertRaisesRegex(ValueError,'threshold probability mass'):self.run_consumer(bad)
        # For a four-actor field, corrupt Podium mass while preserving all row order constraints.
        table={'headers':self.table['headers'],'rows':[[f'Fictional {i}',i,'FRA','L',100,25,100,100,100,100] for i in range(1,5)]}
        coverage={'count':4,'ids':['1','2','3','4'],'no_prior_classified_history':[]}
        with self.assertRaisesRegex(ValueError,'threshold probability mass'):publish(self.root,table,coverage,self.now,self.model)

if __name__=='__main__':unittest.main()
