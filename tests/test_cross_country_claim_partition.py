import copy
import csv
from datetime import date
import hashlib
import json
from pathlib import Path
import sys
import subprocess
import tempfile
import unittest

from pipelines.cross_country_prediction_eligibility import normal_prefix_eligibility
from pipelines.cross_country_source_identity_curation import validate_overlay, claim_partition, SourceCurationError

class ClaimPartitionTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(); self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name); self.data = self.root / 'elo/python/ski/polars/excel365'; self.data.mkdir(parents=True)
        self.old_dependency = sys.modules.pop('cross_country_prediction_sources', None)
        self.addCleanup(self.restore_module)
        (self.data.parent/'cross_country_prediction_sources.py').write_text('X = 1\n')
        (self.data.parent/'cross_country_athlete_registry.py').write_text("LOCAL_ID_ALIASES = (dict(sector='CC',sex='M',legacy_local_id='18928',canonical_local_id='12652',evidence='accepted fixture witness'),)\nraise RuntimeError('producer module must never execute')\n")
        self.receipt = self.root / 'history-preparation.json'
        self.write_prefix()
        self.candidate = dict(candidate_id='candidate:one', sex='M',canonical_athlete_id='10',canonical_name='Test Athlete',source_url='https://x.com/FantasyXC/status/2130289953661653081',observed_at='2026-12-08T13:14:38Z',identity_match_method='exact_full_history_name_tokens',suggested_status='confirmed',race_ids=['52103'],confidence='high',evidence_text='Test Athlete')
        self.candidates = {'candidates':[self.candidate], 'review_exceptions':[]}
        self.omission = {**self.candidate,'kind':'candidate_not_automatically_eligible','reason':'candidate is not present in accepted prediction history'}
        self.announced = {'entries':[], 'unresolved':[self.omission]}

    def restore_module(self):
        sys.modules.pop('cross_country_prediction_sources', None)
        if self.old_dependency is not None: sys.modules['cross_country_prediction_sources'] = self.old_dependency

    def write_prefix(self, male_id='1', male_sex='M', stamp='2026-12-06'):
        proof = {'schema_id':'nordicnumbers.xc-runtime-history-prefix/v1','cutoff_exclusive':'2026-12-12','histories':{}}
        for gender,sex,local in [('men',male_sex,male_id),('ladies','L','2')]:
            p=self.data/(gender+'_chrono.csv')
            with p.open('w',newline='') as f:
                w=csv.DictWriter(f,fieldnames=['ID','Sex','Date','Elo']);w.writeheader();w.writerow(dict(ID=local,Sex=sex,Date=stamp,Elo='not-interpreted'))
            raw=p.read_bytes();(self.data/(gender+'_chrono_elevation.csv')).write_bytes(raw)
            digest=hashlib.sha256(raw).hexdigest();proof['histories'][gender]={'primary_sha256':digest,'runtime_sha256':digest,'retained_rows':1}
        self.receipt.write_text(json.dumps(proof))
        (self.data/'weekends.csv').write_text('schedule fixture')
        if not (self.root/'.git').exists():
            subprocess.run(['git','init','-q','--object-format=sha1',str(self.root)],check=True,stdout=subprocess.DEVNULL)
        prefix='elo/python/ski/polars/'
        subprocess.run(['git','-C',str(self.root),'add',prefix+'cross_country_athlete_registry.py',prefix+'cross_country_prediction_sources.py',prefix+'excel365/men_chrono.csv',prefix+'excel365/ladies_chrono.csv'],check=True)
        subprocess.run(['git','-C',str(self.root),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-q','--allow-empty','-m','accepted fixture sources'],check=True)
        self.revision=subprocess.check_output(['git','-C',str(self.root),'rev-parse','HEAD']).decode().strip()

    def eligible(self):
        return normal_prefix_eligibility(self.data/'weekends.csv',self.receipt,date(2026,12,12),source_revision=self.revision,source_repository=self.root)

    def test_known_no_history_claim_is_certified_without_dropping_source(self):
        keys,proof=self.eligible();self.assertEqual(validate_overlay([],self.candidates,self.announced,eligible_keys=keys),0)
        self.assertEqual(claim_partition(self.candidates,self.announced)['certified_no_prediction_history_omissions'],1)
        self.assertFalse(proof['numeric_state_values_interpreted'])

    def test_nonliteral_alias_source_rejects_without_executing_it(self):
        (self.data.parent/'cross_country_athlete_registry.py').write_text("LOCAL_ID_ALIASES = arbitrary_function()\n")
        with self.assertRaisesRegex(ValueError,'literal alias'):self.eligible()

    def test_omitting_an_id_with_an_accepted_state_rejects(self):
        self.write_prefix(male_id='10')
        with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,self.announced,eligible_keys=self.eligible()[0])

    def test_accepted_alias_source_id_rejects_canonical_omission(self):
        self.write_prefix(male_id='18928');self.candidate['canonical_athlete_id']='12652';self.omission['canonical_athlete_id']='12652'
        with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,self.announced,eligible_keys=self.eligible()[0])

    def test_fake_revision_and_forged_primary_certificate_reject(self):
        with self.assertRaisesRegex(ValueError,'accepted Git'):
            normal_prefix_eligibility(self.data/'weekends.csv',self.receipt,date(2026,12,12),source_revision='0'*40,source_repository=self.root)
        p=self.data/'men_chrono.csv';p.write_bytes(p.read_bytes().replace(b'1,M',b'10,M'))
        j=json.loads(self.receipt.read_text());j['histories']['men']['primary_sha256']=hashlib.sha256(p.read_bytes()).hexdigest();self.receipt.write_text(json.dumps(j))
        with self.assertRaisesRegex(ValueError,'Git blob'):self.eligible()

    def test_wrong_prefix_hash_and_incomplete_parser_counts_reject(self):
        p=self.data/'men_chrono_elevation.csv';p.write_text(p.read_text()+'bad')
        with self.assertRaisesRegex(ValueError,'prefix hash'):self.eligible()
        self.write_prefix();j=json.loads(self.receipt.read_text());j['histories']['men']['retained_rows']=2;self.receipt.write_text(json.dumps(j))
        with self.assertRaisesRegex(ValueError,'row count'):self.eligible()

    def test_rehashed_prefix_cannot_hide_or_substitute_accepted_identity(self):
        self.write_prefix(male_id='10')
        path = self.data / 'men_chrono_elevation.csv'
        original = path.read_bytes()
        for forged, count in [(original.splitlines(keepends=True)[0], 0),
                              (original.replace(b'10,M', b'99,M'), 1),
                              (original.replace(b'2026-12-06', b'2026-12-05'), 1)]:
            with self.subTest(forged=forged):
                path.write_bytes(forged)
                proof = json.loads(self.receipt.read_text())
                proof['histories']['men']['runtime_sha256'] = hashlib.sha256(forged).hexdigest()
                proof['histories']['men']['retained_rows'] = count
                self.receipt.write_text(json.dumps(proof))
                with self.assertRaisesRegex(ValueError, 'accepted primary metadata'):
                    self.eligible()

    def test_normal_iso_timestamp_dates_are_preserved_and_supported(self):
        for stamp in ['2026-12-06T12:34:56', '2026-12-06 12:34:56']:
            self.write_prefix(stamp=stamp)
            self.assertIn(('M','1'),self.eligible()[0])

    def test_swapped_sex_and_non_strict_dates_reject(self):
        self.write_prefix(male_sex='L')
        with self.assertRaisesRegex(ValueError,'sex mismatch'):self.eligible()
        self.write_prefix(stamp='2026-12-12')
        with self.assertRaisesRegex(ValueError,'date mismatch'):self.eligible()

    def test_lost_extra_and_fake_omission_claims_reject(self):
        keys=self.eligible()[0]
        for changed in ['lost','extra','fake']:
            a=copy.deepcopy(self.announced)
            if changed=='lost':a['unresolved']=[]
            elif changed=='extra':a['unresolved'].append({**self.omission,'candidate_id':'extra'})
            else:a['unresolved'][0]['source_url']='https://x.com/FantasyXC/status/999'
            with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,a,eligible_keys=keys)

    def test_promoter_reason_is_not_authority_and_missing_proof_stays_blocked(self):
        with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,self.announced)
        a=copy.deepcopy(self.announced);a['unresolved'][0]['reason']='operator says okay'
        with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,a,eligible_keys=self.eligible()[0])

    def test_13_known_omissions_plus_7_unknown_are_distinct_complete_partition(self):
        c=copy.deepcopy(self.candidates);c['candidates']=[];a={'entries':[],'unresolved':[]}
        for i in range(10,23):
            row={**self.candidate,'candidate_id':str(i),'canonical_athlete_id':str(i)};c['candidates'].append(row);a['unresolved'].append({**row,'kind':'candidate_not_automatically_eligible','reason':self.omission['reason']})
        c['review_exceptions']=[{'exception_id':str(i),'reason':'unknown athlete line'} for i in range(7)]
        self.assertEqual(validate_overlay([],c,a,eligible_keys=self.eligible()[0]),0);p=claim_partition(c,a)
        self.assertTrue(p['candidate_partition_complete']);self.assertEqual(p['certified_no_prediction_history_omissions'],13);self.assertEqual(p['true_unresolved_count'],7)

    def test_complete_accepted_claim_path_unchanged_and_substitution_rejects(self):
        row={**self.candidate,'status':'confirmed'};row.pop('suggested_status');a={'entries':[row],'unresolved':[]}
        self.assertEqual(validate_overlay([],self.candidates,a),1)
        a['entries'][0]['race_ids']=['52102']
        with self.assertRaises(SourceCurationError):validate_overlay([],self.candidates,a)

if __name__=='__main__':unittest.main()
