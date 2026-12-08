"""Fast fictional proof-join tests. Actual engine pairing is a separate harness."""
from copy import deepcopy
import hashlib,json
from pathlib import Path
from types import SimpleNamespace
import tempfile,unittest
from unittest.mock import patch
from pipelines import alpine_nine_qualified as nine, alpine_qualified_display as display
from tests.test_alpine_qualified_display import Fixture

class SourceFixture:
    def __init__(self,root):
        self.f=Fixture(root);self.root=root;self.docs=self.f.docs;self.calls=[]
        self.plan={'schema_version':'nordicnumbers.alpine-persisted-repair-plan/v1','season':2027,'source_code_sha256':nine.ENGINE_RUNTIME,'expected':self.f.manifest['expected'],'predecessor_bundle_sha256':None,'input_vintage':'FICTIONAL','identity_reconciliation':{'external':'FICTIONAL'}}
        for e in self.docs['event_registry']:e.update(season=2027,date='2026-11-01')
        for r in self.docs['observations']:r.update(season=2027,date='2026-11-01')
        # These unit tests isolate proof comparisons, not the generic projection
        # or numerical producer. The actual source pairing exercises both.
        states={('L',r['canonical_athlete_id']):deepcopy(r) for r in self.docs['latest_rating_state']}
        self.docs['checkpoint']=[states[k] for k in sorted(states)]
        self.legacy={(p['event_id'],p['sex'],p['canonical_athlete_id']):deepcopy(p['legacy_row']) for p in self.docs['classified_performance']}
        for row in self.legacy.values():row.update(Points='100',Birthday='FICTIONAL ORIGINAL')
        for p in self.docs['classified_performance']:p['legacy_row']=deepcopy(self.legacy[(p['event_id'],p['sex'],p['canonical_athlete_id'])])
        self.docs['identity_map']=[{'sex':'L','canonical_athlete_id':str(i)} for i in range(1,6)]
        self.history={s:{'sha256':s*64,'prefix_sha256':'a'*64,'prefix_size':1,'prefix_count':1,'fields':['ID','Birthday','Points'],'k_history':[]} for s in ('M','L')}
        self.prepared={'registry':deepcopy(self.docs['event_registry']),'observations':deepcopy(self.docs['observations']),'identity_map':deepcopy(self.docs['identity_map']),'identity_map_sha256':'3'*64,'states':states,'histories':self.history,'legacy':self.legacy,'archive_authority_files':{}}
        self.k={'policy':'existing_formula_corrected_full_suffix','causal_prefix_certified':False,'by_sex':{}}
        for sex,h in self.history.items():
            suffix=[{'season':2027,'distance':r['discipline']} for r in self.docs['observations'] if r['sex']==sex and r['elo_eligible']]
            self.k['by_sex'][sex]={'factors':{'Elo':3},'eligible_suffix_rows':len(suffix),'history_sha256':h['sha256'],'prefix_rowset_sha256':h['prefix_sha256'],'suffix_rowset_sha256':display.digest(display.canonical(suffix))}
        self.plan_path=root/'original-plan.json';self.plan_path.write_bytes(display.canonical(self.plan));self.ref={'path':str(self.plan_path),'sha256':display.digest(self.plan_path.read_bytes())}
        self.f.manifest.update(schema_version=nine.LEGACY_SCHEMA,source_code_sha256=nine.ENGINE_RUNTIME,plan_sha256=self.ref['sha256'],predecessor_bundle_sha256=None,input_vintage='FICTIONAL',source_history_sha256={s:h['sha256'] for s,h in self.history.items()},prefix_bytes_sha256={s:h['prefix_sha256'] for s,h in self.history.items()},checkpoint_sha256=display.digest(self.jsonl(self.docs['checkpoint'])))
        self.f.seal();kraw=display.canonical(self.k)+b'\n';(root/'k.json').write_bytes(kraw)
        self.f.manifest['files']['K_receipt']={'path':'k.json','sha256':display.digest(kraw),'rows':None};self.f.manifest['K_receipt_sha256']=display.digest(kraw)
        for sex,label in [('M','men'),('L','ladies')]:
            raw=sex.encode();(root/(label+'.csv')).write_bytes(raw);self.f.manifest['files'][label+'_classified_history']={'path':label+'.csv','sha256':display.digest(raw),'rows':0}
        self.save_manifest()
        eligible=sorted(({'event_id':r['event_id'],'sex':r['sex'],'canonical_athlete_id':r['canonical_athlete_id']} for r in self.docs['observations'] if r['elo_eligible']),key=lambda r:(r['event_id'],r['sex'],r['canonical_athlete_id']))
        self.scope={'expected':self.plan['expected'],'registry_sha256':display.digest(self.jsonl(self.prepared['registry'])),'identity_map_sha256':'3'*64,'canonical_keys_sha256':display.digest(display.canonical([{'sex':s,'canonical_athlete_id':c} for s,c in sorted(states)])),'eligible_field_sha256':display.digest(display.canonical(eligible))}
        self.engine=SimpleNamespace(PLAN_SCHEMA=self.plan['schema_version'],read_plan=self.read_plan,prepare_inputs=self.prepare,validate_bundle=self.saved,jsonl_bytes=self.jsonl,canonical_bytes=display.canonical,object_hash=lambda x:display.digest(display.canonical(x)),calculate_k_factors=lambda *a:{'Elo':3},history_input=lambda ref,root,sex,**kw:deepcopy(self.history[sex]))
    @staticmethod
    def jsonl(rows):return b''.join(display.canonical(r)+b'\n' for r in rows)
    def save_manifest(self):
        raw=display.canonical(self.f.manifest);(self.root/'manifest.json').write_bytes(raw);self.sha=display.digest(raw)
    def read_plan(self,path,sha):self.calls.append('original-plan');assert sha==self.ref['sha256'];return deepcopy(self.plan)
    def prepare(self,plan,root,**kw):self.calls.append('original-prepare');assert kw=={'initialize_archive_states':True,'initialize_stream_states':True};return deepcopy(self.prepared)
    def saved(self,root,sha,**kw):self.calls.append('saved');assert kw=={'reconciliation_inputs':self.plan['identity_reconciliation'],'cohort_inputs':None};return deepcopy(self.f.manifest)
    def validate(self):return nine.validate_original_bundle(self.engine,self.root,self.sha,original_plan=self.ref,scope=self.scope)
    def replace_member(self,name,change):
        ref=self.f.manifest['files'][name];path=self.root/ref['path'];rows=[json.loads(line) for line in path.read_bytes().splitlines()];change(rows);raw=self.jsonl(rows);path.write_bytes(raw);ref.update(sha256=display.digest(raw),rows=len(rows));self.save_manifest()

class SupportedNineTests(unittest.TestCase):
    def fixture(self):
        temp=tempfile.TemporaryDirectory();self.addCleanup(temp.cleanup);return SourceFixture(Path(temp.name))
    def test_existing_registry_stays_closed_before_any_source_read(self):
        with self.assertRaisesRegex(ValueError,'runtime disabled'):nine.load_supported_nine(Path('/no-bundle'),'x',engine_id='unissued',activation_receipt=Path('/no-receipt'),expected_activation_sha256='x')
        self.assertEqual(display.REGISTERED_ENGINES,{})
    def test_boundary_binds_external_plan_without_automatic_registration(self):
        f=self.fixture();source=f.root/'fictional-engine.py';source.write_bytes(b'FICTIONAL SOURCE')
        f.engine.__file__=str(source);f.engine.source_code_sha256=lambda:nine.ENGINE_RUNTIME
        with patch.object(nine,'ENGINE_FILE',display.digest(source.read_bytes())),patch.object(nine,'SUPPORTED',f.scope):
            with self.assertRaisesRegex(ValueError,'selection validator'):
                nine.supported_boundary(f.engine,original_plan=f.ref,validate_selection=None)
            boundary=nine.supported_boundary(f.engine,original_plan=f.ref,validate_selection=lambda *a:False)
        with self.assertRaisesRegex(ValueError,'cannot replace'):
            boundary.validate_bundle(f.root,f.sha,cohort_inputs={**f.ref,'sha256':'f'*64})
        self.assertEqual(f.calls,[]);self.assertEqual(display.REGISTERED_ENGINES,{})

    def test_proofs_compare_to_independent_originals_and_use_legacy_validator(self):
        f=self.fixture();self.assertEqual(f.validate(),f.f.manifest);self.assertEqual(f.calls,['original-plan','original-prepare','saved'])
        self.assertNotIn('cohort_authority_sha256',f.plan)
    def test_rehashed_full_native_points_and_birthday_reject(self):
        for field in ('Points','Birthday'):
            with self.subTest(field=field):
                f=self.fixture();f.replace_member('classified_performance',lambda rows:rows[0]['legacy_row'].update({field:'CHANGED'}))
                with self.assertRaisesRegex(ValueError,'full native row'):f.validate()
    def test_rehashed_whole_source_checkpoint_identity_and_coverage_reject(self):
        cases={'event_registry':lambda r:r[0].update(source_sha256='f'*64),'observations':lambda r:r[0].update(fis_code='999'),'identity_map':lambda r:r[0].update(canonical_athlete_id='999'),'checkpoint':lambda r:r[0]['ratings'].update(Elo=999)}
        for member,change in cases.items():
            with self.subTest(member=member):
                f=self.fixture();f.replace_member(member,change)
                with self.assertRaises(ValueError):f.validate()
    def test_rehashed_original_prefix_attribution_and_K_reject(self):
        f=self.fixture();f.f.manifest['prefix_bytes_sha256']['M']='f'*64;f.save_manifest()
        with self.assertRaisesRegex(ValueError,'prefix'):f.validate()
        f=self.fixture();ref=f.f.manifest['files']['K_receipt'];changed=deepcopy(f.k);changed['by_sex']['L']['factors']['Elo']=4;raw=display.canonical(changed)+b'\n';(f.root/ref['path']).write_bytes(raw);ref['sha256']=display.digest(raw);f.f.manifest['K_receipt_sha256']=ref['sha256'];f.save_manifest()
        with self.assertRaisesRegex(ValueError,'Saved K'):f.validate()
    def test_external_original_plan_cannot_be_replaced_or_scope_extended(self):
        f=self.fixture();f.plan_path.write_bytes(f.plan_path.read_bytes()+b' ')
        with self.assertRaisesRegex(ValueError,'plan pin'):f.validate()
        f=self.fixture();f.prepared['registry'][0]['date']='2026-12-01';f.scope['registry_sha256']=display.digest(f.jsonl(f.prepared['registry']))
        with self.assertRaisesRegex(ValueError,'Later event'):f.validate()

if __name__=='__main__':unittest.main()
