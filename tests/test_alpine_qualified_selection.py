"""Closed proposal controls; fictional receipts admitted only in scoped mocks."""
import copy,json,tempfile,unittest
from pathlib import Path
from unittest.mock import patch

from pipelines import alpine_qualified_display as display
from pipelines import alpine_qualified_selection as selection

class SelectionTests(unittest.TestCase):
    def setUp(self):
        self.entry_approvals=selection.APPROVED_SELECTION_SHA256
        temp=tempfile.TemporaryDirectory();self.addCleanup(temp.cleanup);self.root=Path(temp.name)
        self.event=dict(event_id='FIS:AL:race:100:final:L',source_namespace='FIS:AL',source_event_id='100',stage='final',sex='L',date='2025-01-02',season=2025,race=1,discipline='Slalom',source_sha256='1'*64,parser_sha256='2'*64)
        raw=display.canonical(self.event)+b'\n';(self.root/'events.jsonl').write_bytes(raw);digest=display.digest(raw)
        authority=self.root/'independent-cohort';authority.write_bytes(b'FICTIONAL EXTERNAL COHORT AUTHORITY')
        self.external={'path':str(authority),'sha256':display.digest(authority.read_bytes())}
        self.manifest={'schema_version':display.BUNDLE_SCHEMA,'source_code_sha256':selection.ENGINE_RUNTIME_SHA256,'cohort_season':2025,'predecessor_bundle_sha256':None,'files':{'event_registry':{'path':'events.jsonl','sha256':digest,'rows':1}},'expected':{'events':1},**{field:'3'*64 for field in selection.BINDINGS}}
        self.manifest.update(cohort_authority_sha256=self.external['sha256'],event_registry_sha256=digest)
        self.manifest_raw=display.canonical(self.manifest);(self.root/'manifest.json').write_bytes(self.manifest_raw)
        self.receipt={'schema_version':selection.SCHEMA,'issuer':'root','phase':'qualified_display_selection','engine_revision':selection.ENGINE_REVISION,'engine_runtime_sha256':selection.ENGINE_RUNTIME_SHA256,'consumer_revision':selection.CONSUMER_REVISION,'consumer_file_sha256':selection.CONSUMER_FILE_SHA256,'bundle_manifest_sha256':display.digest(self.manifest_raw),'cohort_season':2025,'predecessor_bundle_sha256':None,'event_scope':[self.event],'projection_components':list(selection.COMPONENTS),'arithmetic_review_sha256':'4'*64,'consumer_review_sha256':'5'*64,'site_projection_authorized':True,'rating_replay_authorized':False,'model_execution_authorized':False,'data_install_authorized':False,'publication_authorized':False,**{field:self.manifest[field] for field in selection.BINDINGS}}

    def validate(self,receipt=None,external=None):
        raw=display.canonical(receipt if receipt is not None else self.receipt);pin=display.digest(raw)
        # Fictional test-only independent admission. No real registry entry.
        with patch.object(selection,'APPROVED_SELECTION_SHA256',frozenset({pin})):
            return selection.validate_selection(self.root,self.manifest,self.external if external is None else external,raw,pin)

    def test_default_closed_even_self_consistent_root_labelled_receipt(self):
        raw=display.canonical(self.receipt)
        with self.assertRaisesRegex(ValueError,'independently approved'):
            selection.validate_selection(self.root,self.manifest,self.external,raw,display.digest(raw))
        self.assertEqual(selection.APPROVED_SELECTION_SHA256,self.entry_approvals);self.assertEqual(display.REGISTERED_ENGINES,{})

    def test_complete_fictional_selection_and_separate_ordinary_historical_scope(self):
        self.assertTrue(self.validate())
        for field in ('publication_authorized','data_install_authorized','rating_replay_authorized','model_execution_authorized'):
            changed=copy.deepcopy(self.receipt);changed[field]=True
            with self.subTest(field=field),self.assertRaises(ValueError):self.validate(changed)

    def test_rehashed_inner_mutations_reject_even_test_admission(self):
        cases={'schema':('schema_version','candidate-index/v1'),'issuer':('issuer','self'),'phase':('phase','candidate_selection'),'engine':('engine_revision','old273'),'consumer':('consumer_file_sha256','f'*64),'bundle':('bundle_manifest_sha256','f'*64),'cohort':('cohort_authority_sha256','f'*64),'identity':('identity_map_sha256','f'*64),'checkpoint':('checkpoint_sha256','f'*64),'K':('K_receipt_sha256','f'*64),'plan':('plan_sha256','f'*64),'registry':('event_registry_sha256','f'*64),'season':('cohort_season',2027),'boolseason':('cohort_season',True),'predecessor':('predecessor_bundle_sha256','f'*64),'missing_review':('arithmetic_review_sha256',None),'partial':('projection_components',['race_archives']),'denied':('site_projection_authorized',False)}
        for name,(field,value) in cases.items():
            changed=copy.deepcopy(self.receipt);changed[field]=value
            with self.subTest(name=name),self.assertRaises(ValueError):self.validate(changed)
        for field in selection.SCOPE_FIELDS:
            changed=copy.deepcopy(self.receipt);changed['event_scope'][0][field]='wrong'
            with self.subTest(native_field=field),self.assertRaises(ValueError):self.validate(changed)
        for scope in ([],[self.event,self.event]):
            changed=copy.deepcopy(self.receipt);changed['event_scope']=scope
            with self.subTest(scope_length=len(scope)),self.assertRaises(ValueError):self.validate(changed)

    def test_pins_do_not_turn_tampering_or_copied_authority_into_approval(self):
        for external in ({},{'path':self.external['path'],'sha256':'f'*64}):
            with self.subTest(external=external),self.assertRaises(ValueError):self.validate(external=external)
        raw=display.canonical(self.receipt);pin=display.digest(raw)
        with patch.object(selection,'APPROVED_SELECTION_SHA256',frozenset({pin})),self.assertRaises(ValueError):
            selection.validate_selection(self.root,self.manifest,self.external,raw+b' ',pin)
        Path(self.external['path']).write_bytes(b'MUTATED EXTERNAL AUTHORITY')
        with self.assertRaisesRegex(ValueError,'authority bytes'):self.validate()

    def test_proposed_boundary_checks_source_without_registering(self):
        from types import SimpleNamespace
        source=self.root/'fictional-engine.py';source.write_bytes(b'FICTIONAL MODULE BYTES')
        engine=SimpleNamespace(__file__=str(source),source_code_sha256=lambda:selection.ENGINE_RUNTIME_SHA256,validate_bundle=lambda *a,**k:self.manifest)
        with patch.object(selection,'ENGINE_FILE_SHA256',display.digest(source.read_bytes())):
            boundary=selection.proposed_boundary(engine)
            self.assertIs(boundary.validate_activation,selection.validate_selection)
            self.assertIs(boundary.validate_bundle,engine.validate_bundle)
            source.write_bytes(b'changed')
            with self.assertRaisesRegex(ValueError,'source pins'):selection.proposed_boundary(engine)
        self.assertEqual(display.REGISTERED_ENGINES,{})
        self.assertEqual(selection.APPROVED_SELECTION_SHA256,self.entry_approvals)

    def test_full_loader_with_fictional_independent_selection_and_saved_gate(self):
        from tests.test_alpine_qualified_display import Fixture,stamped
        fixture=Fixture(self.root/'fictional-bundle')
        fixture.manifest.update(source_code_sha256=selection.ENGINE_RUNTIME_SHA256,cohort_authority_sha256=self.external['sha256'],plan_sha256='8'*64,predecessor_bundle_sha256=None)
        for i,t in enumerate(fixture.docs['rating_transitions']):
            old=t['transition_sha256'];t={k:v for k,v in t.items() if k!='transition_sha256'};t['code_sha256']=selection.ENGINE_RUNTIME_SHA256;t=stamped(t,'transition_sha256');fixture.docs['rating_transitions'][i]=t
            for performance in fixture.docs['classified_performance']:
                if performance['rating_transition_sha256']==old:performance['rating_transition_sha256']=t['transition_sha256']
        fixture.seal();fixture.manifest['event_registry_sha256']=fixture.manifest['files']['event_registry']['sha256'];fixture.seal()
        receipt=copy.deepcopy(self.receipt)
        receipt.update({field:fixture.manifest[field] for field in selection.BINDINGS})
        receipt.update(bundle_manifest_sha256=fixture.manifest_sha,event_scope=[{k:e[k] for k in selection.SCOPE_FIELDS} for e in fixture.docs['event_registry']])
        raw=display.canonical(receipt);receipt_path=self.root/'fictional-selection.json';receipt_path.write_bytes(raw);pin=display.digest(raw);calls=[]
        def saved_gate(root,expected,*,cohort_inputs):
            # Fictional gate only: actual corrected engine+external authority
            # compatibility is separately proved by the retained paired packet.
            self.assertEqual(cohort_inputs,self.external);self.assertEqual(expected,fixture.manifest_sha);calls.append('saved');return fixture.manifest
        boundary=display.EngineBoundary(selection.ENGINE_RUNTIME_SHA256,saved_gate,selection.validate_selection)
        with patch.dict(display.REGISTERED_ENGINES,{'FICTIONAL':boundary},clear=True),patch.object(selection,'APPROVED_SELECTION_SHA256',frozenset({pin})):
            view=display.load_qualified_bundle(fixture.root,fixture.manifest_sha,engine_id='FICTIONAL',cohort_inputs=self.external,activation_receipt=receipt_path,expected_activation_sha256=pin)
        self.assertEqual(calls,['saved']);self.assertEqual(len(view['events'][0]['rows']),5)
        self.assertEqual(view['activation_receipt_sha256'],pin);self.assertFalse(view['publication_performed'])
        self.assertEqual(display.REGISTERED_ENGINES,{})
        self.assertEqual(selection.APPROVED_SELECTION_SHA256,self.entry_approvals)

    def test_changed_member_and_manifest_reject_and_no_writer(self):
        (self.root/'events.jsonl').write_bytes(b'{}\n')
        with self.assertRaisesRegex(ValueError,'member hash'):self.validate()
        (self.root/'manifest.json').write_bytes(self.manifest_raw+b' ')
        with self.assertRaisesRegex(ValueError,'validated bytes'):self.validate()
        self.assertEqual(set(p.name for p in self.root.iterdir()),{'events.jsonl','manifest.json','independent-cohort'})

if __name__=='__main__':unittest.main()
