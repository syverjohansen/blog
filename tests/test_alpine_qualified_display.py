"""Tiny fictional join/authority-boundary controls; NO real engine or rating run.

The test-only EngineBoundary uses an opaque fictional authority, not a proposed
production activation schema. REGISTERED_ENGINES remains empty outside mocks.
"""
import copy
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from pipelines import alpine_qualified_display as m

H='a'*64

def stamped(value,field):
    result=copy.deepcopy(value);result[field]=m.digest(m.canonical(result));return result

def vector(value):return {s:value for s in m.STREAMS}

class Fixture:
    def __init__(self,root):
        self.root=root;self.docs={};self.calls=[]
        event=dict(event_id='FIS:AL:race:100:final:L',source_namespace='FIS:AL',source_event_id='100',stage='final',sex='L',date='2025-01-02',season=2025,race=1,discipline='Slalom',source_sha256='1'*64,parser_sha256='2'*64)
        self.docs['event_registry']=[event];self.docs['observations']=[];self.docs['rating_transitions']=[];self.docs['classified_performance']=[];self.docs['latest_rating_state']=[]
        statuses=['FINISHED','FINISHED','DNS2','DNQ','DNF1','DNS1']
        for i,status in enumerate(statuses,1):
            cid=str(i) if status!='DNS1' else None
            r={**event,'canonical_athlete_id':cid,'fis_competitor_id':str(1000+i),'fis_code':str(2000+i),'name':'Fictional '+str(i),'nation':'FIX','official_place':1 if status=='FINISHED' else None,'result_status':status,'run1_status':'COMPLETE' if i<5 else status[:-1],'run2_status':'COMPLETE' if status=='FINISHED' else 'DNS' if status=='DNS2' else 'NOT_QUALIFIED' if status=='DNQ' else 'NOT_REACHED','run1_time':'50.00' if i<5 else None,'run2_time':'50.00' if status=='FINISHED' else None,'total_time':'1:40.00' if status=='FINISHED' else None,'elo_order':1 if i<3 else i if status!='DNS1' else None,'elo_group':m.GROUPS[status],'elo_eligible':status!='DNS1','placing_points_eligible':status=='FINISHED','identity_map_sha256':'3'*64}
            self.docs['observations'].append(stamped(r,'observation_sha256'))
        rowset=m.digest(m.canonical(self.docs['observations']))
        for r in self.docs['observations']:
            if not r['elo_eligible']:continue
            pre=vector(1300);post=vector(1300)
            # Explicit fictional numbers exercise projection, NOT Elo arithmetic.
            post['Elo']=1301;post['Slalom_Elo']=1301;post['Tech_Elo']=1301
            state=stamped({'sex':'L','canonical_athlete_id':r['canonical_athlete_id'],'ratings':post,'last_event':{k:event[k] for k in m.EVENT}},'state_sha256')
            t=stamped({**{k:event[k] for k in m.EVENT},**{k:r[k] for k in ('canonical_athlete_id','fis_competitor_id','fis_code','result_status','elo_order','elo_group')},'elo_eligible':True,'pre_ratings':pre,'post_ratings':post,'predecessor_state_sha256':'4'*64,'post_state':state,'post_state_sha256':state['state_sha256'],'observation_sha256':r['observation_sha256'],'checkpoint_sha256':'5'*64,'identity_map_sha256':'3'*64,'K_receipt_sha256':'6'*64,'code_sha256':H,'input_rowset_sha256':rowset},'transition_sha256')
            self.docs['rating_transitions'].append(t);self.docs['latest_rating_state'].append(state)
            if r['placing_points_eligible']:
                self.docs['classified_performance'].append({**{k:event[k] for k in m.EVENT},'canonical_athlete_id':r['canonical_athlete_id'],'official_place':r['official_place'],'placing_points_eligible':True,'observation_sha256':r['observation_sha256'],'rating_transition_sha256':t['transition_sha256'],'pre_ratings':pre,'post_ratings':post,'legacy_row':{'ID':r['canonical_athlete_id'],'Sex':'L','Place':str(r['official_place']),'Birthday':'PRIVATE FIXTURE NOT EXPORTED','Points':'100'}})
        self.manifest={'schema_version':m.BUNDLE_SCHEMA,'source_code_sha256':H,'cohort_authority_sha256':'7'*64,'cohort_season':2025,'identity_map_sha256':'3'*64,'checkpoint_sha256':'5'*64,'K_receipt_sha256':'6'*64,'expected':{'events':1,'observations':6,'rating_eligible':5,'classified_performance':2},'files':{},'publication_ready':False,'production_selection':False}
        self.seal()

    def seal(self):
        self.root.mkdir(exist_ok=True)
        for name,rows in self.docs.items():
            raw=b''.join(m.canonical(row)+b'\n' for row in rows);path=name+'.jsonl';(self.root/path).write_bytes(raw)
            self.manifest['files'][name]={'path':path,'rows':len(rows),'sha256':m.digest(raw)}
        raw=m.canonical(self.manifest);(self.root/'manifest.json').write_bytes(raw);self.manifest_sha=m.digest(raw)
        # This opaque test authorization is intentionally NOT a runtime schema.
        self.authority={'test_external_manifest':self.manifest_sha,'test_external_cohort':'7'*64}
        self.receipt=self.root/'fixture-accepted-receipt';self.receipt.write_bytes(b'FICTIONAL RECEIPT FOR '+self.manifest_sha.encode());self.receipt_sha=m.digest(self.receipt.read_bytes())

    def saved_validator(self,root,expected,*,cohort_inputs):
        self.calls.append('saved_validator')
        m.require(cohort_inputs==self.authority,'External fixture authority mismatch')
        m.require(expected==self.authority['test_external_manifest'],'Externally pinned original bundle mismatch')
        return m.parse((root/'manifest.json').read_bytes())

    def activation_validator(self,root,manifest,cohort_inputs,receipt,expected):
        self.calls.append('activation_validator')
        return receipt==b'FICTIONAL RECEIPT FOR '+self.authority['test_external_manifest'].encode() and expected==self.receipt_sha

    def load(self,**kw):
        args=dict(engine_id='FICTIONAL_TEST_ONLY',cohort_inputs=self.authority,activation_receipt=self.receipt,expected_activation_sha256=self.receipt_sha);args.update(kw)
        boundary=m.EngineBoundary(H,self.saved_validator,self.activation_validator)
        with patch.dict(m.REGISTERED_ENGINES,{'FICTIONAL_TEST_ONLY':boundary},clear=True):
            return m.load_qualified_bundle(self.root,self.manifest_sha,**args)

class QualifiedDisplayTests(unittest.TestCase):
    def fixture(self):
        temporary=tempfile.TemporaryDirectory();self.addCleanup(temporary.cleanup);return Fixture(Path(temporary.name))

    def test_runtime_closed_without_registration(self):
        with self.assertRaisesRegex(ValueError,'runtime disabled'):
            m.load_qualified_bundle(Path('/does-not-exist'),'x',engine_id='PR194',cohort_inputs={},activation_receipt=Path('/no-receipt'),expected_activation_sha256='x')
        self.assertEqual(m.REGISTERED_ENGINES,{})

    def test_complete_projection_native_ratings_performance_ties_and_dns(self):
        f=self.fixture();view=f.load();rows=view['events'][0]['rows']
        self.assertEqual(f.calls,['saved_validator','activation_validator'])
        self.assertEqual((view['events'][0]['observation_count'],len(rows)),(6,5))
        self.assertEqual([r['official_place'] for r in rows],[1,1,None,None,None])
        self.assertIn('DNS2',[r['result_status'] for r in rows]);self.assertNotIn('DNS1',[r['result_status'] for r in rows])
        self.assertEqual((rows[0]['id'],rows[0]['fis_competitor_id'],rows[0]['fis_code']),(1,'1001','2001'))
        self.assertEqual((rows[0]['previous_elo'],rows[0]['new_elo'],rows[0]['change']),(1300,1301,1))
        self.assertEqual(sum(len(a['rating_history']) for a in view['athletes']),5)
        self.assertEqual(sum(len(a['official_results']) for a in view['athletes']),2)
        self.assertTrue(all(a['current_ratings']['Elo']==1301 for a in view['athletes']))
        self.assertNotIn('Birthday',json.dumps(view));self.assertNotIn('legacy_row',json.dumps(view));self.assertNotIn('Points',json.dumps(view))
        self.assertFalse(view['publication_performed'])

    def test_derived_rating_change_must_be_finite(self):
        for before,after,allowed in ((-1e308,1e308,False),(-1e100,1e100,True)):
            with self.subTest(before=before,after=after):
                f=self.fixture();t=f.docs['rating_transitions'][0]
                t['pre_ratings']=vector(before);t['post_ratings']=vector(after)
                state=copy.deepcopy(t['post_state']);state.pop('state_sha256');state['ratings']=t['post_ratings'];state=stamped(state,'state_sha256')
                t.update(post_state=state,post_state_sha256=state['state_sha256']);t.pop('transition_sha256');t=stamped(t,'transition_sha256');f.docs['rating_transitions'][0]=t
                for i,s in enumerate(f.docs['latest_rating_state']):
                    if s['canonical_athlete_id']==t['canonical_athlete_id']:f.docs['latest_rating_state'][i]=state
                for p in f.docs['classified_performance']:
                    if p['canonical_athlete_id']==t['canonical_athlete_id']:p.update(pre_ratings=t['pre_ratings'],post_ratings=t['post_ratings'],rating_transition_sha256=t['transition_sha256'])
                f.seal()
                if allowed:
                    result=f.load();self.assertEqual(result['events'][0]['rows'][0]['change'],after-before);m.canonical(result)
                else:
                    with self.assertRaisesRegex(ValueError,'Nonfinite displayed rating change'):f.load()

    def test_successor_event_athlete_history_and_state_predecessor(self):
        f=self.fixture();first=f.docs['event_registry'][0]
        event={**first,'event_id':'FIS:AL:race:101:final:L','source_event_id':'101','date':'2025-01-03','race':2}
        f.docs['event_registry'].append(event)
        observations=[]
        for old in f.docs['observations']:
            r={k:v for k,v in old.items() if k!='observation_sha256'};r.update(event);observations.append(stamped(r,'observation_sha256'))
        rowset=m.digest(m.canonical(observations));transitions=[];performance=[];states=[]
        for old in f.docs['rating_transitions']:
            r=next(r for r in observations if r['canonical_athlete_id']==old['canonical_athlete_id'])
            state=copy.deepcopy(old['post_state']);state.pop('state_sha256');state['last_event']={k:event[k] for k in m.EVENT};state['ratings']['Elo']+=1;state=stamped(state,'state_sha256')
            t={k:copy.deepcopy(v) for k,v in old.items() if k!='transition_sha256'}
            t.update({k:event[k] for k in m.EVENT});t.update(pre_ratings=old['post_ratings'],post_ratings=state['ratings'],predecessor_state_sha256=old['post_state_sha256'],post_state=state,post_state_sha256=state['state_sha256'],observation_sha256=r['observation_sha256'],input_rowset_sha256=rowset)
            transitions.append(stamped(t,'transition_sha256'));states.append(state)
            if r['placing_points_eligible']:
                oldp=next(p for p in f.docs['classified_performance'] if p['canonical_athlete_id']==r['canonical_athlete_id'])
                p=copy.deepcopy(oldp);p.update({k:event[k] for k in m.EVENT});p.update(observation_sha256=r['observation_sha256'],rating_transition_sha256=transitions[-1]['transition_sha256'],pre_ratings=t['pre_ratings'],post_ratings=t['post_ratings']);performance.append(p)
        f.docs['observations']+=observations;f.docs['rating_transitions']+=transitions;f.docs['classified_performance']+=performance;f.docs['latest_rating_state']=states
        f.manifest['expected']={'events':2,'observations':12,'rating_eligible':10,'classified_performance':4};f.seal()
        view=f.load();self.assertEqual(len(view['events']),2)
        self.assertTrue(all(len(a['rating_history'])==2 and a['current_ratings']['Elo']==1302 for a in view['athletes']))
        f.docs['rating_transitions'][5]['predecessor_state_sha256']='f'*64
        t=f.docs['rating_transitions'][5];f.docs['rating_transitions'][5]=stamped({k:v for k,v in t.items() if k!='transition_sha256'},'transition_sha256')
        # Reseal matching performance too: failure must be state-chain specific.
        f.docs['classified_performance'][2]['rating_transition_sha256']=f.docs['rating_transitions'][5]['transition_sha256'];f.seal()
        with self.assertRaisesRegex(ValueError,'state chain'):f.load()

    def test_authorities_mandatory_and_never_boolean_manifest_approval(self):
        for change in ('missing_external','wrong_external','wrong_receipt','validator_reject','activation_reject','wrong_runtime'):
            with self.subTest(change=change):
                f=self.fixture();args={}
                if change=='missing_external':args['cohort_inputs']={}
                if change=='wrong_external':args['cohort_inputs']={'test_external_manifest':'f'*64}
                if change=='wrong_receipt':args['expected_activation_sha256']='f'*64
                if change=='validator_reject':f.saved_validator=lambda *a,**k:(_ for _ in ()).throw(ValueError('Source proof failed'))
                if change=='activation_reject':f.activation_validator=lambda *a:False
                if change=='wrong_runtime':f.manifest['source_code_sha256']='f'*64;f.seal()
                with self.assertRaises(ValueError):f.load(**args)

    def test_rehashed_bundle_cannot_replace_independent_external_authority(self):
        f=self.fixture();old=copy.deepcopy(f.authority);old_receipt=f.receipt.read_bytes();old_receipt_sha=f.receipt_sha
        f.docs['rating_transitions'][0]['pre_ratings']['Elo']=9999;f.seal()
        f.receipt.write_bytes(old_receipt);f.receipt_sha=old_receipt_sha;f.authority=old
        with self.assertRaisesRegex(ValueError,'original bundle'):f.load()

    def test_resealed_inner_join_mutations_reject_after_test_authority(self):
        # Reissue fictional fixture pins to exercise join checks independently of
        # envelope hashing. This does NOT simulate actual authority adoption.
        cases={
            'missing_transition':lambda f:f.docs['rating_transitions'].pop(),
            'duplicate_transition':lambda f:f.docs['rating_transitions'].append(copy.deepcopy(f.docs['rating_transitions'][0])),
            'missing_performance':lambda f:f.docs['classified_performance'].pop(),
            'extra_terminal_performance':lambda f:f.docs['classified_performance'].append({**copy.deepcopy(f.docs['classified_performance'][0]),'canonical_athlete_id':'3'}),
            'foreign_event':lambda f:f.docs['rating_transitions'][0].update(source_event_id='999'),
            'native_mismatch':lambda f:f.docs['rating_transitions'][0].update(fis_code='999'),
            'wrong_observation':lambda f:f.docs['rating_transitions'][0].update(observation_sha256='f'*64),
            'wrong_checkpoint':lambda f:f.docs['rating_transitions'][0].update(checkpoint_sha256='f'*64),
            'wrong_latest':lambda f:f.docs['latest_rating_state'][0]['ratings'].update(Elo=999),
            'wrong_performance':lambda f:f.docs['classified_performance'][0].update(official_place=99),
            'foreign_observation':lambda f:f.docs['observations'][0].update(event_id='FIS:AL:race:999:final:L'),
            'terminal_place':lambda f:f.docs['observations'][2].update(official_place=3),
            'duplicate_native':lambda f:f.docs['observations'][1].update(fis_competitor_id='1001'),
            'null_eligible_identity':lambda f:f.docs['observations'][2].update(canonical_athlete_id=None),
            'wrong_season':lambda f:f.manifest.update(cohort_season=2026),
            'nonfinite':lambda f:f.docs['rating_transitions'][0]['pre_ratings'].update(Elo=float('inf')),
        }
        for name,mutate in cases.items():
            with self.subTest(name=name):
                f=self.fixture();mutate(f)
                for logical,field in [('observations','observation_sha256'),('rating_transitions','transition_sha256'),('latest_rating_state','state_sha256')]:
                    for i,r in enumerate(f.docs[logical]):
                        f.docs[logical][i]=stamped({k:v for k,v in r.items() if k!=field},field) if name!='nonfinite' else r
                if name=='nonfinite':
                    with self.assertRaises(ValueError):f.seal()
                    continue
                f.seal()
                with self.assertRaises((ValueError,KeyError)):f.load()

    def test_member_corruption_path_duplicate_json_and_receipt_race_reject(self):
        for kind in ('bytes','path','symlink','duplicate_json','receipt_changed'):
            with self.subTest(kind=kind):
                f=self.fixture()
                if kind=='bytes':(f.root/'observations.jsonl').write_bytes(b'{}\n')
                if kind=='path':f.manifest['files']['observations']['path']='../outside';raw=m.canonical(f.manifest);(f.root/'manifest.json').write_bytes(raw);f.manifest_sha=m.digest(raw);f.authority['test_external_manifest']=f.manifest_sha;f.receipt.write_bytes(b'FICTIONAL RECEIPT FOR '+f.manifest_sha.encode());f.receipt_sha=m.digest(f.receipt.read_bytes())
                if kind=='symlink':
                    (f.root/'observations.jsonl').rename(f.root/'other');(f.root/'observations.jsonl').symlink_to(f.root/'other')
                if kind=='duplicate_json':
                    raw=(f.root/'manifest.json').read_bytes();raw=raw[:-1]+b',"cohort_season":2025}';(f.root/'manifest.json').write_bytes(raw);f.manifest_sha=m.digest(raw)
                if kind=='receipt_changed':
                    def change(*a):f.receipt.write_bytes(b'changed');return True
                    f.activation_validator=change
                with self.assertRaises((ValueError,KeyError)):f.load()

if __name__=='__main__':unittest.main()
