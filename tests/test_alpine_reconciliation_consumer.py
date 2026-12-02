"""Fictional source/control snapshots only. No real histories or producer imports."""
import copy
import csv
import gzip
import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import time
import unittest
import zlib
from unittest.mock import patch

from pipelines import alpine_reconciliation_authority as r
from pipelines import alpine_archive_authority as a
from pipelines import alpine_hosted_inputs as hosted


def blob(value):return json.dumps(value,sort_keys=True,ensure_ascii=False,indent=2).encode()+b'\n'
def html_bio():
    return ''.join('<li id="'+k+'"><span class="profile-info__value">'+v+'</span></li>'
                   for k,v in [('FIS Code','715185'),('Gender','Female'),('Birthdate','14-05-2003')])
def profile_row(event,day,city,discipline,place):
    return '<a class="table-row" href="https://www.fis-ski.com/x?competitorid=245736&amp;raceid='+event+'">'+''.join(
        '<div class="'+cls+'">'+v+'</div>' for cls,v in [
        ('g-xs-4 g-sm-4 g-md-4 g-lg-4 justify-left',day),('g-md g-lg justify-left hidden-sm-down',city),
        ('g-md-3 g-lg-3 justify-left hidden-sm-down',discipline),('g-xs-24 g-sm g-md g-lg justify-right',place)])+'</a>'


class Fictional:
    def __init__(self,root):
        self.root=root;self.paths={};self.specs={};self.controls={};self.data={}
        production_index=json.loads((r.RESOURCES/'witness-transport.json').read_bytes())
        obligation=copy.deepcopy(json.loads((r.RESOURCES/'semantic-obligations.json').read_bytes()))
        columns=['ID','Sex','Skier','Nation','Birthday','Date','Season','Race','Distance','Place','Event','City','Country']
        rows=[]
        for i,(event,day,city,disc,place) in enumerate([
            ('104444','2021-02-18',"Cortina d'Ampezzo",'Giant Slalom','44'),
            ('104635','2021-03-09','Bansko','Giant Slalom','35'),
            ('104637','2021-03-10','Bansko','Slalom','32'),
            ('122898','2025-02-15','Fictional venue','Slalom','32')],2):
            rows.append(dict(zip(columns,['4180','L','Fictional spelling','FIC','2003-01-01',day,'2025' if event=='122898' else '2021',str(i),disc,place,'WSC',city,'Fictional'])))
        csvtext=io.StringIO(newline='');w=csv.DictWriter(csvtext,columns);w.writeheader();w.writerows(rows)
        catalog=csvtext.getvalue().encode();source='elo/python/alpine/polars/excel365/ladies_chrono.csv'
        archive='elo/python/alpine/polars/excel365/all_ladies_scrape.csv'
        self.rows=rows
        profile=html_bio()+''.join(profile_row(ev,day,city,disc,place) for ev,day,city,disc,place in [
            ('104444','18-02-2021',"Cortina d'Ampezzo",'Giant Slalom','44'),('104635','09-03-2021','Bansko','Giant Slalom','35'),('104637','10-03-2021','Bansko','Slalom','32')])
        raw2021=profile.encode();raw2025=html_bio().encode()
        rawbio=html_bio().encode();cells=['32','79','715185','Fictional Athlete','2003','FIC','1:16.12','1:14.79','2:30.91','+32.91','203.60']
        final=('<select id="raceid"><option selected value="122898">Final</option></select><div class="event-header__date"><span data-date="2025-02-15"></span></div><div class="event-header__kind">Women Slalom</div><div class="table__head">'+obligation['required_native_final']['literal_header']+'</div><a class="table-row" href="https://www.fis-ski.com/x?competitorid=245736"><div class="g-row justify-sb">'+''.join('<div>'+x+'</div>' for x in cells)+'</div></a>').encode()
        self.data.update({'raw_official_body:245736.html.gz':gzip.compress(rawbio,mtime=0),
            'raw_official_body:245736-2021-results.html.gz':gzip.compress(raw2021,mtime=0),
            'raw_official_body:245736-2025-results.html.gz':gzip.compress(raw2025,mtime=0),
            'raw_official_body:FIS-122898.html':final,'existing_ladies_primary':catalog,'existing_ladies_archive':catalog})
        for year in (2021,2025):self.data[f'original_acquisition_receipt:245736-{year}-results.receipt.json']=blob({'status':200,'error_type':'ValueError'})
        self.data['original_acquisition_receipt:245736.receipt.json']=blob({'status':200})
        expected=obligation['required_profile_bridges']
        for bridge in expected:
            e=bridge['official_profile_event'];index={'104444':0,'104635':1,'104637':2}[e['source_event_id']];row=rows[index]
            e['body_sha256']=r.digest(raw2021)
            bridge['accepted_csv_line']=index+2;bridge['accepted_full_row_sha256']=a.hash_value(row)
            bridge['accepted_name']=row['Skier'];bridge['accepted_nation']=row['Nation'];bridge['accepted_Birthday']=row['Birthday']
        direct=obligation['required_native_final'];direct['literal_cells']=cells;direct['source_html_sha256']=r.digest(final)
        direct['accepted_stored_row']={**rows[3],'accepted_source_row':5};direct['accepted_row_full_sha256']=a.hash_value(rows[3])
        recovery=[]
        for year,raw in [(2021,raw2021),(2025,raw2025)]:
            name=f'245736-{year}-results'
            recovery.append({'requested_season':year,'original_attempt_receipt':name+'.receipt.json',
                'original_attempt_receipt_sha256':r.digest(self.data['original_acquisition_receipt:'+name+'.receipt.json']),
                'no_network_retry':True,'sha256':r.digest(raw),'compressed_sha256':r.digest(self.data['raw_official_body:'+name+'.html.gz']),
                'bytes':len(raw),'url':f'https://www.fis-ski.com/x?sectorcode=AL&competitorid=245736&seasoncode={year}&limit=50'})
        presence={'catalog_identity_records':[{'source_path':path,'rows':[{'csv_line':i,'full_row_sha256':a.hash_value(row),**row} for i,row in enumerate(rows,2)]} for path in (source,archive)]}
        self.data['priority_payload:accepted-presence.json']=blob(presence)
        self.data['priority_payload:receipt-recovery.json']=blob(recovery)
        for role in production_index['exact_roles']:
            if role.startswith('priority_payload:') and role not in self.data:self.data[role]=blob({'fictional':True})
        manifest={role.split(':',1)[1]:r.digest(data) for role,data in self.data.items() if role.startswith('priority_payload:')}
        self.data['priority_evidence_manifest']=blob(manifest)
        self.index=copy.deepcopy(production_index)
        for item in self.index['witnesses']:
            role=item['role'];data=self.data[role];decoded=gzip.decompress(data) if item['codec']=='gzip' else data
            item.update(sha256=r.digest(data),bytes=len(data),decoded_sha256=r.digest(decoded),decoded_bytes=len(decoded),cas_path='sha256/'+r.digest(data))
            path=root/('w-'+str(len(self.specs)));path.write_bytes(data)
            self.specs[role]={'kind':'FILE','path':str(path)}
        resource=root/'resources';resource.mkdir();self.resource=resource
        self.d=blob(obligation);self.index['semantic_obligations_sha256']=r.digest(self.d);self.w=blob(self.index)
        (resource/'semantic-obligations.json').write_bytes(self.d);(resource/'witness-transport.json').write_bytes(self.w)
        ev={'event_id':'FIS:AL:race:131579:final:L','source_namespace':'FIS:AL','source_event_id':'131579','stage':'final','sex':'L','date':'2026-11-14','season':2027,'race':2,'discipline':'Slalom'}
        self.observations=[{**ev,'canonical_athlete_id':'4180','fis_competitor_id':'245736','fis_code':'715185','elo_eligible':True}]
        scope={'expected_eligible_rows':1,'expected_unique_keys':1}
        policy={'schema_id':'nordicnumbers.alpine-existing-identity-reconciliation-authority/v1','issuer':'root','role':'reviewed_existing_primary_identity_reconciliation','status':'approved_for_reviewed_implementation_only',
            'prior_state_authority_separate':True,'mandatory_selector_with_new_stream_authority':True,
            'state_or_replay_execution_authorized':False,'production_registration_or_publication_authorized':False,'N1_P1_reuse_authorized':False,'global_alias_or_catalog_write_authorized':False,
            'witness_transport_sha256':r.digest(self.w),'witness_semantic_obligations_sha256':r.digest(self.d),'source_identity':r.SOURCE,'canonical_athlete_id':'4180',
            'source_primary_sha256':r.digest(catalog),
            'selected_source_row':{'csv_line':5,'full_row_sha256':a.hash_value(rows[3]),'date':rows[3]['Date'],'season':int(rows[3]['Season']),'race':int(rows[3]['Race']),'event':rows[3]['Event'],'discipline':rows[3]['Distance'],'source_path':source},
            'own_first_eligible_event':ev,'complete_canonical_keys_sha256':a.hash_value([{'sex':'L','canonical_athlete_id':'4180'}]),
            'complete_eligible_field_sha256':a.hash_value([{k:self.observations[0][k] for k in ('event_id','sex','canonical_athlete_id')}]),'evidence_manifest_sha256':r.digest(self.data['priority_evidence_manifest'])}
        self.r=blob(policy);self.m=blob({'fictional':True})
        index=json.loads((r.RESOURCES/'authority-control-inventory.json').read_bytes())
        self.controldata={}
        for role,item in index['controls'].items():
            raw=(self.d if role=='embedded_semantic_control' else self.r if role=='identity_reconciliation_policy' else self.w if role=='identity_reconciliation_evidence_manifest' else self.m if role=='identity_reconciliation_metadata' else blob(scope) if role=='complete_scope_policy' else blob({'fictional':role}))
            item.update(sha256=r.digest(raw),bytes=len(raw),max_bytes=len(raw),encoding='utf-8')
            self.controldata[role]=raw
            member=r.MEMBER_CONTROL.get(role);path=root/('c-'+str(len(self.controldata)));path.write_bytes(raw)
            if member:self.paths[member]=path
            elif role!='embedded_semantic_control':self.controls[role]={'kind':'FILE','path':str(path)}
        self.c=blob(index);(resource/'authority-control-inventory.json').write_bytes(self.c)


class ReconciliationTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name).resolve()
        self.fx=Fictional(self.root)
        for p in [patch.object(r,'RESOURCES',self.fx.resource),patch.object(r,'W_SHA',r.digest(self.fx.w)),patch.object(r,'D_SHA',r.digest(self.fx.d)),patch.object(r,'R_SHA',r.digest(self.fx.r)),patch.object(r,'M_SHA',r.digest(self.fx.m)),patch.dict(r.RESOURCE_SHA,{'authority-control-inventory.json':r.digest(self.fx.c)})]:p.start();self.addCleanup(p.stop)
    def authority(self,**kw):return r.ReconciliationAuthority(self.fx.paths,self.fx.observations,witnesses=kw.get('witnesses',self.fx.specs),controls=kw.get('controls',self.fx.controls))
    def test_fictional_complete_raw_semantics_file_path(self):
        receipt=self.authority().receipt
        self.assertTrue(receipt['raw_semantics_verified']);self.assertEqual((24,41),(len(receipt['witnesses']),len(receipt['controls'])))
        self.assertFalse(receipt['state_or_rating_math']);self.assertFalse(receipt['timing_certified'])
    def test_each_of_seven_members_is_mandatory(self):
        for key in r.FILES:
            with self.subTest(key=key):
                path=self.fx.paths.pop(key)
                try:
                    with self.assertRaisesRegex(r.ReconciliationError,'seven'):self.authority()
                finally:self.fx.paths[key]=path
    def test_missing_extra_or_changed_witness_reject(self):
        for role in self.fx.specs:
            d=copy.deepcopy(self.fx.specs);d.pop(role)
            with self.subTest(role=role),self.assertRaisesRegex(r.ReconciliationError,'witness role'):self.authority(witnesses=d)
        d={**self.fx.specs,'unexpected':next(iter(self.fx.specs.values()))}
        with self.assertRaisesRegex(r.ReconciliationError,'witness role'):self.authority(witnesses=d)
    def test_every_control_is_bound_and_unknown_role_rejects(self):
        d=copy.deepcopy(self.fx.controls);d['unknown']={'kind':'FILE','path':'/missing'}
        with self.assertRaisesRegex(r.ReconciliationError,'control role'):self.authority(controls=d)
        d=copy.deepcopy(self.fx.controls);d.pop(next(iter(d)))
        with self.assertRaisesRegex(r.ReconciliationError,'missing reconciliation control'):self.authority(controls=d)
    def test_complete_control_map_redundancies_must_match_member_bytes(self):
        controls=copy.deepcopy(self.fx.controls)
        role='identity_reconciliation_policy';p=self.root/'redundant-control';p.write_bytes(self.fx.r)
        controls[role]={'kind':'FILE','path':str(p)}
        self.assertTrue(self.authority(controls=controls).receipt['raw_semantics_verified'])
        p.write_bytes(self.fx.r+b' ')
        with self.assertRaisesRegex(r.ReconciliationError,'length|EOF'):self.authority(controls=controls)

    def test_native_code_identity_effective_event_and_token_reject(self):
        original=copy.deepcopy(self.fx.observations)
        for k,v in [('fis_code','0'),('canonical_athlete_id','fis-l-245736'),('canonical_athlete_id','other'),('date','2026-11-13'),('source_namespace','untrusted')]:
            self.fx.observations=copy.deepcopy(original);self.fx.observations[0][k]=v
            with self.subTest(k=k,v=v),self.assertRaises(r.ReconciliationError):self.authority()
    def test_changed_embedded_control_or_index_reject(self):
        for name in ('semantic-obligations.json','witness-transport.json','authority-control-inventory.json'):
            p=self.fx.resource/name;old=p.read_bytes();p.write_bytes(old+b' ')
            with self.subTest(name=name),self.assertRaisesRegex(r.ReconciliationError,'embedded'):self.authority()
            p.write_bytes(old)
    def test_file_truncation_and_tail_reject_before_semantics(self):
        role='raw_official_body:245736-2021-results.html.gz';p=Path(self.fx.specs[role]['path']);old=p.read_bytes()
        for data in (old[:-1],old+b' '):
            p.write_bytes(data)
            with self.assertRaisesRegex(r.ReconciliationError,'length|EOF'):self.authority()
        p.write_bytes(old)
    def test_symlink_and_fifo_rejected_without_blocking(self):
        real=Path(next(iter(self.fx.specs.values()))['path']);link=self.root/'link';link.symlink_to(real)
        item=next(iter(self.fx.index['witnesses']))
        with self.assertRaises((OSError,r.ReconciliationError)):
            with r.snapshot({'kind':'FILE','path':str(link)},item,time.monotonic()+1):pass
        fifo=self.root/'fifo';os.mkfifo(fifo)
        with self.assertRaisesRegex(r.ReconciliationError,'nonregular'):
            with r.snapshot({'kind':'FILE','path':str(fifo)},item,time.monotonic()+1):pass
    def test_snapshot_parses_owned_bytes_after_original_replacement(self):
        p=self.root/'owned';p.write_bytes(b'{"original":true}')
        item={'bytes':p.stat().st_size,'sha256':r.digest(p.read_bytes())}
        with r.snapshot({'kind':'FILE','path':str(p)},item,time.monotonic()+1) as own:
            p.write_bytes(b'{"wrong":true}');self.assertEqual({'original':True},a.parse(own.read()))
    def test_gzip_bomb_concatenation_trailing_wrong_decoded_hash_reject(self):
        item=copy.deepcopy(next(x for x in self.fx.index['witnesses'] if x['codec']=='gzip'));data=self.fx.data[item['role']]
        for raw in (data+data,data+b'tail',gzip.compress(b'x'*5000000)):
            with self.assertRaises((r.ReconciliationError,zlib.error)):r.decoded(raw,item)
        item['decoded_sha256']='0'*64
        with self.assertRaisesRegex(r.ReconciliationError,'decoded'):r.decoded(data,item)
    def test_exact_git_consumed_snapshot_and_bad_revision_path(self):
        repo=self.root/'repo';repo.mkdir();subprocess.run(['git','init','-q',str(repo)],check=True)
        (repo/'x').write_bytes(b'fictional');subprocess.run(['git','-C',str(repo),'add','x'],check=True)
        subprocess.run(['git','-C',str(repo),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','fixture'],check=True)
        rev=subprocess.check_output(['git','-C',str(repo),'rev-parse','HEAD'],text=True).strip()
        spec={'kind':'Git','repository':str(repo),'revision':rev,'path':'x'};item={'bytes':9,'sha256':r.digest(b'fictional')}
        with r.snapshot(spec,item,time.monotonic()+2) as own:self.assertEqual(b'fictional',own.read())
        with r.snapshot({'kind':'FILE','path':str(repo/'x')},item,time.monotonic()+2) as own:self.assertEqual(b'fictional',own.read())
        for k,v in [('revision','main'),('path','../x'),('path','https://example.invalid')]:
            with self.subTest(k=k,v=v),self.assertRaises(r.ReconciliationError):
                with r.snapshot({**spec,k:v},item,time.monotonic()+1):pass
    def test_raw_positive_place_source_event_and_dob_cannot_be_report_only(self):
        authority=self.authority()
        small={role:(gzip.decompress(data) if role.endswith('.gz') else data) for role,data in self.fx.data.items() if not role.startswith('existing_ladies_')}
        variants=[('raw_official_body:245736-2021-results.html.gz',b'32</div>',b'99</div>'),
                  ('raw_official_body:245736-2021-results.html.gz',b'raceid=104637',b'raceid=000000'),
                  ('raw_official_body:245736.html.gz',b'14-05-2003',b'01-01-2003'),
                  ('raw_official_body:FIS-122898.html',b'<div>715185</div>',b'<div>000000</div>'),
                  ('raw_official_body:FIS-122898.html',b'value="122898"',b'value="999999"'),
                  ('raw_official_body:FIS-122898.html',b'2025-02-15',b'2025-02-16')]
        for role,old,new in variants:
            altered=dict(small);self.assertIn(old,altered[role]);altered[role]=altered[role].replace(old,new)
            with self.subTest(role=role,new=new),self.assertRaises(r.ReconciliationError):authority.verify_official(altered)

    def test_rehashed_catalog_competitor_collision_still_rejects(self):
        authority=self.authority()
        small={role:(gzip.decompress(data) if role.endswith('.gz') else data) for role,data in self.fx.data.items() if not role.startswith('existing_ladies_')}
        catalogs={x['role']:copy.deepcopy(x) for x in self.fx.index['witnesses'] if x['role'].startswith('existing_ladies_')}
        role='existing_ladies_primary';item=catalogs[role];p=Path(self.fx.specs[role]['path'])
        row=copy.deepcopy(self.fx.rows[0]);row['ID']='UNRELATED';buf=io.StringIO(newline='');w=csv.DictWriter(buf,list(row));w.writerow(row)
        data=p.read_bytes()+buf.getvalue().encode();p.write_bytes(data)
        item.update(bytes=len(data),sha256=r.digest(data))
        with self.assertRaisesRegex(r.ReconciliationError,'not unique'):
            authority.verify_catalogs(self.fx.specs,catalogs,small,(authority.obligations['required_profile_bridges'],authority.obligations['required_native_final']))

    def test_new_tuple_without_reconciliation_cannot_be_historical_fallback(self):
        from pipelines import alpine_stream_authority as stream
        from pipelines import alpine_feature_state as f
        fixture=Path(__file__).parent/'fixtures/alpine_stream_state/bundle'
        m=json.loads((fixture/'manifest.json').read_text());paths={k:fixture/v['path'] for k,v in m['files'].items()}
        paths['stream_checkpoint_policy']=self.fx.paths['stream_checkpoint_policy']
        with self.assertRaisesRegex(a.ArchiveAuthorityError,'byte binding'):
            stream.StreamAuthority(paths,[])
        with patch.object(r,'ReconciliationAuthority',side_effect=AssertionError('no successful raw verifier')):
            # No caller-approved bool or SHA override exists on public read_bundle.
            self.assertNotIn('approved',f.read_bundle.__code__.co_varnames)

    def test_json_snapshot_rejects_duplicate_keys_and_nonfinite(self):
        for raw in (b'{"x":1,"x":2}',b'{"x":NaN}'):
            with self.assertRaises(a.ArchiveAuthorityError):a.parse(raw)

    def test_git_deadline_kills_and_reaps_child(self):
        import sys
        actual=subprocess.Popen;children=[]
        def child(*args,**kwargs):
            proc=actual([sys.executable,'-c','import time; time.sleep(5)'],stdout=subprocess.PIPE,stderr=subprocess.DEVNULL)
            children.append(proc);return proc
        spec={'kind':'Git','repository':str(self.root),'revision':'a'*40,'path':'fixture'}
        def local_type(cmd,**kwargs):return subprocess.CompletedProcess(cmd,0,b'blob\n' if ':' in cmd[-1] else b'commit\n')
        with patch.object(r.subprocess,'run',local_type),patch.object(r.subprocess,'Popen',child),self.assertRaisesRegex(r.ReconciliationError,'wall budget'):
            with r.snapshot(spec,{'bytes':1,'sha256':'0'*64},time.monotonic()+.1):pass
        self.assertIsNotNone(children[0].poll())

    def test_local_object_preflight_timeout_reaps_child_before_error(self):
        import sys
        actual=subprocess.Popen;children=[]
        def sleeping_type_check(*args,**kwargs):
            proc=actual([sys.executable,'-c','import time; time.sleep(5)'],stdout=subprocess.PIPE,stderr=subprocess.DEVNULL)
            children.append(proc);return proc
        spec={'kind':'Git','repository':str(self.root),'revision':'a'*40,'path':'fixture'}
        with patch.object(r.subprocess,'Popen',sleeping_type_check),self.assertRaisesRegex(r.ReconciliationError,'object check wall budget'):
            with r.snapshot(spec,{'bytes':1,'sha256':'0'*64},time.monotonic()+.1):pass
        self.assertEqual(1,len(children));self.assertIsNotNone(children[0].poll())

    def test_recovery_fingerprints_new_code_resources_and_receipt(self):
        from tests.test_weekly_recap_recovery import RecoveryTests
        from pipelines import weekly_recap_inputs as material
        case=RecoveryTests();case.setUp()
        try:
            fake={'_identity_reconciliation_receipt':self.authority().receipt}
            manifest=self.root/'mockmanifest';manifest.write_text('{}')
            from pipelines import alpine_feature_state as feature
            with patch.dict(os.environ,{'NORDIC_ALPINE_FEATURE_MODE':'state-v1','NORDIC_ALPINE_BUNDLE':str(manifest),'NORDIC_ALPINE_BUNDLE_SHA256':a.file_hash(manifest)}),patch.object(feature,'read_bundle',return_value=(fake,{},None,None,None,None)):
                result=material.bindings(**case.binding_args())
            self.assertEqual(fake['_identity_reconciliation_receipt'],result['data']['alpine/existing-identity-reconciliation-authority']['bindings'])
            for name in ('pipelines/alpine_reconciliation_authority.py','pipelines/resources/alpine_reconciliation/semantic-obligations.json'):
                self.assertIn(name,result['blog_code'])
        finally:case.tearDown();case.doCleanups()

    def test_real_prepare_entry_rejects_partial_context_before_outputs(self):
        from pipelines import alpine_feature_state as feature
        fixture=Path(__file__).parent/'fixtures/alpine_stream_state/bundle'
        target=self.root/'partial';shutil.copytree(fixture,target)
        manifest=target/'manifest.json';m=json.loads(manifest.read_text())
        proof=target/'partial-reconciliation.json';proof.write_text('{}')
        m['files']['identity_reconciliation_policy']={'path':proof.name,'sha256':a.file_hash(proof),'rows':0}
        manifest.write_bytes(blob(m));output=self.root/'must-not-exist'
        with self.assertRaisesRegex(feature.FeatureStateError,'seven reconciliation'):
            feature.prepare(manifest,'2026-11-23',output,a.file_hash(manifest))
        self.assertFalse(output.exists())

    def test_boolean_approval_is_not_a_reconciliation_context(self):
        from pipelines import alpine_stream_authority as stream
        fixture=Path(__file__).parent/'fixtures/alpine_stream_state/bundle'
        m=json.loads((fixture/'manifest.json').read_text());paths={k:fixture/v['path'] for k,v in m['files'].items()}
        with self.assertRaisesRegex(stream.StreamAuthorityError,'independently verified'):
            stream.StreamAuthority(paths,[],reconciliation=True)

    def test_native_replacement_field_cannot_strip_all_reconciliation_tags(self):
        rows=copy.deepcopy(self.fx.observations)
        self.assertTrue(r.requires_context(rows))
        rows[0]['canonical_athlete_id']='forged-other'
        self.assertTrue(r.requires_context(rows))
        rows[0]['canonical_athlete_id']='fis-l-245736'
        self.assertFalse(r.requires_context(rows))
        rows[0]['canonical_athlete_id']='4180';rows[0]['source_event_id']='older-history'
        self.assertFalse(r.requires_context(rows))

    def test_missing_promisor_blob_never_invokes_safe_local_fetch_helper(self):
        repo=self.root/'promisor';repo.mkdir()
        def git(*args):return subprocess.check_output(['git','-C',str(repo),*args],stderr=subprocess.DEVNULL,text=True).strip()
        git('init','-q');(repo/'x').write_bytes(b'LOCAL_ONLY_TEST');git('add','x')
        git('-c','user.name=Fixture','-c','user.email=fixture@example.invalid','-c','commit.gpgsign=false','commit','-qm','fixture')
        rev=git('rev-parse','HEAD');oid=git('rev-parse',rev+':x');upstream=self.root/'never-used-upstream';upstream.mkdir()
        marker=self.root/'FETCH_ATTEMPTED';helper=self.root/'reject-upload-pack'
        helper.write_text('#!/bin/sh\n: > "'+str(marker)+'"\nexit 1\n');helper.chmod(0o700)
        git('remote','add','origin',str(upstream));git('config','remote.origin.promisor','true')
        git('config','remote.origin.partialclonefilter','blob:none');git('config','extensions.partialClone','origin')
        git('config','remote.origin.uploadpack',str(helper));git('config','protocol.file.allow','always')
        (repo/'.git/objects'/oid[:2]/oid[2:]).unlink()
        spec={'kind':'Git','repository':str(repo),'revision':rev,'path':'x'}
        with patch.dict(os.environ,{'GIT_ALLOW_PROTOCOL':'file','GIT_NO_LAZY_FETCH':'0'}):
            with self.assertRaisesRegex(r.ReconciliationError,'local Git object missing'):
                with r.snapshot(spec,{'bytes':15,'sha256':r.digest(b'LOCAL_ONLY_TEST')},time.monotonic()+2):pass
        self.assertFalse(marker.exists(),'no fetch/helper invocation is allowed, even if it would only reject')

    def test_local_commit_and_blob_types_ignore_replacements(self):
        repo=self.root/'replacements';repo.mkdir()
        def git(*args):return subprocess.check_output(['git','-C',str(repo),*args],stderr=subprocess.DEVNULL,text=True).strip()
        def commit():
            git('add','.');git('-c','user.name=Fixture','-c','user.email=fixture@example.invalid','-c','commit.gpgsign=false','commit','-qm','fixture')
            return git('rev-parse','HEAD')
        git('init','-q');(repo/'x').write_bytes(b'original');rev=commit();oid=git('rev-parse',rev+':x')
        (repo/'x').write_bytes(b'replacement');(repo/'folder').mkdir();(repo/'folder/y').write_bytes(b'child');new=commit()
        git('replace',rev,new)
        spec={'kind':'Git','repository':str(repo),'revision':rev,'path':'x'}
        with r.snapshot(spec,{'bytes':8,'sha256':r.digest(b'original')},time.monotonic()+2) as own:self.assertEqual(b'original',own.read())
        for override in ({'revision':oid},{'revision':new,'path':'folder'}):
            with self.subTest(override=override),self.assertRaisesRegex(r.ReconciliationError,'missing/wrong type'):
                with r.snapshot({**spec,**override},{'bytes':8,'sha256':r.digest(b'original')},time.monotonic()+2):pass

    def test_runtime_and_installer_role_list_are_closed(self):
        self.assertEqual(37,len(hosted.BUNDLE_KEYS));self.assertTrue(r.FILES<=hosted.BUNDLE_KEYS)
        self.assertIn('pipelines/alpine_reconciliation_authority.py',hosted.RUNTIME)
        self.assertTrue(all('pipelines/resources/alpine_reconciliation/'+n in hosted.RUNTIME for n in ('semantic-obligations.json','witness-transport.json','authority-control-inventory.json')))
        with self.assertRaises(hosted.InputError):hosted.bundle_paths({'schema_version':'nordicnumbers.alpine-repair-bundle/v1','files':{'arbitrary':{'path':'x'}}})


class ProductionContractTests(unittest.TestCase):
    def test_exact_embedded_resources_and_roles_without_external_reads(self):
        raw=r.resource('witness-transport.json',r.W_SHA);index=a.parse(raw)
        control=a.parse(r.resource('authority-control-inventory.json',r.RESOURCE_SHA['authority-control-inventory.json']))
        declaration=r.resource('semantic-obligations.json',r.D_SHA)
        self.assertEqual(r.D_SHA,index['semantic_obligations_sha256'])
        self.assertEqual((24,41),(len(index['witnesses']),len(control['controls'])))
        self.assertEqual(54397731,sum(x['bytes'] for x in index['witnesses']))
        self.assertEqual(55683810,sum(x['decoded_bytes'] for x in index['witnesses']))
        self.assertEqual(r.R_SHA,control['controls']['identity_reconciliation_policy']['sha256'])
        self.assertEqual(r.S_SHA,control['controls']['expanded_stream_policy']['sha256'])
        self.assertEqual(r.C_SHA,control['controls']['complete_scope_policy']['sha256'])
        self.assertEqual(r.T_SHA,control['controls']['checkpoint_selection_policy']['sha256'])
        self.assertEqual(r.M_SHA,control['controls']['identity_reconciliation_metadata']['sha256'])
        self.assertTrue(all(x['media_type'] and x['media_type_applies_to']=='decoded_bytes' for x in index['witnesses']))
        self.assertEqual(3,len({x['official_profile_event']['source_event_id'] for x in a.parse(declaration)['required_profile_bridges']}))


class VersionTwoAdapterTests(unittest.TestCase):
    """Actual stream/selection functions; context double isolates v2 adapter math-free.

    This is NOT a new producer interoperability claim. The source corpus is the
    retained tiny fictional writer fixture, relabeled only at proof boundaries.
    """
    def test_v2_hash_only_extension_and_mandatory_selector(self):
        from pipelines import alpine_feature_state as f, alpine_stream_authority as s, alpine_selection_authority as q
        with tempfile.TemporaryDirectory() as tmp:
            root=Path(tmp);fixture=Path(__file__).parent/'fixtures/alpine_selection_state'
            shutil.copytree(fixture,root/'fixture');base=root/'fixture';bundle=base/'bundle'
            for path in base.rglob('*'):
                if path.is_file():path.chmod(0o600)
            m=json.loads((bundle/'manifest.json').read_text());paths={k:bundle/v['path'] for k,v in m['files'].items()}
            cfg=json.loads((base/'fixture.json').read_text());history={sex:base/f'{sex}-history.csv' for sex in ('M','L')}
            def load(n):return json.loads(paths[n].read_text())
            def save(n,v):paths[n].write_bytes(blob(v));return a.file_hash(paths[n])
            oldpolicy=load('stream_checkpoint_policy');oldevidence=load('stream_checkpoint_evidence')
            oldt=load('checkpoint_selection_policy');metadata=load('stream_checkpoint_metadata')
            key=('L','4');extension=next(x for x in oldevidence['records'] if a.key(x)==key)
            for cell in extension['cells']:
                value=cell['selected_cell'].pop('raw_value');cell['selected_cell']['raw_value_sha256']=r.digest(value.encode())
                cell['selected_cell_encoding']='source_text_sha256_no_value/v1'
            extension['evidence_encoding']='source_text_sha256_no_value/v1'
            baserecords=[x for x in oldpolicy['records'] if a.key(x)!=key]
            basepolicy={**oldpolicy,'records':baserecords};basehash=r.digest(blob(basepolicy))
            baseev={**oldevidence,'records':[x for x in oldevidence['records'] if a.key(x)!=key]}
            evhash=save('stream_checkpoint_evidence',baseev)
            em={x['stream']:x for x in extension['cells']}
            policy=copy.deepcopy(oldpolicy);policy['schema_id']='nordicnumbers.root-alpine-stream-checkpoint-policy/v2'
            rec=next(x for x in policy['records'] if a.key(x)==key);rec['identity_evidence_record_sha256']=a.hash_value(extension)
            for c in rec['cells']:c['source_cell_evidence_sha256']=a.hash_value(em[c['stream']])
            meta={'selected_source':extension['selected_row'],'stream_evidence_extension':extension}
            metahash=save('stream_checkpoint_proposal',meta)
            policy.update(evidence_sha256=evhash,proposal_sha256=metahash,base_authority_spec={'policy':{'sha256':basehash}},identity_reconciliation_policy={'sha256':'e'*64})
            shash=save('stream_checkpoint_policy',policy)
            scope=load('checkpoint_scope_policy');scope['schema_id']='nordicnumbers.root-alpine-repair-checkpoint-scope/v2'
            scope['authorities']['existing_checkpoint_policy_sha256']=shash
            scope['authorities']['identity_reconciliation_policy_sha256']='e'*64
            chash=save('checkpoint_scope_policy',scope);save('checkpoint_selection_complete_scope_policy',scope)
            save('checkpoint_selection_root_stream_policy',policy)
            diag=load('checkpoint_selection_complete_stream_diagnostic');diag['records']=[x for x in diag['records'] if a.key(x)!=key]
            save('checkpoint_selection_complete_stream_diagnostic',diag)
            baset=copy.deepcopy(oldt);baset['stream_reference_authority']=[x for x in baset['stream_reference_authority'] if a.key(x)!=key]
            t=copy.deepcopy(oldt);t['schema_id']='nordicnumbers.alpine-scoped-checkpoint-selection-authority/v2'
            t['root_stream_policy']['sha256']=shash;t['complete_scope_policy']['sha256']=chash
            t['complete_stream_diagnostic']['sha256']=a.file_hash(paths['checkpoint_selection_complete_stream_diagnostic'])
            t['identity_reconciliation_policy']={'sha256':'e'*64};t['identity_reconciliation_metadata']={'sha256':metahash}
            for ref in t['stream_reference_authority']:
                if a.key(ref)==key:
                    ref['root_identity_record_sha256']=rec['identity_evidence_record_sha256']
                    ref['root_cell_sha256']=next(c['source_cell_evidence_sha256'] for c in rec['cells'] if c['stream']==ref['stream'])
            t['stream_reference_authority'].sort(key=lambda x:(x['sex'],x['canonical_athlete_id'],x['stream']))
            thash=save('checkpoint_selection_policy',t)
            proof=load('checkpoint_selection_proof');proof['authority_sha256']=thash;proofhash=save('checkpoint_selection_proof',proof)
            for d in metadata['records']:
                approved=next(x for x in policy['records'] if a.key(x)==a.key(d))
                d.update(policy_sha256=shash,policy_record_sha256=a.root_record_hash(approved),evidence_sha256=evhash)
                if a.key(d)==key:
                    d['identity_evidence_record_sha256']=rec['identity_evidence_record_sha256']
                    for stream,c in d['cells'].items():c['source_cell_evidence_sha256']=a.hash_value(em[stream])
            save('stream_checkpoint_metadata',metadata)
            context=r.ReconciliationAuthority.__new__(r.ReconciliationAuthority)
            context.receipt={'policy_sha256':'e'*64,'metadata_sha256':metahash};context.metadata=meta
            context.control_bytes={'base_stream_control:policy':blob(basepolicy),'base_selector_policy':blob(baset)}
            observations=f.load_rows(paths['observations'])
            with patch.object(r,'IDENTITY',key),patch.object(r,'R_SHA','e'*64),patch.object(r,'S_SHA',shash),patch.object(r,'C_SHA',chash),patch.object(r,'T_SHA',thash),patch.object(s,'POLICY_SHA256',basehash),patch.dict(s.HISTORY_SHA256,cfg['history_sha256']):
                authority=s.StreamAuthority(paths,observations,history,proofhash,reconciliation=context)
                coverage=load('state_coverage');coverage['scope_policy_sha256']=chash;save('state_coverage',coverage)
                m['state_coverage']=coverage
                checkpoints={a.key(x):x for x in f.load_rows(paths['checkpoint'])}
                self.assertEqual(coverage,authority.validate_scope(m,paths,observations,checkpoints))
                self.assertEqual(8,authority.receipt['identities']);self.assertEqual(64,authority.receipt['selection_authority']['stream_references'])
                changed=copy.deepcopy(proof);changed['records'][0]['selected_source']['csv_line']=999
                badhash=save('checkpoint_selection_proof',changed)
                with self.assertRaisesRegex(s.StreamAuthorityError,'saved selection proof differs'):
                    s.StreamAuthority(paths,observations,history,badhash,reconciliation=context)
                save('checkpoint_selection_proof',proof)
                source=copy.deepcopy(metadata);source['records'][-1]['cells']['Elo']['raw_value']='FORGED'
                save('stream_checkpoint_metadata',source)
                with self.assertRaisesRegex(s.StreamAuthorityError,'independently consumed'):
                    s.StreamAuthority(paths,observations,history,proofhash,reconciliation=context)
                save('stream_checkpoint_metadata',metadata)
                stripped={k:v for k,v in paths.items() if not k.startswith('checkpoint_selection_')}
                with self.assertRaisesRegex(s.StreamAuthorityError,'requires fa19'):
                    s.StreamAuthority(stripped,observations,history,reconciliation=context)
