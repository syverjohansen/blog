"""Synthetic full-pool capture controls; no R, optimizer, source HTTP or SMTP."""
import csv
from copy import deepcopy
from contextlib import redirect_stdout, redirect_stderr
import io
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import pipelines.cross_country_fantasy_decision_capture as cap
from pipelines.cross_country_participation_gate import inspect_runtime


def put(path, raw):
    path.parent.mkdir(parents=True, exist_ok=True); path.write_bytes(raw)


def document(path, value): put(path, cap.encode(value))


def csv_bytes(rows):
    text=io.StringIO(); writer=csv.DictWriter(text, fieldnames=list(rows[0]));writer.writeheader();writer.writerows(rows)
    return text.getvalue().encode()


def fixture(base, size=378):
    root=base/'run';repo=base/'repo';ski=base/'ski'
    for p in (root,repo,ski):p.mkdir()
    real=Path(cap.__file__).resolve().parents[1]
    for name in cap.SOURCE_FILES:
        src=real/name
        raw=src.read_bytes() if src.exists() else subprocess.check_output(['git','-C',str(real),'show','HEAD:'+name])
        put(repo/name,raw)
    for p in (repo,ski):
        subprocess.run(['git','init','-q',str(p)],check=True)
        if p==ski:put(ski/'source.txt',b'synthetic source only')
        subprocess.run(['git','-C',str(p),'add','.'],check=True)
        subprocess.run(['git','-C',str(p),'-c','user.name=Fixture','-c','user.email=fixture@example.invalid','commit','-qm','synthetic source'],check=True)
    revision=cap.git(repo,'rev-parse','HEAD').decode().strip();ski_sha=cap.git(ski,'rev-parse','HEAD').decode().strip()
    execution={'repository':'syverjohansen/blog','workflow_ref':'syverjohansen/blog/.github/workflows/cross-country-weekend-shadow.yml@refs/heads/main',
               'workflow_sha':revision,'run_id':'123','run_attempt':'1'}
    meta={'schema_version':'nordicnumbers.cross-country-weekend-run/v1','blog_commit':revision,'ski_commit':ski_sha,
          'logical_date':'2026-12-04','n_simulations':250,'random_seed':20261127}
    document(root/'run_metadata.json',meta)
    rows=[];prices=[];runtime_rows={'M':[],'L':[]};audits=[];schedule=[];modes={}
    for sex in ('M','L'):
        for event in range(1,4):
            native=('1' if sex=='M' else '2')+str(event)
            schedule.append({'Date':'2026-12-04','Race_Date':'2026-12-0'+str(3+event),'Sex':sex,'Startlist':'https://example.invalid/?raceid='+native})
            modes[sex+'/'+native]='latest_season_fallback'
    for i in range(size):
        code=str(100000+i);identity='syn-'+str(i);sex='M' if i<size//2 else 'L'
        row={'fis_code':code,'canonical_athlete_id':identity,'canonical_name':'Synthetic '+str(i),'canonical_nation':'SYN','sex':sex,
             'price':5000,'total_points':15,'total_safe':10,'total_upside':20,'sprint_points':5,'distance_points':10,
             'sprint_races_count':1,'distance_races_count':2}
        rows.append(row);prices.append({'athlete_id':int(code),'price':5000,'gender':'m' if sex=='M' else 'f','active':True,'is_team':False})
        runtime_row={'ID':identity,'FIS_Code':code,'Skier':'Synthetic '+str(i)}
        for event in range(1,4):
            runtime_row.update({f'Race{event}_Prob':'',f'Race{event}_Official':'false',f'Race{event}_Announced':'false'})
            audits.append({'schema_version':'nordicnumbers.xc-weekend-points-audit/v1','logical_date':'2026-12-04','sex':sex,
                'race_index':event,'canonical_athlete_id':identity,'fis_code':code,'participation_source':'legacy_or_historical_fallback',
                'known_status':'UNKNOWN','source_known':'FALSE','official':'FALSE','announced':'FALSE','confirmed_entry':'FALSE','q_before_quota':.5,'q_after_quota':.5,'modelled_row':'TRUE',
                'scoring_target':'WC_finish_points_score','conditional_wc_finish_points_score':10,
                'participation_adjusted_wc_finish_points_estimate':5})
        runtime_rows[sex].append(runtime_row)
    raw_prices=cap.encode(prices);put(root/'fantasy/fantasy_xc_prices.json',raw_prices)
    workbook=b'synthetic opaque workbook bytes, not read by a model'
    put(root/'predictions/20261204/weekend_fantasy_inputs.xlsx',workbook)
    price_hash=cap.sha(raw_prices);workbook_hash=cap.sha(workbook)
    priced={'schema_version':'nordicnumbers.cross-country-fantasy-priced-input/v2','logical_date':'2026-12-04',
        'publication':{'status':'disabled'},'price_source':{'sha256':price_hash},
        'prediction_source':{'file':'weekend_fantasy_inputs.xlsx','sha256':workbook_hash,'random_seed':20261127,'n_simulations':250},'rows':rows}
    document(root/'fantasy/fantasy_priced_inputs.json',priced)
    report={'schema_version':'nordicnumbers.cross-country-fantasy-price-report/v1','status':'candidate','logical_date':'2026-12-04',
        'publication':{'status':'disabled'},'source':{'sha256':price_hash},'input':{'sha256':workbook_hash,'file':'weekend_fantasy_inputs.xlsx'},
        'plan':{'priced_prediction_count':size},'outputs':{'fantasy_priced_inputs.json':{'rows':size,'sha256':cap.sha(cap.encode(priced))},
                                                       'fantasy_xc_prices.json':{'sha256':price_hash}}}
    document(root/'reports/fantasy_price_report.json',report)
    put(root/'runtime/weekends.csv',csv_bytes(schedule));outputs={}
    for name in ('weekends.csv','startlist_weekend_men.csv','startlist_weekend_ladies.csv'):
        if name!='weekends.csv':put(root/'runtime'/name,csv_bytes(runtime_rows['M' if 'men.csv' in name and 'women' not in name and 'ladies' not in name else 'L']))
        outputs[name]={'sha256':cap.sha((root/'runtime'/name).read_bytes()),'rows':6 if name=='weekends.csv' else len(runtime_rows['M' if name=='startlist_weekend_men.csv' else 'L'])}
    document(root/'bundle/report.json',{'schema_version':'synthetic-bundle','logical_date':'2026-12-04',
        'events':[{'sex':k.split('/')[0],'race_id':k.split('/')[1],'source_mode':v,'source_sha256':'a'*64} for k,v in modes.items()]})
    document(root/'runtime/runtime_report.json',{'logical_date':'2026-12-04','outputs':outputs,'event_modes':modes,
        'source_report_sha256':cap.sha((root/'bundle/report.json').read_bytes()),'participation_provenance':'official-event-column+per-athlete-announced-bit/v1'})
    document(root/'reports/participation_masks.json',inspect_runtime(root/'runtime',root/'bundle/report.json'))
    document(root/'roster/participation-handoff.json',{'synthetic':True,'authority':'existing upstream production gate'})
    document(root/'reports/participation_gate_before_fantasy.json',{'schema_version':'nordicnumbers.cross-country-weekend-participation-gate/v1',
        'status':'participation_dependency_validated','public_fantasy_blocked':False,'errors':[],
        'inputs':{k:cap.sha((root/p).read_bytes()) for k,p in [('bundle_report','bundle/report.json'),('run_metadata','run_metadata.json'),('handoff','roster/participation-handoff.json')]}})
    put(root/'predictions/20261204/weekend_points_audit.csv',csv_bytes(audits))
    return root,repo,ski,execution


def audit_case(root, *, known=None, official=False, unmodelled=False, q=None):
    """Update a single synthetic row and its exact source-mask bytes together."""
    runtime_path=root/'runtime/startlist_weekend_men.csv'
    runtime=list(csv.DictReader(io.StringIO(runtime_path.read_text())))
    if known is not None:
        runtime[0].update(Race1_Prob=str(known), Race1_Official='true' if official else 'false',
                          Race1_Announced='false' if official else 'true')
    put(runtime_path,csv_bytes(runtime))
    report_path=root/'runtime/runtime_report.json';report=json.loads(report_path.read_bytes())
    report['outputs']['startlist_weekend_men.csv']['sha256']=cap.sha(runtime_path.read_bytes())
    document(report_path,report)
    document(root/'reports/participation_masks.json',inspect_runtime(root/'runtime',root/'bundle/report.json'))
    path=root/'predictions/20261204/weekend_points_audit.csv';rows=list(csv.DictReader(io.StringIO(path.read_text())))
    value=known if known is not None else .5 if q is None else q
    row=rows[0]
    row.update(known_status='UNKNOWN' if known is None else 'IN' if known else 'OUT',
        participation_source='legacy_or_historical_fallback' if known is None else 'official_event' if official else 'announced_event',
        source_known='TRUE' if known is not None else 'FALSE', official='TRUE' if known is not None and official else 'FALSE',
        announced='TRUE' if known is not None and not official else 'FALSE', confirmed_entry='TRUE' if known==1 else 'FALSE',
        q_before_quota=value,q_after_quota=value,modelled_row='FALSE' if unmodelled else 'TRUE',
        conditional_wc_finish_points_score='' if unmodelled else 10,
        participation_adjusted_wc_finish_points_estimate=(0 if value==0 else '') if unmodelled else 10*value)
    put(path,csv_bytes(rows))
    return path


class DecisionCaptureTests(unittest.TestCase):
    def setUp(self):
        self.temp=tempfile.TemporaryDirectory();self.addCleanup(self.temp.cleanup);self.base=Path(self.temp.name)

    def test_full_pools_preserved_no_optimizer_and_unknown_evidence(self):
        for size in (378,512,4096,4097):
            with self.subTest(size=size):
                folder=self.base/str(size);folder.mkdir();root,repo,ski,execution=fixture(folder,size)
                original=json.loads((root/'fantasy/fantasy_priced_inputs.json').read_bytes())['rows']
                with patch('pipelines.cross_country_fantasy_optimizer._optimize_objective',side_effect=AssertionError('must not optimize')):
                    report=cap.capture(root,repo,ski,execution)
                if size > cap.MAX_POOL_ROWS:
                    self.assertEqual(report['status'],'failed');continue
                self.assertEqual(report['status'],'captured')
                self.assertEqual(report['coverage']['priced_pool_rows'],size)
                self.assertEqual([r['fis_code'] for r in report['ordered_priced_pool']],[r['fis_code'] for r in original])
                self.assertFalse(report['historical_evaluation_eligible'])
                self.assertTrue(all(v=={'status':'unknown','value':None,'source_sha256':None} for v in report['evidence'].values()))
                self.assertEqual(len(report['event_registry']),6)
                for ref in report['subjects']:
                    self.assertEqual(cap.sha((root/'evaluation_capture/inputs'/ref['file']).read_bytes()),ref['sha256'])

    def test_missing_changed_subjects_and_source_joins_fail_safely(self):
        for case in ('workbook','price','mask','audit','source','event','identity','native','bundle','bad_score','duplicate_audit','gate','sku_revision','bytes_cap','pool_cap'):
            with self.subTest(case=case):
                folder=self.base/case;folder.mkdir();root,repo,ski,execution=fixture(folder)
                if case=='workbook':(root/'predictions/20261204/weekend_fantasy_inputs.xlsx').unlink()
                if case=='price':put(root/'fantasy/fantasy_xc_prices.json',b'changed')
                if case=='mask':document(root/'reports/participation_masks.json',{'changed':True})
                if case=='audit':
                    p=root/'predictions/20261204/weekend_points_audit.csv';p.write_text(p.read_text().replace('legacy_or_historical_fallback','official_event',1))
                if case=='source':put(repo/'content/post/shared/sport_params.R',b'changed source')
                if case=='event':
                    p=root/'runtime/weekends.csv';p.write_text(p.read_text().replace('raceid=11','raceid=99'))
                if case=='identity':
                    p=root/'predictions/20261204/weekend_points_audit.csv';p.write_text(p.read_text().replace('syn-0','syn-missing',1))
                if case=='native':
                    p=root/'predictions/20261204/weekend_points_audit.csv';p.write_text(p.read_text().replace('100000','900000',1))
                if case=='bundle':
                    d=json.loads((root/'bundle/report.json').read_bytes());d['events'][0]['source_mode']='invented';document(root/'bundle/report.json',d)
                if case=='bad_score':
                    p=root/'fantasy/fantasy_priced_inputs.json';d=json.loads(p.read_bytes());d['rows'][0]['total_points']='INVALID FICTIONAL PRIVATE BODY';document(p,d)
                    report_path=root/'reports/fantasy_price_report.json';v=json.loads(report_path.read_bytes());v['outputs']['fantasy_priced_inputs.json']['sha256']=cap.sha(p.read_bytes());document(report_path,v)
                if case=='duplicate_audit':
                    p=root/'predictions/20261204/weekend_points_audit.csv';lines=p.read_text().splitlines();p.write_text('\n'.join([*lines,lines[1]])+'\n')
                if case=='gate':
                    p=root/'reports/participation_gate_before_fantasy.json';d=json.loads(p.read_bytes());d['public_fantasy_blocked']=True;document(p,d)
                if case=='sku_revision':execution['workflow_sha']='0'*40
                patcher=patch.object(cap,'MAX_FILE_BYTES',1) if case=='bytes_cap' else patch.object(cap,'MAX_POOL_ROWS',377) if case=='pool_cap' else patch.object(cap,'WALL_SECONDS',30)
                with patcher:report=cap.capture(root,repo,ski,execution)
                self.assertEqual(report,cap.base_receipt())
                self.assertFalse((root/'evaluation_capture/inputs').exists())
                self.assertNotIn(str(root),json.dumps(report))

    def test_mutation_during_capture_and_duplicate_audit_event_fail(self):
        root,repo,ski,execution=fixture(self.base)
        original=cap.inspect_runtime
        def mutate(*args):
            result=original(*args);put(root/'predictions/20261204/weekend_fantasy_inputs.xlsx',b'changed while sealing');return result
        with patch.object(cap,'inspect_runtime',side_effect=mutate):report=cap.capture(root,repo,ski,execution)
        self.assertEqual(report['status'],'failed')

    def test_no_price_preserves_optional_skip_and_no_phantom_inputs(self):
        root=self.base/'root';root.mkdir()
        for status in ('unavailable','blocked'):
            folder=root/status;folder.mkdir()
            document(folder/'reports/fantasy_price_report.json',{'schema_version':'nordicnumbers.cross-country-fantasy-price-report/v1','status':status,'logical_date':'2026-12-04','publication':{'status':'disabled'}})
            report=cap.capture(folder,self.base,self.base,{})
            self.assertEqual(report['status'],'not_applicable');self.assertFalse(report['historical_evaluation_eligible'])
            self.assertFalse((folder/'evaluation_capture/inputs').exists())

    def test_cli_compound_failure_sanitized_and_retry_does_not_replace(self):
        root,repo,ski,execution=fixture(self.base)
        (root/'predictions/20261204/weekend_fantasy_inputs.xlsx').unlink()
        out,err=io.StringIO(),io.StringIO()
        environ=dict(zip(('GITHUB_REPOSITORY','GITHUB_WORKFLOW_REF','GITHUB_SHA','GITHUB_RUN_ID','GITHUB_RUN_ATTEMPT'),execution.values()))
        with patch.dict(os.environ,environ),redirect_stdout(out),redirect_stderr(err):
            status=cap.main(['--root',str(root),'--repository',str(repo),'--ski-repository',str(ski)])
        self.assertEqual(status,1);self.assertEqual(json.loads((root/'evaluation_capture/capture.json').read_text())['status'],'failed')
        self.assertNotIn(str(root),out.getvalue()+err.getvalue());self.assertNotIn('Traceback',out.getvalue()+err.getvalue())
        before=(root/'evaluation_capture/capture.json').read_bytes()
        with self.assertRaises(FileExistsError):cap.capture(root,repo,ski,execution)
        self.assertEqual((root/'evaluation_capture/capture.json').read_bytes(),before)

    def test_actual_R_flags_known_in_out_and_unmodelled_positive_semantics(self):
        cases = [('known_in',dict(known=1,official=True)),('known_out',dict(known=0,unmodelled=True)),
                 ('unmodelled_unknown',dict(unmodelled=True)),('unmodelled_q0',dict(unmodelled=True,q=0))]
        for name,options in cases:
            with self.subTest(case=name):
                folder=self.base/name;folder.mkdir();root,repo,ski,execution=fixture(folder)
                audit_case(root,**options)
                self.assertEqual(cap.capture(root,repo,ski,execution)['status'],'captured')

    def test_independent_audit_flag_prequota_and_unmodelled_negatives(self):
        cases = ['source_known','official','announced','confirmed_entry','known_before',
                 'unmodelled_junk','unmodelled_nonzero','unmodelled_q0_null']
        for name in cases:
            with self.subTest(case=name):
                folder=self.base/name;folder.mkdir();root,repo,ski,execution=fixture(folder)
                path=audit_case(root,known=1,official=True) if name=='known_before' else audit_case(root,unmodelled=True,q=0) if name=='unmodelled_q0_null' else root/'predictions/20261204/weekend_points_audit.csv'
                rows=list(csv.DictReader(io.StringIO(path.read_text())))
                if name in ('source_known','official','announced','confirmed_entry'):rows[0][name]='TRUE'
                if name=='known_before':rows[0]['q_before_quota']='0.5'
                if name=='unmodelled_junk':rows[0].update(modelled_row='FALSE',conditional_wc_finish_points_score='999',participation_adjusted_wc_finish_points_estimate='888')
                if name=='unmodelled_nonzero':rows[0].update(modelled_row='FALSE',conditional_wc_finish_points_score='',participation_adjusted_wc_finish_points_estimate='888')
                if name=='unmodelled_q0_null':rows[0]['participation_adjusted_wc_finish_points_estimate']=''
                put(path,csv_bytes(rows));self.assertEqual(cap.capture(root,repo,ski,execution)['status'],'failed')

    def test_declared_local_subjects_nonhidden_and_public_artifacts_metadata_only(self):
        import zipfile
        root,repo,ski,execution=fixture(self.base)
        original={str(p.relative_to(root)) for p in root.rglob('*') if p.is_file()}
        report=cap.capture(root,repo,ski,execution);self.assertEqual(report['status'],'captured')
        stage=root/'evaluation_capture/inputs'
        # Exact local membership, including the nonhidden workflow mapping.
        artifact=self.base/'synthetic-local-subjects.zip'
        with zipfile.ZipFile(artifact,'w') as z:
            for ref in report['subjects']:
                path=stage/ref['file'];self.assertTrue(path.is_file())
                self.assertFalse(any(part.startswith('.') for part in Path(ref['file']).parts))
                self.assertEqual(cap.sha(path.read_bytes()),ref['sha256'])
                z.write(path,'inputs/'+ref['file'])
        with zipfile.ZipFile(artifact) as z:
            self.assertEqual(set(z.namelist()),{'inputs/'+ref['file'] for ref in report['subjects']})
        self.assertEqual(report['code_source_paths'],{'code/workflows/cross-country-weekend-shadow.yml':'.github/workflows/cross-country-weekend-shadow.yml'})
        metadata=json.loads((root/'evaluation_capture_metadata.json').read_bytes())
        self.assertEqual(set(metadata),{'schema_version','status','local_capture_status','reason_code','local_manifest_sha256',
            'historical_evaluation_eligible','raw_capture_upload_enabled','independent_input_retention_operational','audience_status',
            'model_calls','optimizer_calls','scoring_calls'})
        self.assertEqual(metadata['local_capture_status'],'captured')
        self.assertFalse(metadata['raw_capture_upload_enabled']);self.assertFalse(metadata['independent_input_retention_operational'])
        self.assertEqual(metadata['local_manifest_sha256'],cap.sha((root/'evaluation_capture/capture.json').read_bytes()))
        for marker in ('Synthetic 0','syn-0','100000','ordered_priced_pool','subjects','source_sha256','workflow_ref'):
            self.assertNotIn(marker,json.dumps(metadata))
        workflow=(Path(cap.__file__).parents[1]/'.github/workflows/cross-country-weekend-shadow.yml').read_text()
        upload=workflow.split('- name: Retain optional evaluation metadata from delivery',1)[1].split('- name:',1)[0]
        self.assertIn('path: ${{ runner.temp }}/cross-country-weekend-shadow/evaluation_capture_metadata.json',upload)
        self.assertNotIn('include-hidden-files',workflow)
        complete=workflow.split('- name: Retain complete shadow evidence',1)[1]
        self.assertIn('!${{ runner.temp }}/cross-country-weekend-shadow/evaluation_capture/**',complete)
        # Resolve the exact positive root and recursive exclusion declared by
        # the workflow. All pre-existing normal paths retain their membership.
        all_files={str(p.relative_to(root)) for p in root.rglob('*') if p.is_file()}
        complete_files={name for name in all_files if not name.startswith('evaluation_capture/')}
        self.assertEqual(complete_files,original|{'evaluation_capture_metadata.json'})
        self.assertTrue(all(name not in complete_files for name in ['evaluation_capture/capture.json',*[f'evaluation_capture/inputs/{r["file"]}' for r in report['subjects']]]))
        self.assertEqual((root/'evaluation_capture').stat().st_mode & 0o777,0o700)

    def test_actual_workflow_order_and_nonblocking_policy(self):
        import ast
        from types import SimpleNamespace
        from pipelines import cross_country_weekend_delivery as delivery
        from pipelines import cross_country_fantasy_prices as prices
        from pipelines import cross_country_fantasy_optimizer as optimizer
        path=Path(cap.__file__).parents[1]/'.github/workflows/cross-country-weekend-shadow.yml'
        text=path.read_text()
        block=text.split('- name: Retain optional evaluation metadata from delivery',1)[1].split('- name:',1)[0]
        self.assertIn('continue-on-error: true',block)
        self.assertIn('evaluation_capture_metadata.json',block)
        self.assertIn('/pipelines/cross_country_fantasy_decision_capture.py',text)
        self.assertIn("if: always()",text.split('- name: Retain complete shadow evidence',1)[1])
        source=Path(delivery.__file__).read_text()
        tree=ast.parse(source)
        run=ast.get_source_segment(source,next(n for n in tree.body if isinstance(n,ast.FunctionDef) and n.name=='run'))
        # Race readiness is durably saved before optional capture/price/DP.
        self.assertLess(run.index('save()  # Race Picks readiness'),run.index('fantasy_product(args)'))
        body=ast.get_source_segment(source,next(n for n in tree.body if isinstance(n,ast.FunctionDef) and n.name=='fantasy_product'))
        self.assertLess(body.index('capture_and_enrich_prices('),body.index('seal_optional_capture(args)'))
        self.assertLess(body.index('seal_optional_capture(args)'),body.index('optimize_fantasy_teams('))
        # Execute the real new helper path. A failed original local capture is
        # visible/nonblocking and cannot prevent the existing optimizer call.
        root,repo,ski,execution=fixture(self.base)
        calls=[]
        def price(**kwargs):calls.append('prices');return {'status':'candidate'}
        def capture(*args,**kwargs):calls.append('seal');raise ValueError('fixture capture failure')
        def optimize(**kwargs):calls.append('optimize');return {'status':'candidate','reason':'fixture'}
        args=SimpleNamespace(root=root,blog_root=repo,ski_repository=ski,logical_date='2026-12-04')
        with patch.object(prices,'capture_and_enrich_prices',price),patch.object(cap,'capture',capture),\
             patch.object(optimizer,'optimize_fantasy_teams',optimize),redirect_stderr(io.StringIO()):
            report=delivery.fantasy_product(args)
        self.assertEqual(calls,['prices','seal','optimize'])
        self.assertEqual(report['state'],'ready')
        self.assertEqual(report['decision_capture'],{'exit_code':1,'state':'failed_nonblocking'})


if __name__=='__main__':unittest.main()
