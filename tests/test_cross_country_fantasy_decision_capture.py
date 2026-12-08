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
                'known_status':'UNKNOWN','q_before_quota':.5,'q_after_quota':.5,'modelled_row':'TRUE',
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

    def test_actual_workflow_order_and_nonblocking_policy(self):
        path=Path(cap.__file__).parents[1]/'.github/workflows/cross-country-weekend-shadow.yml'
        text=path.read_text()
        names=['Capture optional Fantasy XC prices','Seal optional evaluation inputs before fantasy decisions',
               'Retain optional evaluation inputs before fantasy decisions','Optimize optional fantasy teams']
        self.assertEqual([text.index(name) for name in names],sorted(text.index(name) for name in names))
        for name in names[1:3]:
            block=text.split('- name: '+name,1)[1].split('- name:',1)[0]
            self.assertIn('continue-on-error: true',block)
        self.assertIn('/pipelines/cross_country_fantasy_decision_capture.py',text)
        self.assertIn("if: always()",text.split('- name: Retain complete shadow evidence',1)[1])
        # Execute the real inserted shell with only the Python process stubbed.
        block=text.split('- name: '+names[1],1)[1].split('- name:',1)[0]
        shell=block.split('run: |\n',1)[1]
        shell='\n'.join(line[10:] for line in shell.splitlines() if line.strip())
        stub=self.base/'bin';stub.mkdir();put(stub/'python3',b'#!/bin/sh\nexit 1\n');(stub/'python3').chmod(0o755)
        result=subprocess.run(['bash','-e','-c',shell],env={**os.environ,'PATH':str(stub)+':'+os.environ['PATH'],
            'SHADOW_ROOT':'/synthetic/run','GITHUB_WORKSPACE':'/synthetic/repo'},capture_output=True)
        self.assertEqual(result.returncode,1)  # visible capture failure; Actions continue-on-error preserves chain


if __name__=='__main__':unittest.main()
