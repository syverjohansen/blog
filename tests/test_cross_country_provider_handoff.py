"""Offline handoff/CLI/workflow tests. All acquisition/model commands are stubbed."""
from copy import deepcopy
from datetime import date
import csv
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import yaml
from pipelines import cross_country_provider_ledger as p
from pipelines import cross_country_weekend_consumer as consumer
from test_cross_country_provider_ledger import evidence,write
from test_cross_country_weekend_consumer import (
    startlist_row,schedule_row,write_bundle,write_shadow_ratings,rated_row,
)

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/cross-country-weekend-shadow.yml'
FIELDS=('capture','observations','qualification','policy','ledger','report')
STEPS=yaml.safe_load(WORKFLOW.read_text())['jobs']['shadow']['steps']


def step(name):return next(s for s in STEPS if s['name']==name)


def manifest(ev):
    root=ev['capture'].parent.parent
    obj=dict(schema_version=p.PREFIX+'input-handoff/v1',
             artifact=dict(repository='syverjohansen/blog',run_id='123',name='fictional-provider'),
             files={k:dict(file=str(ev[k].relative_to(root)),sha256=ev['pins'][k]) for k in FIELDS})
    path=root/'provider-handoff.json';path.write_text(json.dumps(obj))
    return root,obj,p.digest(path.read_bytes())


def handoff(root,digest):
    return p.provider_handoff_args(root=root,manifest_sha256=digest,repository='syverjohansen/blog',
                                  run_id='123',artifact_name='fictional-provider')


def runtime_fixture(root):
    rows=[]
    for cid,native in [('1','1'),('fis:3','3'),('44','44')]:
        row=startlist_row('M','101',cid,'Fictional '+cid,official=True)
        row.update(group_date='2026-12-08',race_date='2026-12-09',fis_competitor_id=native)
        rows.append(row)
    sched=schedule_row('M','101');sched.update(Date='12/08/2026',Race_Date='12/09/2026')
    bundle=write_bundle(root,schedule=[sched],men=rows,ladies=[])
    report=json.loads((bundle/'report.json').read_bytes());report['logical_date']='2026-12-08'
    (bundle/'report.json').write_text(json.dumps(report))
    shadow=root/'shadow';write_shadow_ratings(shadow,gender='men',rows=[rated_row(rows[0],'newcomer_prior','1300'),
        rated_row(rows[1],'newcomer_prior','1300'),rated_row(rows[2],'accepted_official_elo','1610')])
    return ['--bundle-dir',str(bundle),'--logical-date','2026-12-08','--output-dir',str(root/'runtime'),
            '--prediction-elo-root',str(shadow)]


class ProviderHandoffTests(unittest.TestCase):
    def test_closed_external_manifest_bindings_and_metadata_whitelist(self):
        with tempfile.TemporaryDirectory() as d:
            ev=evidence(Path(d).resolve());root,obj,sha=manifest(ev)
            args,status=handoff(root,sha)
            self.assertEqual(len(args),24)
            self.assertEqual(set(status),{'schema_version','status','manifest_sha256','artifact','pins','accepted_history_modified','raw_evidence_uploaded'})
            self.assertEqual(status['pins'],ev['pins']);self.assertFalse(status['raw_evidence_uploaded'])
            self.assertNotIn(str(root),json.dumps(status));self.assertNotIn('flgr:1',json.dumps(status))
            self.assertEqual(status['status'],'six_inputs_hash_bound_not_ledger_validated')

    def test_handoff_mutations_reject_before_input_use(self):
        for kind in ('manifest_pin','wrong_run','extra','escape','absolute','duplicate','missing','changed'):
            with self.subTest(kind=kind),tempfile.TemporaryDirectory() as d:
                ev=evidence(Path(d).resolve());root,obj,sha=manifest(ev)
                if kind=='manifest_pin':sha='0'*64
                elif kind=='wrong_run':obj['artifact']['run_id']='999'
                elif kind=='extra':obj['files']['secret']={}
                elif kind=='escape':obj['files']['capture']['file']='../captured/report.json'
                elif kind=='absolute':obj['files']['capture']['file']=str(ev['capture'])
                elif kind=='duplicate':obj['files']['capture']=deepcopy(obj['files']['ledger'])
                elif kind=='missing':ev['ledger'].unlink()
                else:ev['ledger'].write_bytes(ev['ledger'].read_bytes()+b'x')
                if kind not in ('manifest_pin','missing','changed'):
                    (root/'provider-handoff.json').write_text(json.dumps(obj));sha=p.digest((root/'provider-handoff.json').read_bytes())
                with self.assertRaises(p.ProviderLedgerError):handoff(root,sha)

    def test_cli_rejects_each_partial_handoff_before_materialization(self):
        values=[]
        for field in FIELDS:values.extend(('--provider-'+field,'fictional/'+field,'--provider-'+field+'-sha256','a'*64))
        base=['consumer','--bundle-dir','fixture','--logical-date','2026-12-08','--output-dir','out','--prediction-elo-root','baseline']
        for i in range(0,len(values),2):
            with self.subTest(i=i),patch.object(sys,'argv',base+values[:i]+values[i+2:]),patch.object(consumer,'materialize_weekend_runtime') as mocked,patch('sys.stderr'):
                with self.assertRaises(SystemExit):consumer.main()
                mocked.assert_not_called()
        with patch.object(sys,'argv',base+values),patch.object(consumer,'materialize_weekend_runtime',return_value={}) as mocked,patch('sys.stdout'):
            self.assertEqual(consumer.main(),0)
            self.assertTrue(mocked.call_args.kwargs['provider_metadata_only'])
            self.assertEqual(len(mocked.call_args.kwargs['provider_prediction_inputs']['pins']),6)

    def test_actual_cli_materializes_fictional_provider_and_only_public_metadata(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d).resolve();ev=evidence(root);folder,obj,sha=manifest(ev)
            args,status=handoff(folder,sha);base=runtime_fixture(root)
            run=subprocess.run([sys.executable,'-B','-m','pipelines.cross_country_weekend_consumer',*base,*args],cwd=ROOT,capture_output=True,text=True)
            self.assertEqual(run.returncode,0,run.stderr)
            report=json.loads(run.stdout);meta=report['provider_prediction_overlay']
            self.assertEqual(meta['applied_count'],2);self.assertNotIn('applied',meta)
            self.assertNotIn('provider_identity',json.dumps(report));self.assertNotIn(str(folder),json.dumps(report))
            self.assertEqual(meta['pins'],ev['pins']);self.assertEqual(report['publication'],{'status':'disabled'})
            with (root/'runtime/startlist_weekend_men.csv').open() as f:rows={r['ID']:r for r in csv.DictReader(f)}
            self.assertGreater(float(rows['fis:3']['Elo']),1300);self.assertEqual(rows['44']['Elo'],'1610')

    def test_actual_selection_shell_default_full_partial_and_participation(self):
        script=step('Validate optional provider handoff selection')['run']
        for values,participation,ok in ((['','',''],'false',True),(['123','fictional','a'*64],'false',True),
                                      (['123','','a'*64],'false',False),(['123','fictional','a'*64],'true',False),
                                      (['123;echo LEAK','fictional','a'*64],'false',False)):
            with self.subTest(values=values,participation=participation),tempfile.TemporaryDirectory() as d:
                out=Path(d)/'output';env={**os.environ,'GITHUB_OUTPUT':str(out),'PARTICIPATION_ONLY':participation,
                    **dict(zip(('PROVIDER_RUN','PROVIDER_ARTIFACT','PROVIDER_MANIFEST_SHA'),values,strict=True))}
                result=subprocess.run(['bash','-euo','pipefail','-c',script],env=env,capture_output=True,text=True)
                self.assertEqual(result.returncode==0,ok,result.stderr)
                if ok:self.assertEqual(out.read_text(),'selected='+str(any(values)).lower()+'\n')
                self.assertNotIn('LEAK',result.stdout)

    def test_workflow_shell_syntax_conditions_order_and_raw_retention_boundary(self):
        for s in STEPS:
            if 'run' in s:
                result=subprocess.run(['bash','-n'],input=s['run'],text=True,capture_output=True)
                self.assertEqual(result.returncode,0,s['name']+result.stderr)
        download=step('Download explicitly selected provider evidence outside public runtime')
        self.assertIn("steps.bundle.outputs.has_work == 'true'",download['if'])
        self.assertIn('inputs.participation_only != true',download['if'])
        self.assertIn("steps.provider.outputs.selected == 'true'",download['if'])
        self.assertEqual(download['with']['run-id'],'${{ inputs.provider_evidence_run_id }}')
        self.assertEqual(download['with']['name'],'${{ inputs.provider_evidence_artifact }}')
        self.assertEqual(download['with']['path'],'${{ runner.temp }}/xc-provider-evidence')
        upload=step('Retain complete shadow evidence')['with']['path']
        self.assertNotIn('xc-provider-evidence',upload)
        self.assertLess(STEPS.index(download),STEPS.index(step('Materialize validated model runtime')))
        self.assertLess(STEPS.index(step('Materialize validated model runtime')),STEPS.index(step('Deliver one normal model with independent product readiness')))
        self.assertIn('/pipelines/cross_country_provider_ledger.py',step('Check out bounded blog runtime')['with']['sparse-checkout'])

    def test_actual_materializer_shell_provider_default_missing_and_old_source(self):
        source=step('Materialize validated model runtime')['run']
        expected='ec1a9a30db7fe2a8de457b229a181bed2c4c37926080510fc5e8061b587942ea'
        for case in ('provider','default_legacy','default_none','missing_args','old_source'):
            with self.subTest(case=case),tempfile.TemporaryDirectory() as d:
                root=Path(d).resolve();bin=root/'bin';bin.mkdir();calls=root/'calls.jsonl'
                helper=root/'external/ski/elo/python/ski/polars/cross_country_prediction_elo_shadow.py';helper.parent.mkdir(parents=True)
                helper.write_text('fictional source')
                actual=p.digest(helper.read_bytes());script=source.replace(expected,actual if case!='old_source' else '0'*64)
                script=script.replace('${{ inputs.participation_only }}','false').replace('${{ steps.provider.outputs.selected }}','true' if case in ('provider','missing_args','old_source') else 'false')
                wrapper='#!'+sys.executable+'\n'+'''import os,sys,json,subprocess
from pathlib import Path
args=sys.argv[1:]
with open(os.environ['CALLS'],'a') as out:out.write(json.dumps(args)+'\\n')
if args==['-']:
 code=sys.stdin.read()
 if 'verify_elevation_histories' not in code:
  raise SystemExit(subprocess.run([os.environ['REAL_PYTHON'],'-'],input=code,text=True).returncode)
'''
                py=bin/'python3';py.write_text(wrapper);py.chmod(0o755)
                bundle=root/'bundle';bundle.mkdir();(bundle/'men_startlist.csv').write_text('fictional\nrow\n');(bundle/'ladies_startlist.csv').write_text('fictional\n')
                raw=root/'xc-provider-evidence';raw.mkdir()
                if case=='provider':(raw/'consumer-args.nul').write_bytes(b'--provider-capture\0fictional-path\0')
                if case=='default_legacy':
                    ledger=root/'.fantasyxc-handoff/fis-prediction-ledger.csv';ledger.parent.mkdir();ledger.write_text('fictional')
                env={**os.environ,'PATH':str(bin)+os.pathsep+os.environ['PATH'],'CALLS':str(calls),'REAL_PYTHON':sys.executable,
                     'RUNNER_TEMP':str(root),'GITHUB_WORKSPACE':str(root),'BUNDLE_ROOT':str(bundle),
                     'RUNTIME_ROOT':str(root/'runtime'),'SHADOW_ROOT':str(root/'shadow'),'RATING_ROOT':str(root/'ratings'),'LOGICAL_DATE':'2026-12-08'}
                result=subprocess.run(['bash','-euo','pipefail','-c',script],cwd=root,env=env,capture_output=True,text=True)
                self.assertEqual(result.returncode==0,case not in ('missing_args','old_source'),result.stderr)
                entries=[json.loads(line) for line in calls.read_text().splitlines()]
                materialize=[a for a in entries if a[:2]==['-m','pipelines.cross_country_weekend_consumer']]
                rating=[a for a in entries if a and a[0].endswith('cross_country_prediction_elo_shadow.py')]
                if case in ('missing_args','old_source'):self.assertEqual(materialize,[])
                elif case=='provider':
                    self.assertIn('--recorded-baseline-only',rating[0]);self.assertNotIn('--prediction-ledger',rating[0]);self.assertIn('--provider-capture',materialize[0])
                elif case=='default_legacy':self.assertIn('--prediction-ledger',rating[0]);self.assertNotIn('--provider-capture',materialize[0])
                else:self.assertEqual(rating,[]);self.assertNotIn('--prediction-elo-root',materialize[0])


if __name__=='__main__':unittest.main()
