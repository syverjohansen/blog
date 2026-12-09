"""Synthetic guards only: no provider requests, models, ratings or history data."""
import copy,csv,json,os,subprocess,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
import yaml
from pipelines import xc_prediction_discovery as module

ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/xc-b-tier-discovery.yml'


def fixture(root):
    pins,manifest=module.configuration();root.mkdir()
    pages=[];attempts=[];total=0
    for provider,url in pins['index_urls'].items():
        raw=('<html>fictional '+provider+' index</html>').encode();name='raw-'+module.sha(url.encode())+'.html'
        (root/name).write_bytes(raw);total+=len(raw)
        pages.append({'provider':provider,'url':url,'file':name,'bytes':len(raw),'sha256':module.sha(raw),
            'retrieved_at':'2026-12-08T12:00:00+00:00','response':{'url':url,'status':200,'headers':{},'content_type':'text/html'}})
        attempts.append({'provider':provider,'url':url,'started_at':'2026-12-08T11:59:59+00:00'})
    with (root/'source-observations.csv').open('w',newline='') as stream:
        writer=csv.DictWriter(stream,fieldnames=module.FIELDS,lineterminator='\n');writer.writeheader()
    for name in ('fis-category-catalog.json','flgr-discovered-races.json'):(root/name).write_text('{}\n')
    report={'schema_version':manifest['schema_version'],'status':'captured_evidence_not_numeric_ledger',
        'capture_mode':'discovery_only','as_of':manifest['as_of'],'from_date':manifest['from_date'],'season':manifest['season'],
        'manifest_sha256':pins['manifest_sha256'],'pages':pages,'attempts':attempts,'races':[],
        'source_rows':0,'bytes_consumed':total,'source_observations_sha256':module.sha((root/'source-observations.csv').read_bytes()),
        'numeric_prediction_ledger':None,'canonical_mapping_applied':False,'accepted_history_modified':False,
        'publication_eligible':False,'legacy_fuzzy_mapper_invoked':False,'legacy_flgr_K1_replay_invoked':False,
        'prediction_only_source':True,'reviewed_crosswalk_required_for_FLGR_FIS_link':True,'retry_count':0}
    save(root,report);return report


def save(root,report):(root/'report.json').write_text(json.dumps(report))


class DiscoveryCallerTests(unittest.TestCase):
    def test_fixed_plan_pins_merged_source_and_only_two_indexes(self):
        pins,manifest=module.configuration()
        self.assertEqual(pins['ski_revision'],'5ef301e4f2f1881e72934b15d0db3278d41948ca')
        self.assertEqual(pins['manifest_sha256'],'90c357ba20e1a3d16a3be7d58f4fee88bfd563cc657760f4b7b3a22275b17961')
        self.assertEqual(manifest['races'],[]);self.assertEqual(manifest['bounds']['max_requests'],2)
        from urllib.parse import parse_qs,urlparse
        self.assertEqual(parse_qs(urlparse(pins['index_urls']['fis']).query)['categorycode'],['WC'])
        self.assertEqual(next(m['sha256'] for m in pins['modules'] if m['path'].endswith('cross_country_prediction_capture.py')),
            '75a9ae133f020ac7ef6c28fa5ff6ff9b63ea492ff25499ec5ee71ce46228e5a3')
        self.assertEqual(next(m['sha256'] for m in pins['modules'] if m['path'].endswith('cross_country_prediction_elo_policy.json')),
            'b1e79f719b5c65fd3fb0926756c69bfae11a45efaccd35d55119df009a50a5d7')
        self.assertEqual({x['path'].split('/')[-1] for x in pins['modules']},
            {'cross_country_prediction_capture.py','cross_country_flgr_results.py','cross_country_results_backfill.py',
             'cross_country_results_gap.py','cross_country_prediction_sources.py','schedule_sources.py',
             'cross_country_results_elo_replay.py','cross_country_prediction_elo_policy.json'})

    def test_consistent_old_unfiltered_receipt_cannot_be_retagged_as_new(self):
        with tempfile.TemporaryDirectory() as d:
            root=Path(d).resolve()/'capture';report=fixture(root)
            page=report['pages'][0];old_name=page['file']
            old_url=page['url'].replace('categorycode=WC&','categorycode=&')
            page['url']=report['attempts'][0]['url']=page['response']['url']=old_url
            page['file']='raw-'+module.sha(old_url.encode())+'.html'
            (root/old_name).rename(root/page['file']);save(root,report)
            with self.assertRaisesRegex(ValueError,'index URL/provider'):
                module.verify_output(root)

    def test_source_revision_and_bytes_are_guarded_before_capture(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);(root/'capture.py').write_bytes(b'fictional source')
            config={'ski_revision':'a'*40,'modules':[{'path':'capture.py','bytes':16,'sha256':module.sha(b'fictional source')}]}
            with patch.object(module,'configuration',return_value=(config,{})),patch.object(module.subprocess,'check_output',return_value='a'*40+'\n'):
                module.verify_source(root)
                (root/'capture.py').write_bytes(b'changed')
                with self.assertRaisesRegex(ValueError,'bytes'):module.verify_source(root)
            with patch.object(module,'configuration',return_value=(config,{})),patch.object(module.subprocess,'check_output',return_value='b'*40+'\n'):
                with self.assertRaisesRegex(ValueError,'revision'):module.verify_source(root)

    def test_valid_synthetic_discovery_and_independent_mutations(self):
        changes=[lambda r:r.update(fixture_only=True),lambda r:r.update(source_rows=1),
            lambda r:r.update(numeric_prediction_ledger='source-observations.csv'),lambda r:r.update(canonical_mapping_applied=True),
            lambda r:r.update(accepted_history_modified=True),lambda r:r.update(publication_eligible=True),
            lambda r:r.update(retry_count=1),lambda r:r.update(capture_mode='explicit_race_manifest'),
            lambda r:r['pages'][0].update(url='https://unapproved.example/'),
            lambda r:r['pages'][0].update(url=module.configuration()[0]['index_urls']['fis'].replace('categorycode=WC&','categorycode=&')),
            lambda r:r['pages'][0]['response'].update(status=302),lambda r:r['pages'][0].update(sha256='0'*64),
            lambda r:r['pages'][0].update(retrieved_at='2026-12-08T12:00:00'),
            lambda r:r['pages'][0]['response'].update(transport='fictional'),lambda r:r.update(bytes_consumed=0)]
        for change in changes:
            with self.subTest(change=change),tempfile.TemporaryDirectory() as directory:
                root=Path(directory)/'capture';report=fixture(root)
                accepted=module.verify_output(root);self.assertIsNone(accepted['numeric_prediction_ledger'])
                change(report);save(root,report)
                with self.assertRaises(ValueError):module.verify_output(root)

    def test_result_row_extra_file_and_symlink_rejected(self):
        for kind in ('row','file','link'):
            with self.subTest(kind=kind),tempfile.TemporaryDirectory() as directory:
                root=Path(directory)/'capture';report=fixture(root)
                if kind=='row':
                    with (root/'source-observations.csv').open('a') as f:f.write('fis,not-authorized\n')
                    report['source_observations_sha256']=module.sha((root/'source-observations.csv').read_bytes());save(root,report)
                elif kind=='file':(root/'numeric-ledger.csv').write_text('never allowed')
                else:
                    raw=root/report['pages'][0]['file'];body=raw.read_bytes();raw.unlink();elsewhere=Path(directory)/'elsewhere';elsewhere.write_bytes(body);raw.symlink_to(elsewhere)
                with self.assertRaises(ValueError):module.verify_output(root)

    def test_actual_workflow_is_manual_readonly_and_no_overlay_or_publish(self):
        doc=yaml.safe_load(WORKFLOW.read_text());triggers=doc.get('on',doc.get(True))
        self.assertEqual(set(triggers),{'workflow_dispatch'});self.assertEqual(doc['permissions'],{'contents':'read'})
        steps=doc['jobs']['discovery']['steps'];capture=next(s for s in steps if s.get('id')=='capture')
        self.assertIn('timeout --signal=TERM --kill-after=5s 90s',capture['run']);self.assertIn('ulimit -v 524288',capture['run'])
        self.assertIn('--allow-network',capture['run']);self.assertIn('90c357ba',capture['run'])
        artifact=steps[-1];self.assertEqual(artifact['if'],'always()');self.assertEqual(artifact['with']['retention-days'],7)
        text=WORKFLOW.read_text()
        for forbidden in ('git push','--prediction-ledger','--prediction-elo-root','SMTP','BLOG_AUTOMATION_TOKEN','Rscript','schedule:'):
            self.assertNotIn(forbidden,text)
        self.assertLess(next(i for i,s in enumerate(steps) if s.get('name')=='Verify merged capture and recorded-debut source'),steps.index(capture))

    def test_runner_path_is_set_by_step_not_unsupported_job_context(self):
        doc=yaml.safe_load(WORKFLOW.read_text());job=doc['jobs']['discovery'];steps=job['steps']
        self.assertNotIn('runner.',json.dumps(job.get('env',{})))
        setup=next(s for s in steps if s.get('name')=='Set bounded capture path')
        capture=next(s for s in steps if s.get('id')=='capture')
        self.assertLess(steps.index(setup),steps.index(capture))
        self.assertNotIn('${{',setup['run'])
        with tempfile.TemporaryDirectory() as d:
            envfile=Path(d)/'github-env'
            result=subprocess.run(['bash','-euo','pipefail','-c',setup['run']],
                env={**os.environ,'RUNNER_TEMP':d,'GITHUB_ENV':str(envfile)},capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr)
            self.assertEqual(envfile.read_text(),'CAPTURE_ROOT='+d+'/xc-b-tier-index-capture\n')
        # runner.temp remains valid in step-level upload paths; only job env was invalid.
        self.assertIn('${{ runner.temp }}',steps[-1]['with']['path'])

    def test_actual_capture_shell_preserves_timeout_failure_receipt_no_retry(self):
        doc=yaml.safe_load(WORKFLOW.read_text());body=next(s['run'] for s in doc['jobs']['discovery']['steps'] if s.get('id')=='capture')
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);binary=root/'timeout'
            binary.write_text('#!/bin/bash\nprintf "%s\\n" "$@" >> "$RUNNER_TEMP/timeout-args.txt"\nexit 124\n');binary.chmod(0o755)
            env={**os.environ,'PATH':str(root)+os.pathsep+os.environ['PATH'],'RUNNER_TEMP':str(root),'CAPTURE_ROOT':str(root/'out')}
            result=subprocess.run(['/bin/bash','-e','-c',body],env=env,capture_output=True,text=True)
            self.assertEqual(result.returncode,124);receipt=json.loads((root/'xc-discovery-execution.json').read_text())
            self.assertEqual(receipt['capture_exit_code'],124);self.assertFalse(receipt['numeric_ledger_permitted'])
            args=(root/'timeout-args.txt').read_text();self.assertEqual(args.count('--signal=TERM'),1)
            self.assertFalse((root/'out').exists())


if __name__=='__main__':unittest.main()
