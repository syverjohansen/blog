"""Actual opt-in CLI E2E: external providers/data are fictional, no core stubs."""
from __future__ import annotations
import copy
import csv
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO=Path(__file__).resolve().parents[1]
FIXTURE=REPO/'tests/fixtures/tour_fantasy/fixture_builder.py'


def sha(path):return hashlib.sha256(path.read_bytes()).hexdigest()


class TourFantasyE2E(unittest.TestCase):
    @unittest.skipUnless(os.environ.get('TOUR_FANTASY_E2E_REQUIRED') == '1',
                         'Dedicated real-R/Ski E2E job only; ordinary Python discovery does not run this scenario')
    def test_opt_in_cli_actual_history_q1_direct_points(self):
        ski=os.environ.get('RUNTIME_SKI_SOURCE')
        rscript=os.environ.get('TOUR_FANTASY_RSCRIPT') or shutil.which('Rscript')
        self.assertTrue(ski,'RUNTIME_SKI_SOURCE exact accepted source checkout required; no skipped E2E')
        self.assertTrue(rscript,'actual R runtime required; no core stubs')
        spec=importlib.util.spec_from_file_location('tour_fixture',FIXTURE)
        fixture=importlib.util.module_from_spec(spec);spec.loader.exec_module(fixture)
        retained=os.environ.get('TOUR_FANTASY_E2E_WORKSPACE')
        temp=None
        if retained:
            root=Path(retained);root.mkdir(parents=True,exist_ok=False)
        else:
            temp=tempfile.TemporaryDirectory(prefix='tour-fantasy-e2e-');root=Path(temp.name)
        # Run the actual production package in an isolated source copy, so source
        # mutation controls do not edit shared/reviewed checkout files.
        isolated=root/'blog-source';(isolated/'pipelines').mkdir(parents=True)
        for path in (REPO/'pipelines').glob('*.py'):
            shutil.copy2(path,isolated/'pipelines'/path.name)
        shutil.copytree(REPO/'pipelines/resources/tour_fantasy_history_v2',isolated/'pipelines/resources/tour_fantasy_history_v2')
        def cli(manifest,output,*,execute=True,success=True):
            command=[sys.executable,'-B','-m','pipelines.cross_country_tour_fantasy','--manifest',str(manifest),'--output-root',str(output)]
            if execute:command.append('--execute')
            result=subprocess.run(command,cwd=isolated,text=True,capture_output=True,timeout=40,
                env={**os.environ,'PYTHONDONTWRITEBYTECODE':'1','GIT_NO_LAZY_FETCH':'1'})
            log=root/(output.name+('-execute' if execute else '-plan')+'.log')
            with log.open('a') as handle:handle.write(result.stdout+'\n'+result.stderr)
            if success:self.assertEqual(result.returncode,0,result.stderr+'\n'+result.stdout)
            else:self.assertNotEqual(result.returncode,0,'required pre-fit HOLD was absent')
            return result
        summaries=[]
        try:
            for shift in [0,1]:
                path,manifest=fixture.build_inputs(root/('inputs-'+str(shift)),ski,rscript,shift=shift)
                output=root/manifest['run_id']
                self.assertIn('PLAN_ONLY',cli(path,output,execute=False).stdout)
                self.assertFalse(output.exists(),'default planning must not create a run')
                cli(path,output)
                request=json.loads((output/'REQUEST.json').read_bytes())
                product=json.loads((output/'PRODUCT.json').read_bytes())['body']
                post=(output/'POST.md').read_text()
                self.assertIs(request['fixture'],True)
                self.assertEqual(request['model_version'],manifest['model_version'])
                self.assertEqual(product['objective_kind'],'DIRECT_EXPECTED_OVERALL_FIS50')
                self.assertEqual(len(request['field']),20)
                for sex in ['M','L']:
                    c=request['coverage']['by_sex'][sex]
                    self.assertEqual((c['original_count'],c['included_count'],c['excluded_count']),(11,10,1))
                    self.assertEqual(c['excluded'][0]['reason'],'NO_ACCEPTED_CANONICAL_ID')
                    cells=c['form_feature_provenance']
                    self.assertEqual(sum(p['status']=='IMPUTED_Q1' for p in cells.values()),4)
                    self.assertTrue(all(p['donor_count']==6 for p in cells.values()))
                    self.assertIn(sex+': original 11, included 10, excluded 1',post)
                    query=output/'runtime'/('startlist_tds_men.csv' if sex=='M' else 'startlist_tds_ladies.csv')
                    self.assertEqual(sha(query),c['model_query_sha256'])
                    with query.open(newline='') as h:
                        reader=csv.DictReader(h);self.assertEqual(reader.fieldnames,['ID','Skier','Nation','Price']);self.assertEqual(len(list(reader)),10)
                with (output/'model/DIRECT-PREDICTIONS.csv').open(newline='') as h:
                    current=[r for r in csv.DictReader(h) if int(r['edition'])==manifest['plan']['query_edition']]
                self.assertEqual({(r['sex'],r['ID']) for r in current},{(r['sex'],r['model_id']) for r in request['field']})
                new=[r for r in current if int(r['History_N'])==0]
                self.assertTrue(new)
                self.assertTrue(all(r['mu_raw']==r['base_mu_raw'] and r['direct_expected_FIS50']==r['base_direct_expected_FIS50'] for r in new))
                self.assertEqual((output/'model/FIT-COUNT.txt').read_text().strip(),'26')
                self.assertIn('IMPUTED_Q1',post);self.assertIn('draft: true',post);self.assertIn('Not confirmed starters/current eligibility',post)
                first={str(p.relative_to(output)):(sha(p),p.stat().st_mtime_ns) for p in output.rglob('*') if p.is_file()}
                self.assertIn('REUSED_IMMUTABLE_RESULT',cli(path,output).stdout)
                self.assertEqual(first,{str(p.relative_to(output)):(sha(p),p.stat().st_mtime_ns) for p in output.rglob('*') if p.is_file()},'repeat must not fit or mutate persisted evidence')
                summaries.append({'edition':manifest['plan']['query_edition'],'fixture':True,'publication':'disabled','coverage':request['coverage'],'predictions':current,'team':product['team'],'cost':product['cost'],'direct_expected_FIS50':product['expected_FIS50_points']})
                if shift==0:
                    # Actual omitted resolver/verification code changes must HOLD
                    # before reusing saved outputs; no scientific refit is needed.
                    for module,marker in [
                        ('cross_country_individual_publication.py','    retained = excluded = 0'),
                        ('cross_country_site_data.py','    if not re.fullmatch(r"[0-9a-f]{40}", source_ref):')]:
                        helper=isolated/'pipelines'/module;before_helper=helper.read_bytes()
                        changed_helper=before_helper.decode().replace(marker,'    raise RuntimeError("changed resolver must be held before execution")\n'+marker,1)
                        self.assertNotEqual(changed_helper.encode(),before_helper)
                        try:
                            helper.write_text(changed_helper)
                            failed=cli(path,output,success=False)
                            self.assertIn('different source/inputs',failed.stderr)
                        finally:helper.write_bytes(before_helper)
                    # Working Ski bytes must authenticate even on cached reuse.
                    member=manifest['ski_code']['members'][0]
                    helper=Path(manifest['ski_code']['root'])/member['path'];before_helper=helper.read_bytes()
                    try:
                        helper.write_bytes(before_helper+b'\n# changed isolated registry API\n')
                        failed=cli(path,output,success=False)
                        self.assertIn('named input hash/size/stat changed',failed.stderr)
                    finally:helper.write_bytes(before_helper)
                    self.assertIn('REUSED_IMMUTABLE_RESULT',cli(path,output).stdout)
                    self.assertEqual(first,{str(p.relative_to(output)):(sha(p),p.stat().st_mtime_ns) for p in output.rglob('*') if p.is_file()})
                    bad=copy.deepcopy(manifest);bad['current_field']['M'].append(copy.deepcopy(bad['current_field']['M'][0]));bad['plan']['contexts'][-1]['field_sha256']=hashlib.sha256(fixture.canonical(bad['current_field'])).hexdigest()
                    bad['run_id']='duplicate-field';bp=root/'duplicate.json';bp.write_bytes(fixture.canonical(bad));cli(bp,root/bad['run_id'],success=False);self.assertFalse((root/bad['run_id']).exists())
                    bad=copy.deepcopy(manifest);bad['fixture']=False;bad['plan']['fixture']=False;bad['run_id']='unadmitted-real';bp=root/'unadmitted.json';bp.write_bytes(fixture.canonical(bad));cli(bp,root/bad['run_id'],success=False);self.assertFalse((root/bad['run_id']).exists())
                    # An input/config change cannot reuse a completed output namespace.
                    bad=copy.deepcopy(manifest);bad['diagnostics']['seed']+=1;bp=root/'changed.json';bp.write_bytes(fixture.canonical(bad));cli(bp,output,success=False)
            (root/'SAMPLE.json').write_bytes(fixture.canonical(summaries))
            (root/'RESULT.json').write_bytes(fixture.canonical({'status':'PASS','fixture':True,'actual_entrypoint':'pipelines.cross_country_tour_fantasy','annual_runs':2,'fits':52,'repeat_refits':0,'raw_to_included_per_sex':'11->10','unexercised':['real current inputs/eligibility','provider/social acquisition','production model adoption','Hugo/deployment/account/scheduling']}))
        finally:
            if temp:temp.cleanup()


if __name__=='__main__':unittest.main()
