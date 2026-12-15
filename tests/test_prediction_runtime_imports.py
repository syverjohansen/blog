"""Actual entry imports under Git sparse rules; no inputs/network/models."""
import ast
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
import yaml

ROOT=Path(__file__).resolve().parents[1]
FIXTURE=ROOT/'tests/fixtures/prediction_runtime_imports'
SKI_BASE=Path('elo/python/ski/polars')
MISSING=('cross_country_athlete_registry','cross_country_prediction_sources',
         'cross_country_archive_identity','cross_country_source_identity_curation')

def workflow(name):
    return yaml.load((ROOT/f'.github/workflows/{name}.yml').read_text(),Loader=yaml.BaseLoader)

def patterns(name,repository):
    steps=workflow(name)['jobs']['shadow']['steps']
    step=next(s for s in steps if s.get('uses','').startswith('actions/checkout') and
              s.get('with',{}).get('repository','blog')==repository)
    assert step['with']['sparse-checkout-cone-mode']=='false'
    return step['with']['sparse-checkout'].splitlines()

def blog_sources():
    pending=['pipelines/alpine_shadow_runner.py','pipelines/__init__.py'];seen=set()
    while pending:
        path=pending.pop()
        if path in seen:continue
        seen.add(path);source=ROOT/path
        if not source.is_file():raise AssertionError('missing entry source dependency: '+path)
        nodes=list(ast.iter_child_nodes(ast.parse(source.read_text())))
        while nodes:
            node=nodes.pop()
            if isinstance(node,(ast.FunctionDef,ast.AsyncFunctionDef)):
                continue # --help never enters operational function bodies.
            nodes.extend(ast.iter_child_nodes(node))
            if isinstance(node,ast.ImportFrom) and node.module and node.module.startswith('pipelines.'):
                pending.append(node.module.replace('.','/')+'.py')
            if isinstance(node,ast.Import):
                pending.extend(a.name.replace('.','/')+'.py' for a in node.names if a.name.startswith('pipelines.'))
    return {path:(ROOT/path).read_bytes() for path in seen}

class RuntimeImportTests(unittest.TestCase):
    def sparse(self,files,rules):
        temp=tempfile.TemporaryDirectory();self.addCleanup(temp.cleanup);root=Path(temp.name).resolve()
        for relative,raw in files.items():
            p=root/relative;p.parent.mkdir(parents=True,exist_ok=True);p.write_bytes(raw)
        env={**os.environ,'GIT_CONFIG_NOSYSTEM':'1','GIT_CONFIG_GLOBAL':os.devnull,
             'GIT_NO_LAZY_FETCH':'1','GIT_NO_REPLACE_OBJECTS':'1','GIT_ALLOW_PROTOCOL':''}
        for key in ('GIT_DIR','GIT_WORK_TREE','GIT_INDEX_FILE'):
            env.pop(key,None)
        def git(*args,input=None):
            subprocess.run(['git','-C',str(root),*args],env=env,input=input,text=True,check=True,capture_output=True)
        git('init','-q');git('add','.')
        git('-c','user.name=Source Fixture','-c','user.email=fixture@example.invalid','commit','-qm','source only')
        git('sparse-checkout','init','--no-cone')
        git('sparse-checkout','set','--no-cone','--stdin',input='\n'.join(rules)+'\n')
        return root

    def entry(self,root,tour=False,blocked=False):
        code=r'''
import importlib.abc,pathlib,runpy,sys
root=pathlib.Path(sys.argv[1]);tour=sys.argv[2]=='tour'
def audit(event,args):
    if event in ('socket.connect','subprocess.Popen'):raise AssertionError('operational call during import')
    if event=='open' and isinstance(args[0],(str,bytes)) and str(args[0]).lower().endswith(('.csv','.json')):
        raise AssertionError('data read during import: '+str(args[0]))
sys.addaudithook(audit)
if sys.argv[3]=='blocked':
    class Missing(importlib.abc.MetaPathFinder):
        def find_spec(self,fullname,path=None,target=None):
            if fullname=='bs4' or fullname.startswith('bs4.'):
                raise ModuleNotFoundError("No module named 'bs4'")
    sys.meta_path.insert(0,Missing())
if tour:
    path=root/'elo/python/ski/polars/cross_country_tour_inputs.py'
    sys.path.insert(0,str(path.parent));sys.argv=[str(path),'--help'];runpy.run_path(str(path),run_name='__main__')
else:
    sys.path.insert(0,str(root));sys.argv=['alpine_shadow_runner','--help']
    runpy.run_module('pipelines.alpine_shadow_runner',run_name='__main__')
'''
        return subprocess.run([sys.executable,'-I','-B','-c',code,str(root),'tour' if tour else 'alpine',
                               'blocked' if blocked else 'available'],cwd=root,text=True,capture_output=True,timeout=20)

    def ski_files(self):
        doc=json.loads((FIXTURE/'SOURCE.json').read_text())
        self.assertEqual(doc['revision'],'2d6dfa4eef05dbb651cb47dce2e64c3cf0177aab')
        files={}
        for item in doc['files']:
            raw=(FIXTURE/'ski'/item['file']).read_bytes()
            self.assertEqual(hashlib.sha256(raw).hexdigest(),item['sha256'])
            files[str(SKI_BASE/item['file'])]=raw
        return files

    def test_tour_actual_sparse_entry_imports_complete_transitive_closure(self):
        root=self.sparse(self.ski_files(),patterns('cross-country-tour-shadow','syverjohansen/ski'))
        for name in MISSING:self.assertTrue((root/SKI_BASE/(name+'.py')).is_file())
        result=self.entry(root,tour=True);self.assertEqual(result.returncode,0,result.stderr)
        self.assertIn('--men-chrono',result.stdout);self.assertIn('--logical-date',result.stdout)

    def test_original_tour_inventory_reproduces_registry_failure(self):
        rules=[p for p in patterns('cross-country-tour-shadow','syverjohansen/ski')
               if not any(p.endswith('/'+name+'.py') for name in MISSING)]
        result=self.entry(self.sparse(self.ski_files(),rules),tour=True)
        self.assertNotEqual(result.returncode,0)
        self.assertIn("No module named 'cross_country_athlete_registry'",result.stderr)

    def test_each_added_dependency_required_by_real_import(self):
        for name in MISSING:
            with self.subTest(module=name):
                rules=[p for p in patterns('cross-country-tour-shadow','syverjohansen/ski') if not p.endswith('/'+name+'.py')]
                result=self.entry(self.sparse(self.ski_files(),rules),tour=True)
                self.assertNotEqual(result.returncode,0);self.assertIn('ModuleNotFoundError',result.stderr)
                self.assertIn(name,result.stderr)

    def test_alpine_actual_sparse_entry_imports_with_available_bs4(self):
        result=self.entry(self.sparse(blog_sources(),patterns('alpine-production-shadow','blog')))
        self.assertEqual(result.returncode,0,result.stderr)
        self.assertIn('--skip-no-race',result.stdout);self.assertIn('--allow-network',result.stdout)

    def test_missing_bs4_reproduces_alpine_failure_before_arguments(self):
        result=self.entry(self.sparse(blog_sources(),patterns('alpine-production-shadow','blog')),blocked=True)
        self.assertNotEqual(result.returncode,0);self.assertIn("No module named 'bs4'",result.stderr)

    def test_no_race_installs_declared_bs4_before_import(self):
        steps=workflow('alpine-production-shadow')['jobs']['shadow']['steps'];names=[s.get('name') for s in steps]
        install=steps[names.index('Install Alpine entrypoint parser dependency')]
        self.assertNotIn('if',install)
        required=next(line for line in (ROOT/'pipelines/requirements-integration.txt').read_text().splitlines()
                      if line.startswith('beautifulsoup4=='))
        self.assertIn(required,install['run'])
        probe=steps[names.index('Verify Alpine shadow entrypoint imports')];self.assertNotIn('if',probe)
        self.assertIn('-m pipelines.alpine_shadow_runner --help',probe['run'])
        self.assertLess(names.index(install['name']),names.index(probe['name']))
        self.assertLess(names.index(probe['name']),names.index('Run publication-disabled production shadow'))
        self.assertIn('--skip-no-race',steps[names.index('Run publication-disabled production shadow')]['run'])
        enforce=steps[names.index('Enforce retained shadow result')]['run']
        for text in ('shadow manifest is missing','outcome != "success"','status not in {"passed", "skipped"}'):
            self.assertIn(text,enforce)
        self.assertTrue(any(s.get('name')=='Install publication validation dependency'
                            for s in workflow('alpine-production-shadow')['jobs']['publish_prediction_post']['steps']))

    def test_tour_preflight_before_bundle_preserves_normal_model(self):
        steps=workflow('cross-country-tour-shadow')['jobs']['shadow']['steps'];names=[s.get('name') for s in steps]
        probe=steps[names.index('Verify Tour input entrypoint imports')]
        self.assertEqual(probe['working-directory'],'external/ski/elo/python/ski/polars')
        self.assertIn('cross_country_tour_inputs.py --help',probe['run'])
        self.assertLess(names.index(probe['name']),names.index('Build isolated Tour opening bundle'))
        self.assertIn('--logical-date',steps[names.index('Build isolated Tour opening bundle')]['run'])

if __name__=='__main__':unittest.main()
