"""Execute the actual publish block only against tiny owned local Git repositories."""
import os,subprocess,tempfile,textwrap,unittest
from pathlib import Path
ROOT=Path(__file__).resolve().parents[1]
WORKFLOW=ROOT/'.github/workflows/alpine-site-data-update.yml'

class OutputOnlyPublicationTests(unittest.TestCase):
    def run_case(self,*,shallow=False,prestage=None):
        with tempfile.TemporaryDirectory(prefix='alpine-output-only-') as directory:
            root=Path(directory);origin=root/'origin.git';seed=root/'seed';worker=root/'worker';evidence=root/'evidence';evidence.mkdir()
            env=dict(os.environ,GIT_CONFIG_NOSYSTEM='1',GIT_CONFIG_GLOBAL='/dev/null',GIT_ALLOW_PROTOCOL='file',GIT_TERMINAL_PROMPT='0')
            for key in list(env):
                if key.startswith('GIT_') and key not in {'GIT_CONFIG_NOSYSTEM','GIT_CONFIG_GLOBAL','GIT_ALLOW_PROTOCOL','GIT_TERMINAL_PROMPT'}:env.pop(key)
            def git(cwd,*args,check=True):return subprocess.run(['git',*args],cwd=cwd,env=env,check=check,capture_output=True,text=True)
            git(root,'init','--bare',str(origin));git(root,'init','--initial-branch=main',str(seed))
            git(seed,'config','user.name','Fixture');git(seed,'config','user.email','fixture@example.invalid');git(seed,'remote','add','origin',origin.as_uri())
            (seed/'main-source.py').write_text('accepted main source\n');git(seed,'add','.');git(seed,'commit','-m','base');git(seed,'push','origin','main')
            git(seed,'switch','-c','feature');(seed/'unmerged-source.py').write_text('MUST NEVER REACH MAIN\n');git(seed,'add','.');git(seed,'commit','-m','feature source');feature=git(seed,'rev-parse','HEAD').stdout.strip();git(seed,'push','origin','feature')
            git(root,'init',str(worker));git(worker,'remote','add','origin',origin.as_uri())
            if shallow:git(worker,'fetch','--depth=1','origin','feature');git(worker,'checkout','--detach','FETCH_HEAD')
            else:git(worker,'fetch','origin');git(worker,'checkout','--detach','origin/feature')
            self.assertEqual(git(worker,'rev-parse','--is-shallow-repository').stdout.strip(),'true' if shallow else 'false')
            # Main advances independently AFTER the runtime checkout was selected.
            git(seed,'switch','main');(seed/'concurrent-main.txt').write_text('preserve current main\n');git(seed,'add','.');git(seed,'commit','-m','concurrent main');advanced=git(seed,'rev-parse','HEAD').stdout.strip();git(seed,'push','origin','main')
            outputs={
                'static/python/alpine/excel365/fixture.json':'fixture generated site artifact'}
            for name,data in outputs.items():p=worker/name;p.parent.mkdir(parents=True,exist_ok=True);p.write_text(data)
            if prestage:
                p=worker/prestage;p.parent.mkdir(parents=True,exist_ok=True);p.write_text('forbidden staged change');git(worker,'add','--',prestage)
            source=WORKFLOW.read_text();step=source.split('      - name: Publish validated site artifacts',1)[1].split('      - name:',1)[0];code=textwrap.dedent(step.split('        run: |\n',1)[1])
            executed=subprocess.run(['bash','-e','-o','pipefail','-c',code],cwd=worker,env=dict(env,SEASON='2027',SKI_SHA='b'*40,RUNNER_TEMP=str(evidence),GITHUB_STEP_SUMMARY=str(evidence/'summary.md')),capture_output=True,text=True)
            final=git(root,'--git-dir='+str(origin),'rev-parse','refs/heads/main').stdout.strip()
            if prestage:
                self.assertNotEqual(executed.returncode,0);self.assertIn('Unexpected pre-staged changes',executed.stderr);self.assertEqual(final,advanced);self.assertFalse((evidence/'alpine-site-publication-output.patch').exists());return
            self.assertEqual(executed.returncode,0,executed.stdout+executed.stderr)
            self.assertEqual(git(root,'--git-dir='+str(origin),'show','--format=%P','--no-patch',final).stdout.strip(),advanced)
            self.assertEqual(git(root,'--git-dir='+str(origin),'merge-base','--is-ancestor',feature,final,check=False).returncode,1)
            self.assertNotEqual(git(root,'--git-dir='+str(origin),'cat-file','-e',final+':unmerged-source.py',check=False).returncode,0)
            self.assertEqual(git(root,'--git-dir='+str(origin),'show',final+':main-source.py').stdout,'accepted main source\n')
            self.assertEqual(git(root,'--git-dir='+str(origin),'show',final+':concurrent-main.txt').stdout,'preserve current main\n')
            for name,data in outputs.items():self.assertEqual(git(root,'--git-dir='+str(origin),'show',final+':'+name).stdout,data)
            changed=set(git(root,'--git-dir='+str(origin),'diff','--name-only',advanced,final).stdout.splitlines());self.assertEqual(changed,set(outputs))
            patch=(evidence/'alpine-site-publication-output.patch').read_text();self.assertIn('fixture generated site artifact',patch);self.assertNotIn('unmerged-source.py',patch)
    def test_depth1_detached_runtime_publishes_only_output_delta(self):self.run_case(shallow=True)
    def test_full_feature_ancestry_never_becomes_main_ancestry(self):self.run_case(shallow=False)
    def test_pre_staged_source_rejects_without_any_push(self):self.run_case(prestage='main-source.py')
    def test_pre_staged_outside_generated_scope_rejects_without_push(self):self.run_case(prestage='data/unrelated/output.json')
