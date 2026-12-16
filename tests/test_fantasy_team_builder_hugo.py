"""Actual isolated Hugo shortcode path; source/fictional JSON only."""
import json
from html.parser import HTMLParser
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT=Path(__file__).resolve().parents[1]
class Scripts(HTMLParser):
    def __init__(self):super().__init__();self.active=False;self.payloads=[];self.text=''
    def handle_starttag(self,tag,attrs):
        if tag=='script' and dict(attrs).get('type')=='application/json':self.active=True;self.text=''
    def handle_data(self,data):
        if self.active:self.text+=data
    def handle_endtag(self,tag):
        if tag=='script' and self.active:self.payloads.append(self.text);self.active=False

class TeamBuilderNodeTests(unittest.TestCase):
    @unittest.skipUnless(shutil.which('node'),'Node required for actual browser-core tests')
    def test_actual_javascript_core_and_mounted_controls(self):
        r=subprocess.run(['node','--test','--test-reporter=tap',str(ROOT/'tests/test_fantasy_team_builder.cjs')],
                         text=True,capture_output=True,timeout=20)
        self.assertEqual(r.returncode,0,r.stdout+r.stderr)
        self.assertIn('# pass 15',r.stdout)

@unittest.skipUnless(shutil.which('hugo'),'Hugo required for shortcode integration')
class TeamBuilderHugoTests(unittest.TestCase):
    def build(self,data,path='fantasy-team-builder/fixture.json'):
        temp=tempfile.TemporaryDirectory();self.addCleanup(temp.cleanup);root=Path(temp.name)
        for name in ['layouts/shortcodes','layouts/_default','content/weekly-picks','data/fantasy-team-builder','static/js','static/css']:(root/name).mkdir(parents=True)
        (root/'hugo.toml').write_text('baseURL="https://example.invalid/"\n')
        (root/'layouts/_default/single.html').write_text('<!doctype html><html><head><title>Fictional picks</title></head><body>{{ .Content }}</body></html>')
        for name in ['layouts/shortcodes/fantasy-team-builder.html','static/js/fantasy-team-builder.js','static/css/fantasy-team-builder.css']:shutil.copyfile(ROOT/name,root/name)
        (root/'data/fantasy-team-builder/fixture.json').write_text(json.dumps(data))
        (root/'content/weekly-picks/fixture.md').write_text('---\ntitle: Fictional FantasyXC\n---\n{{< fantasy-team-builder data="'+path+'" >}}\n')
        proc=subprocess.run(['hugo','--source',str(root),'--destination',str(root/'public')],capture_output=True,text=True,timeout=20)
        return root,proc
    def test_actual_hugo_preserves_complete_pool_units_and_safe_script_json(self):
        data=json.loads((ROOT/'tests/fixtures/fantasy_team_builder/complete-pool-v1.json').read_text())
        data['athletes'][0]['label']='Fictional </script><script>alert(1)</script>'
        root,r=self.build(data);self.assertEqual(r.returncode,0,r.stderr)
        html=(root/'public/weekly-picks/fixture/index.html').read_text();parser=Scripts();parser.feed(html)
        self.assertEqual(len(parser.payloads),1);self.assertEqual(json.loads(parser.payloads[0]),data)
        self.assertNotIn('</script><script>alert',html)
        self.assertIn('aria-label="FantasyXC personal team builder"',html)
        self.assertTrue((root/'public/js/fantasy-team-builder.js').is_file())
        self.assertTrue((root/'public/css/fantasy-team-builder.css').is_file())
    def test_actual_hugo_v2_keeps_physical_scope_nulls(self):
        data=json.loads((ROOT/'tests/fixtures/fantasy_builder_integration/physical-pool-v2.json').read_text())
        root,r=self.build(data);self.assertEqual(r.returncode,0,r.stderr)
        parser=Scripts();parser.feed((root/'public/weekly-picks/fixture/index.html').read_text())
        self.assertEqual(json.loads(parser.payloads[0]),data)
    def test_wrong_dataset_path_fails_build(self):
        _,r=self.build({},'../private.json');self.assertNotEqual(r.returncode,0)
    def test_wrong_schema_fails_build(self):
        _,r=self.build({'schema_version':'unreviewed/v9'});self.assertNotEqual(r.returncode,0)

if __name__=='__main__':unittest.main()
