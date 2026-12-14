"""Build the real head template to verify deployment-safe stylesheet URLs."""
import hashlib
from html.parser import HTMLParser
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
ROOT=Path(__file__).resolve().parents[1]
class Styles(HTMLParser):
    def __init__(self,html):
        super().__init__();self.urls=[];self.feed(html)
    def handle_starttag(self,tag,attrs):
        a=dict(attrs)
        if tag=='link' and a.get('rel')=='stylesheet' and '/css/custom.css' in a.get('href',''):self.urls.append(a['href'])
class CustomStylesheetVersionTest(unittest.TestCase):
    def test_content_changes_invalidate_url_and_unchanged_bytes_stay_stable(self):
        self.assertIsNotNone(shutil.which('hugo'))
        with tempfile.TemporaryDirectory() as d:
            site=Path(d)
            for p in ['layouts/partials','layouts/_default','content','static/css']:(site/p).mkdir(parents=True)
            shutil.copyfile(ROOT/'layouts/partials/head.html',site/'layouts/partials/head.html')
            (site/'layouts/_default/single.html').write_text('{{ partial "head.html" . }}<body>{{ .Content }}</body>')
            (site/'config.toml').write_text('baseURL="https://example.invalid/blog/"\n')
            (site/'content/probe.md').write_text('---\ntitle: Probe\n---\nVisible content')
            urls=[]
            for css in ['.legacy { color: red; }','.legacy { color: red; }','.nn-brier-table td { padding: 14px; }']:
                (site/'static/css/custom.css').write_text(css)
                r=subprocess.run(['hugo','--source',str(site),'--destination',str(site/'public'),'--noBuildLock'],capture_output=True,text=True)
                self.assertEqual(r.returncode,0,r.stdout+r.stderr)
                html=(site/'public/probe/index.html').read_text();found=Styles(html).urls
                self.assertEqual(found,['/blog/css/custom.css?v='+hashlib.sha256(css.encode()).hexdigest()[:12]])
                self.assertIn('Visible content',html);self.assertEqual((site/'public/css/custom.css').read_text(),css);urls.append(found[0])
            self.assertEqual(urls[0],urls[1]);self.assertNotEqual(urls[1],urls[2])
if __name__=='__main__':unittest.main()
