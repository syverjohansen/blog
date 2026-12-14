"""Render the actual XC shortcode with Hugo; no provider or model calls."""
import json
from html.parser import HTMLParser
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
TEMPLATE = ROOT / 'layouts/shortcodes/cross-country/datatable.html'


class Links(HTMLParser):
    def __init__(self, text):
        super().__init__(convert_charrefs=True)
        self.links = []
        self.feed(text)
    def handle_starttag(self, tag, attrs):
        if tag == 'a':
            self.links.append(dict(attrs).get('href'))


class RecapCanonicalIDRenderTests(unittest.TestCase):
    def render(self, identifiers):
        self.assertIsNotNone(shutil.which('hugo'), 'Actual Hugo is required')
        with tempfile.TemporaryDirectory() as directory:
            site=Path(directory)
            shortcode=site/'layouts/shortcodes/cross-country/datatable.html'
            shortcode.parent.mkdir(parents=True)
            shutil.copyfile(TEMPLATE,shortcode)
            layout=site/'layouts/_default/single.html';layout.parent.mkdir(parents=True)
            layout.write_text('{{ .Content }}')
            (site/'config.toml').write_text('baseURL="https://example.invalid/"\n')
            (site/'content').mkdir()
            (site/'content/probe.md').write_text('---\ntitle: Probe\n---\n{{< cross-country/datatable "probe" >}}')
            (site/'data').mkdir()
            rows=[[f'Actor {i}',identifier,'M' if i%2==0 else 'L',1.25]
                  for i,identifier in enumerate(identifiers)]
            (site/'data/probe.json').write_text(json.dumps({'headers':['Skier','ID','Sex','Value'],'rows':rows}))
            result=subprocess.run(['hugo','--source',str(site),'--destination',str(site/'public'),
                                   '--noBuildLock'],text=True,capture_output=True)
            page=site/'public/probe/index.html'
            return result, page.read_text() if page.exists() else ''

    def test_numeric_small_large_signed_and_exact_string_ids(self):
        ids=[123,3300906,3426345,-110925,'3426345','-110925',3300906.0,
             9007199254740991,'9007199254740991','-9007199254740991']
        result,page=self.render(ids)
        self.assertEqual(result.returncode,0,result.stdout+result.stderr)
        expected=[f'/cross-country/skiers/skier/?id={int(identifier)}&gender={"M" if i%2==0 else "L"}'
                  for i,identifier in enumerate(ids)]
        self.assertEqual(Links(page).links,expected)
        self.assertNotIn('e%2b',page)
        self.assertEqual(page.count('>1.25</td>'),len(ids))

    def test_invalid_ids_render_without_links_or_unsafe_coercion(self):
        for identifier in [0,None,True,False,1.5,-1.5,'','0','-0','00123','123.0',
                           '1e3','NaN','Infinity','../123','123&gender=L',
                           'M-110925','fis:123',9007199254740992,
                           '9007199254740992',{'ID':123},[123]]:
            with self.subTest(identifier=identifier):
                result,page=self.render([identifier])
                self.assertEqual(result.returncode,0,result.stdout+result.stderr)
                self.assertIn('invalid canonical LocalID',result.stdout+result.stderr)
                self.assertEqual(Links(page).links,[])
                self.assertIn('Actor 0',page)

    def test_legacy_blank_row_does_not_hide_valid_rows(self):
        result,page=self.render([3300906,'',-110925,None])
        self.assertEqual(result.returncode,0,result.stdout+result.stderr)
        self.assertEqual(Links(page).links,[
            '/cross-country/skiers/skier/?id=3300906&gender=M',
            '/cross-country/skiers/skier/?id=-110925&gender=M'])
        for i in range(4):self.assertIn(f'Actor {i}',page)
        self.assertEqual(page.count('>1.25</td>'),4)


if __name__=='__main__':
    unittest.main()
