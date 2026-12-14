"""Actual Hugo checks for readable, attributed model/market comparisons."""
from html.parser import HTMLParser
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

from pipelines.weekly_market_recap import market_component

ROOT = Path(__file__).resolve().parents[1]
CREDIT = 'https://odds-api.io/outrights/winter-sports'


class Page(HTMLParser):
    def __init__(self, html):
        super().__init__(convert_charrefs=True)
        self.links = []; self.tags = []; self.text = []
        self.feed(html)
    def handle_starttag(self, tag, attrs):
        self.tags.append(tag)
        if tag == 'a': self.links.append(dict(attrs))
    def handle_data(self, text): self.text.append(text)


class MarketRecapRenderTests(unittest.TestCase):
    def render(self, records, invalid=0, exceeded=False):
        self.assertIsNotNone(shutil.which('hugo'), 'Actual Hugo is required')
        with tempfile.TemporaryDirectory() as directory:
            site=Path(directory)
            for path in ['layouts/shortcodes/weekly-market-recap.html', 'static/css/custom.css']:
                target=site/path; target.parent.mkdir(parents=True,exist_ok=True)
                shutil.copyfile(ROOT/path,target)
            layout=site/'layouts/_default/single.html'; layout.parent.mkdir(parents=True)
            layout.write_text('<article class="post-container">{{ .Content }}</article>')
            (site/'config.toml').write_text('baseURL="https://example.invalid/"\n')
            (site/'content').mkdir()
            (site/'content/probe.md').write_text('---\ntitle: Probe\n---\n'+'\n'.join(market_component(records,invalid,exceeded)))
            result=subprocess.run(['hugo','--source',str(site),'--destination',str(site/'public'),'--noBuildLock'],text=True,capture_output=True)
            self.assertEqual(result.returncode,0,result.stdout+result.stderr)
            return (site/'public/probe/index.html').read_text()

    def record(self):
        return dict(event_date='2026-12-12',event_key='IBU:example',label='Pursuit — men',rows=[
            dict(name='Model favourite',model_percent=25.7,market_percent=10,finish_rank=1,outcome_status='classified'),
            dict(name='Market A',model_percent=15,market_percent=20,finish_rank=3,outcome_status='classified'),
            dict(name='Market B',model_percent=12,market_percent=20,finish_rank=7,outcome_status='classified')])

    def test_prominent_followed_credit_precedes_comparison(self):
        html=self.render([self.record()]); page=Page(html)
        self.assertLess(html.index('Market prices:'),html.index('<table'))
        links=[a for a in page.links if a.get('href')==CREDIT]
        self.assertEqual(len(links),1)
        self.assertFalse({'nofollow','sponsored'} & set(links[0].get('rel','').split()))
        self.assertIn('Odds-API.io',' '.join(page.text))
        self.assertEqual(html.count('scope="col"'),8)

    def test_tied_athletes_keep_separate_finishes_and_percentage_labels(self):
        html=self.render([self.record()]); visible=' '.join(Page(html).text)
        for text in ['Market A','Market B','Finish: 1','Finish: 3','Finish: 7','25.7%','20.0%','Win chance','Implied chance']:
            self.assertIn(text,visible)
        self.assertIn('<details',html)
        self.assertIn('not margin-free probabilities',visible)
        self.assertIn('not a full-field probability score',visible)

    def test_unknown_finish_is_not_zero(self):
        r=self.record();r['rows'][0].update(finish_rank=None,outcome_status='unavailable')
        html=self.render([r]);self.assertIn('Finish: Unavailable',html);self.assertNotIn('Finish: 0',html)

    def test_no_records_and_unavailable_records_are_explicit_and_attributed(self):
        html=self.render([],invalid=2);visible=' '.join(Page(html).text)
        self.assertIn('No authenticated pre-race market comparisons',visible)
        self.assertIn('not counted as failures or zero probabilities',visible)
        self.assertIn('2 comparison record(s)',visible)
        self.assertEqual(len(Page(html).links),1)
        self.assertIn('market recap unavailable',' '.join(Page(self.render([],exceeded=True)).text))

    def test_provider_text_is_not_html_or_shortcode_code(self):
        r=self.record();r['rows'][0]['name']='A <script>alert(1)</script> {{< no-such-shortcode >}}'
        html=self.render([r]);self.assertNotIn('<script>',html);self.assertIn('&lt;script&gt;',html)
        self.assertIn('{{&lt; no-such-shortcode &gt;}}',html)

    def test_diagnostic_css_is_removed_and_mobile_labels_exist(self):
        css=(ROOT/'static/css/custom.css').read_text()
        self.assertNotIn('border-left: 3px solid red',css)
        self.assertIn('@media (max-width: 620px)',css)
        self.assertIn('content: attr(data-label)',css)
        self.assertIn('data-label="Model pick"',self.render([self.record()]))

    def test_brier_zero_is_a_real_score_and_coverage_is_visible(self):
        r=self.record()
        for row in r['rows']:
            row['model_percent']=100 if row['finish_rank']==1 else 0
        html=self.render([r]);visible=' '.join(Page(html).text)
        self.assertIn('Brier score comparison',visible)
        self.assertIn('Known results:',visible)
        self.assertIn('0.0000',visible)
        self.assertIn('not confidence intervals',visible)


if __name__=='__main__': unittest.main()
