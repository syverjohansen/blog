"""Check a bounded Hugo render against existing winner front matter; no data writes.
Run from repository root: python3 research/evidence/2026-11-30-ui-audit/verify_render.py /tmp/blog-ui-audit-site
"""
import json
import re
import sys
from html.parser import HTMLParser
from pathlib import Path


class Summary(HTMLParser):
    def __init__(self):
        super().__init__()
        self.items = 0
        self.names = []
        self.odds = []
        self.links = []
        self.field = None

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == 'li':
            self.items += 1
        if tag == 'a':
            self.links.append(attrs['href'])
        if tag == 'span':
            self.field = attrs.get('class')

    def handle_endtag(self, tag):
        if tag == 'span':
            self.field = None

    def handle_data(self, data):
        if self.field == 'prediction-preview-athlete':
            self.names.append(data.strip())
        if self.field == 'prediction-preview-odds':
            self.odds.append(float(data.removesuffix('% win')))


root = Path(__file__).resolve().parents[3]
site = Path(sys.argv[1])
report = {'status': 'passed', 'posts': {}}
for day in ('20261129', '20261128', '20261127', '20260221'):
    source = (root / f'content/post/race-picks/{day}.md').read_text()
    front = source.split('---', 2)[1]
    names = re.findall(r'^    winner: "(.*)"$', front, re.M)
    odds = [float(x) for x in re.findall(r'^    win_probability: (.*)$', front, re.M)]
    rendered = (site / f'post/race-picks/{day}/index.html').read_text()
    section = re.search(r'<section class="prediction-preview prediction-summary".*?</section>', rendered, re.S)
    if not names:
        assert section is None, day
        report['posts'][day] = {'metadata_absent': True, 'summary_absent': True}
        continue
    assert section, day
    parsed = Summary()
    parsed.feed(section.group())
    assert parsed.items == len(names), (day, parsed.items, len(names))
    assert parsed.names == names and parsed.odds == odds, day
    ids = set(re.findall(r'\bid="([^"]+)"', rendered))
    assert all(link[1:] in ids for link in parsed.links), day
    assert len(parsed.links) == len(names), day
    report['posts'][day] = {'winner_count': parsed.items, 'values_match_front_matter': True, 'all_section_links_resolve': True, 'probability_tables': len(re.findall(r'<table class="bbref-table"', rendered))}
recap = (site / 'post/weekly-recap/20261130/index.html').read_text()
assert 'class="prediction-preview prediction-summary"' not in recap
report['recap_without_prediction_metadata'] = 'no winner summary'
print(json.dumps(report, indent=2))
