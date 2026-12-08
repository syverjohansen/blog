"""Offline viewer controls only: saved derived data, no fitting or real compute."""
from copy import deepcopy
import hashlib
from html.parser import HTMLParser
import json
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

from pipelines import testing_zone as contract
from pipelines import testing_zone_view as ui

EXAMPLES=ui.ROOT/'docs/examples/testing-zone'


def records():
    race=json.loads((EXAMPLES/'covered-nine.json').read_bytes())
    fantasy=json.loads((EXAMPLES/'fantasy-synthetic.json').read_bytes())
    data=json.loads((EXAMPLES/'fantasy-input.json').read_bytes())
    missing=deepcopy(data);missing['captures']['prices']=None
    unavailable=contract.fantasy_fixture(missing,run_id='synthetic-missing-capture')
    tampered=deepcopy(data);tampered['prices']['100']+=1
    failed=contract.fantasy_fixture(tampered,run_id='synthetic-tampered-capture')
    planned=contract.planned_fixture(data,run_id='synthetic-planned-only')
    return [race,fantasy,unavailable,failed,planned]


class Tags(HTMLParser):
    def __init__(self):super().__init__();self.tags=[];self.scripts=[];self._script=None
    def handle_starttag(self,tag,attrs):
        attrs=dict(attrs);self.tags.append((tag,attrs))
        if tag=='script':self._script={'attrs':attrs,'text':''}
    def handle_data(self,data):
        if self._script is not None:self._script['text']+=data
    def handle_endtag(self,tag):
        if tag=='script' and self._script is not None:self.scripts.append(self._script);self._script=None


class TestingZoneViewTests(unittest.TestCase):
    def test_two_tracks_all_statuses_aggregate_bindings_and_distinct_fantasy_targets(self):
        reports=records();view=ui.view_data(reports)
        self.assertEqual({r['track'] for r in view['runs']},{'race_probability','fantasy_xc'})
        self.assertEqual({r['status'] for r in view['runs']},{'completed','failed','unavailable','not_run'})
        self.assertIn('SYNTHETIC',view['notice']);race=view['runs'][0]
        self.assertEqual(len(race['attempts']),2);self.assertEqual(race['attempts'][0]['status'],'failed')
        self.assertEqual([c['value'] for c in race['coverage']],['9','774','733','41','34'])
        self.assertEqual(race['metrics'][0]['baseline'],reports[0]['results']['archived_diagnostic']['metrics']['sport_event_macro']['biathlon']['targets']['win']['uniform_brier'])
        self.assertIn('unverified',race['chronology'][0]['value']);self.assertIn('not a model change',race['comparison_notice'])
        fantasy=view['runs'][1];self.assertTrue(any(m['label'].startswith('Athlete points') for m in fantasy['metrics']));self.assertTrue(any(m['label'].startswith('Team · realized') for m in fantasy['metrics']))
        for run in view['runs'][2:]:self.assertTrue(all(m['baseline'] is None and m['candidate'] is None for m in run['metrics']))

    def test_scalar_projection_omits_all_paths_team_members_and_private_input_shapes(self):
        reports=records();document=ui.render_html(reports)
        for report in reports:
            for group in ('sources','inputs'):
                for ref in report['provenance'][group]:self.assertNotIn(ref['path'],document)
        for key in ('selected_fis_codes','selected_sexes','canonical_athlete_id','legacy_row','"prices"','"forecasts"','"outcomes"'):self.assertNotIn(key,document)
        self.assertNotIn('/Users/',document);self.assertNotIn('file://',document)
        bad=deepcopy(reports[0]);bad['raw_odds']=[{'price':2.0}]
        with self.assertRaises(ValueError):ui.render_html([bad])

    def test_script_serialization_placeholder_and_csp(self):
        reports=records();view=ui.view_data(reports);hostile='</script><img src=x onerror="globalThis.bad=1"> __SCRIPT__ & \u2028'
        view['runs'][0]['label']=hostile
        with patch.object(ui,'view_data',return_value=view):document=ui.render_html(reports)
        parsed=Tags();parsed.feed(document);self.assertEqual(len(parsed.scripts),2)
        embedded=json.loads(parsed.scripts[0]['text']);self.assertEqual(embedded['runs'][0]['label'],hostile)
        policy=next(attrs['content'] for tag,attrs in parsed.tags if tag=='meta' and attrs.get('http-equiv')=='Content-Security-Policy')
        import base64
        digest=base64.b64encode(hashlib.sha256(parsed.scripts[1]['text'].encode()).digest()).decode()
        self.assertIn('sha256-'+digest,policy);self.assertIn("connect-src 'none'",policy)
        self.assertTrue(all('src' not in script['attrs'] for script in parsed.scripts))
        self.assertFalse(any(any(k.startswith('on') for k in attrs) for tag,attrs in parsed.tags))

    def test_actual_js_controls_and_plaintext(self):
        view=ui.view_data(records())
        with tempfile.TemporaryDirectory() as directory:
            path=Path(directory)/'view.json';path.write_text(json.dumps(view))
            response=subprocess.run(['node',str(ui.ROOT/'tests/testing_zone_view_node.cjs'),str(path)],capture_output=True,text=True)
            self.assertEqual(response.returncode,0,response.stdout+response.stderr)
            self.assertIn('no network',response.stdout)

    def test_new_local_output_only_and_consumed_bytes_hash(self):
        report=json.loads((EXAMPLES/'fantasy-synthetic.json').read_bytes())
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);source=root/'saved.json';raw=json.dumps(report).encode();source.write_bytes(raw)
            original=ui.render_html
            def swap_after_read(reports):source.write_bytes(b'changed after consumed');return original(reports)
            with patch.object(ui,'render_html',side_effect=swap_after_read),patch.object(contract,'_evaluate_fixture',side_effect=AssertionError('Viewer started compute')):
                result=ui.generate([source],root/'report')
            receipt=json.loads((result.parent/'receipt.json').read_bytes())
            self.assertEqual(receipt['input_digests'],[hashlib.sha256(raw).hexdigest()]);self.assertFalse(receipt['compute_started'])
            with self.assertRaises(ValueError):ui.generate([EXAMPLES/'fantasy-synthetic.json'],result.parent)
            for surface in ('static','content','data','public','assets','resources','layouts','themes'):
                with self.subTest(non_git_surface=surface),self.assertRaises(ValueError):ui.generate([EXAMPLES/'fantasy-synthetic.json'],root/surface/'report')
                self.assertFalse((root/surface/'report').exists())
            repo=root/'repo';repo.mkdir();(repo/'.git').mkdir()
            for surface in ('static','content','data','public','internal','pipelines'):
                output=repo/surface/'report'
                with self.subTest(surface=surface),self.assertRaises(ValueError):ui.generate([EXAMPLES/'fantasy-synthetic.json'],output)
                self.assertFalse(output.exists())
            self.assertTrue(ui.generate([EXAMPLES/'fantasy-synthetic.json'],repo/'evaluation/report').exists())

    def test_bad_duplicate_or_nonfinite_input_fails_before_output(self):
        report=json.loads((EXAMPLES/'fantasy-synthetic.json').read_bytes())
        with self.assertRaises(ValueError):ui.view_data([report,report])
        for raw in (b'{"a":1,"a":2}',b'{"x":NaN}',b'x'*(128*1024+1)):
            with self.subTest(raw_length=len(raw)),self.assertRaises(ValueError):ui.parse_report(raw)
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);bad=root/'bad.json';bad.write_text('{"raw_odds":[] }')
            with self.assertRaises(ValueError):ui.generate([bad],root/'output')
            self.assertFalse((root/'output').exists())

    def test_native_control_labels_table_regions_and_mobile_type_sizes(self):
        source=(ui.ASSETS/'template.html').read_text();parser=Tags();parser.feed(source)
        attrs={attributes.get('id'):attributes for _,attributes in parser.tags if 'id' in attributes}
        for key in ('trackFilter','statusFilter','searchFilter','metricScope'):
            self.assertTrue(any(tag=='label' and a.get('for')==key for tag,a in parser.tags))
        self.assertEqual(attrs['runCount']['aria-live'],'polite');self.assertEqual(attrs['runTitle']['tabindex'],'-1')
        self.assertGreaterEqual(sum(a.get('role')=='region' and a.get('tabindex')=='0' for _,a in parser.tags),3)
        css=(ui.ASSETS/'view.css').read_text();self.assertIn('@media(max-width:650px)',css);self.assertIn('font-size:14px',css);self.assertIn('overflow-x:auto',css)
        js=(ui.ASSETS/'view.js').read_text();self.assertNotIn('.innerHTML',js);self.assertNotIn('fetch(',js)

if __name__=='__main__':unittest.main()
