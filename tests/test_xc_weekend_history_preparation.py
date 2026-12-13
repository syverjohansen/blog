"""Tiny runtime-prefix tests: no real histories, network or model calls."""
import csv
import importlib.util
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import textwrap
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location('daily_history_under_test', ROOT/'pipelines/cross_country_individual_publication.py')
h = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = h
spec.loader.exec_module(h)

class PrefixTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.data = self.root/'external/ski/elo/python/ski/polars/excel365'
        self.data.mkdir(parents=True)
        self.receipt = self.root/'run/history-preparation.json'
        (self.data/'elevation.csv').write_text('City,Elevation\n Mixed CASE ,300\n')
        (self.data/'races.csv').write_text('WEEKEND SCHEDULE MUST STAY BYTE IDENTICAL\n')
        for gender in ('men','ladies'):
            (self.data/f'{gender}_chrono.csv').write_text('Date,City,ID\n2026-11-27,MiXeD Case,1\n2026-12-03 00:00:00,Unknown Literal,2\n2026-12-04,Future,3\n2026-12-05,Future,4\n')
            (self.data/f'{gender}_chrono_elevation.csv').write_text('OLD STALE DATA\n')
        self.cutoff = h.date(2026,12,4)
    def prepare(self):
        return h.prepare_elevation_histories(self.data,self.cutoff,self.receipt)
    def test_refresh_both_prefix_preserves_primary_schedule_and_city(self):
        originals={p.name:p.read_bytes() for p in self.data.glob('*.csv') if 'elevation' not in p.name}
        r=self.prepare()
        for gender in ('men','ladies'):
            with (self.data/f'{gender}_chrono_elevation.csv').open() as f:rows=list(csv.DictReader(f))
            self.assertEqual([(x['ID'],x['City'],x['Elevation']) for x in rows],[('1','MiXeD Case','300'),('2','Unknown Literal','0')])
            self.assertEqual(r['histories'][gender]['latest_date'],'2026-12-03')
            self.assertEqual(r['histories'][gender]['excluded_target_or_future_rows'],2)
            self.assertEqual(r['histories'][gender]['runtime_sha256'],h._history_sha256(self.data/f'{gender}_chrono_elevation.csv'))
        for name,b in originals.items():self.assertEqual((self.data/name).read_bytes(),b)
        h.verify_elevation_histories(self.data,self.receipt,self.cutoff)
    def test_older_replay_and_malformed_future_date_fail_closed(self):
        self.cutoff=h.date(2026,12,3)
        r=self.prepare()
        self.assertEqual(r['histories']['men']['retained_rows'],1)
        for bad in ('2026-12-99','12/05/2026','2026-12-05garbage',''):
            (self.data/'men_chrono.csv').write_text('Date,City,ID\n2026-11-27,A,1\n'+bad+',B,2\n')
            with self.assertRaises(h.IndividualPublicationError):self.prepare()
            self.assertFalse(self.receipt.exists())
        (self.data/'men_chrono.csv').write_text('Date,City,ID\n2026-12-05,A,1\n')
        with self.assertRaises(h.IndividualPublicationError):self.prepare()
    def test_changed_output_or_wrong_cutoff_rejects(self):
        self.prepare()
        with self.assertRaises(h.IndividualPublicationError):h.verify_elevation_histories(self.data,self.receipt,h.date(2026,12,5))
        with (self.data/'ladies_chrono_elevation.csv').open('a') as f:f.write('2026-12-04,A,99,1\n')
        with self.assertRaises(h.IndividualPublicationError):h.verify_elevation_histories(self.data,self.receipt,self.cutoff)
    def test_existing_daily_materializer_default_remains_unfiltered(self):
        h._materialize_elevation_history(self.data/'men_chrono.csv',self.data/'elevation.csv',self.data/'daily.csv')
        with (self.data/'daily.csv').open() as f:rows=list(csv.DictReader(f))
        self.assertEqual(len(rows),4)
        self.assertEqual(rows[-1]['Date'],'2026-12-05')
    def test_actual_workflow_prepares_before_all_consumers_and_checks_hashes(self):
        w=(ROOT/'.github/workflows/cross-country-weekend-shadow.yml').read_text()
        for filename in ('men_chrono.csv','ladies_chrono.csv','elevation.csv'):
            self.assertIn('/elo/python/ski/polars/excel365/'+filename,w)
        order=[w.index(x) for x in ('- name: Prepare immutable shadow parameters','- name: Prepare strict-prior runtime histories','- name: Acquire and validate fresh participation','- name: Build isolated weekend input bundle','- name: Materialize validated model runtime','- name: Deliver one normal model with independent product readiness')]
        self.assertEqual(order,sorted(order))
        self.assertNotIn('prepare_runtime(',w)
        scripts=[]
        for match in re.finditer(r"          python3 - <<'PY'\n(.*?)\n          PY",w,re.S):
            body=textwrap.dedent(match.group(1))
            if 'elevation_histories(' in body:scripts.append(body)
        self.assertEqual(len(scripts),3)
        # The fourth verification moved into the actual entrypoint; it remains
        # before the only model call, with an additional post-model check.
        import ast
        delivery=(ROOT/'pipelines/cross_country_weekend_delivery.py').read_text()
        node=next(n for n in ast.parse(delivery).body if isinstance(n,ast.FunctionDef) and n.name=='run')
        body=ast.get_source_segment(delivery,node)
        self.assertLess(body.index('verify_elevation_histories('),body.index('model_once(args'))
        self.assertGreater(body.rindex('verify_elevation_histories('),body.index('model_once(args'))
        env=dict(os.environ,PYTHONPATH=str(ROOT),LOGICAL_DATE='2026-12-04',SHADOW_ROOT=str(self.receipt.parent))
        for script in scripts:
            subprocess.run([sys.executable,'-B','-c',script],cwd=self.root,env=env,check=True,capture_output=True,text=True)
        h.verify_elevation_histories(self.data,self.receipt,self.cutoff)
        self.assertEqual(json.loads(self.receipt.read_text())['cutoff_exclusive'],'2026-12-04')

if __name__=='__main__':unittest.main()
