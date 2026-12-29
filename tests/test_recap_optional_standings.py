"""Real optional-standings -> weekly R Elo -> XLSX -> post/seal boundary.

Only HTTP and hosted GitHub/deployment are external fixtures. No real data/fits.
The Elo-only branch performs no fit/simulation: it executes the existing Elo writer.
"""
import base64
import csv
from datetime import date
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from pipelines import weekly_recap_standings as standings
from pipelines import weekly_recap_publication as publication
from pipelines import weekly_recap_inputs as material
from pipelines import weekly_recap_readiness as readiness

ROOT=Path(__file__).resolve().parents[1]
SKI=ROOT/'tests/fixtures/recap_standings/ski'
DAY=date(2026,12,28)
CAPTURE='2026-12-29T14:00:00+00:00'


def html(name, number):
    return f'<a class="table-row" href="?competitorid={number}"><span class="justify-left bold align-xs-top">{name}</span><span class="country__name-short">AUT</span><span class="justify-right bold">1</span><span class="justify-right bold">100</span></a>'


class HTTP:
    def __init__(self, men='PIZIO Alessandro', error=None, ladies='Lady Fixture 0', empty=False, malformed=False):
        self.men=men;self.error=error;self.urls=[];self.ladies=ladies;self.empty=empty;self.malformed=malformed
    def get(self,url,**kwargs):
        self.urls.append(url)
        if self.error:
            raise self.error
        class Response:
            def raise_for_status(self): pass
        response=Response()
        response.text='' if self.empty else (html(self.ladies,1000) if 'gendercode=W' in url else html(self.men,2000))
        if self.malformed:
            response.text += '<a class="table-row" href="?competitorid=999"><span class="justify-left bold align-xs-top">Malformed Actor</span></a>'
        return response


def write_csv(path, rows, fields=None):
    path.parent.mkdir(parents=True,exist_ok=True)
    with path.open('w',newline='') as handle:
        writer=csv.DictWriter(handle,fields or list(rows[0]));writer.writeheader();writer.writerows(rows)


class OptionalStandings(unittest.TestCase):
    def setUp(self):
        parent=os.environ.get('D_STANDINGS_E2E_DIR')
        if parent:
            self.root=Path(parent)/self._testMethodName;self.root.mkdir(parents=True)
        else:
            self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup);self.root=Path(self.tmp.name)
        self.source=self.root/'source';self.prepared=self.root/'prepared';self.report=self.root/'input-report.json'
        flat=self.source/'alpine/polars/excel365'
        for gender in standings.GENDERS:
            rows=[]
            count=26 if gender=='ladies' else 2
            for i in range(count):
                for day,elo in [('2026-12-10',1400),('2026-12-20',1410),('2026-12-22',1420),('2026-12-29',9999)]:
                    if gender=='men' and day=='2026-12-22':continue
                    row=dict(Date=day,Event='World Cup',ID=str(i+1),Place='1',Season='2027',Skier=f'Lady Fixture {i}' if gender=='ladies' else f'Man Fixture {i}',Nation='AUT')
                    row.update({k:str(elo) for k in publication.ALPINE_RATINGS});rows.append(row)
            write_csv(flat/f'{gender}_chrono.csv',rows)
        write_csv(flat/'races.csv',[{'Date':'12/22/2026','Sex':'L'}])
        write_csv(flat/'fis_identity_aliases.csv',[],['sex','fis_competitor_id','fis_name','canonical_id','canonical_name'])
        publication.prepare_recap_histories(self.source,DAY,('alpine',),self.report,self.prepared)
        self.data=self.prepared/'alpine';self.output=self.root/'json';self.xlsx=self.root/'xlsx'
        self.env=dict(os.environ,NORDIC_ALPINE_FEATURE_MODE='legacy-classified',NORDIC_LOGICAL_DATE=str(DAY),NORDIC_BLOG_ROOT=str(ROOT),NORDIC_RECAP_DATA_ROOT=str(self.data),NORDIC_RECAP_OUTPUT_ROOT=str(self.xlsx),NORDIC_PYTHON=sys.executable)
        self.kwargs=dict(blog_root=ROOT,ski_root=SKI,prepared_root=self.prepared,logical_date=DAY,sports=('alpine',))
        self.producer={'mode':'generation','repo':'fixture/offline','run_id':'1'}

    def refresh(self,http=None):
        return standings.refresh(SKI,self.data,DAY,session=http or HTTP(),captured_at=CAPTURE)

    def tables(self):
        return {p.name:p.read_bytes() for p in (self.output/'alpine').glob('*.json')}

    @unittest.skipUnless(os.environ.get("NORDIC_RECAP_R_E2E") == "1", "dedicated real-R E2E job")
    def test_real_http_identity_R_writer_conversion_post_seal_repeat(self):
        provenance=json.loads((SKI.parent/'PROVENANCE.json').read_text())
        for name,sha in provenance['files'].items():
            self.assertEqual(hashlib.sha256((SKI/name).read_bytes()).hexdigest(),sha)
        http=HTTP();receipt=self.refresh(http)
        self.assertEqual(len(http.urls),2)
        self.assertEqual(receipt['mode'],'elo-only')
        self.assertEqual(receipt['genders']['men']['status'],'identity_pending')
        self.assertEqual(receipt['genders']['ladies']['status'],'available')
        self.assertIn('PIZIO Alessandro',(self.data/'men_standings-source.json').read_text())
        self.assertFalse((self.data/'men_standings.csv').exists())
        inputs=json.loads(self.report.read_text())
        self.assertEqual(inputs['weekly_coverage']['alpine']['accepted_rows'],26)
        self.assertNotIn('9999',(self.data/'ladies_chrono.csv').read_text())
        material.record_inputs(input_report=self.report,producer=self.producer,**self.kwargs)
        # Plant old aux outputs: production must remove them, never relabel them.
        for gender in standings.GENDERS:
            for kind in ('standings_predictions','magic_numbers'):
                p=self.xlsx/'20261228'/f'{gender}_{kind}.xlsx';p.parent.mkdir(parents=True,exist_ok=True);p.write_bytes(b'STALE')
                p=self.output/'alpine'/f'{gender}_{kind}.json';p.parent.mkdir(parents=True,exist_ok=True);p.write_text('STALE')
        for repeat in range(2):
            subprocess.run(['Rscript',str(ROOT/'content/post/alpine/drafts/race-recap2.R')],env=self.env,check=True)
            standings.convert(self.data,self.xlsx,self.output/'alpine',DAY,ROOT)
            text=publication.render_post(DAY,('alpine',),self.output)
            publication.write_post(self.root/'post.md',text)
            if repeat==0:
                first=self.tables();first_post=text
            else:
                self.assertEqual(first,self.tables());self.assertEqual(first_post,text)
        inventory=publication.validate_sport_artifacts(self.output,'alpine')
        self.assertEqual({p.name for p in inventory},{'men_elo_change.json','ladies_elo_change.json',standings.RECEIPT})
        self.assertEqual(len(json.loads((self.output/'alpine/ladies_elo_change.json').read_text())['rows']),26)
        self.assertEqual(json.loads((self.output/'alpine/men_elo_change.json').read_text())['rows'],[])
        self.assertIn('identity pending',text);self.assertIn('provider standings as-of unknown',text)
        self.assertNotIn('standings_predictions"',text);self.assertIn('ladies_elo_change"',text)
        saved=material.seal_inputs(input_report=self.report,data_root=self.output,producer=self.producer,**self.kwargs)
        hashes=saved['model_inputs']['seal']['artifact_sha256']
        self.assertEqual(set(hashes),standings.expected_artifacts(('alpine',),receipt))
        stamp=base64.b64encode(json.dumps(hashes).encode()).decode()
        stamped='---\nrecap_input_key: '+('a'*64)+'\nrecap_snapshot_key: '+('b'*64)+'\nrecap_output_seal: '+stamp+'\n'+text[4:]
        published=self.root/'publication'
        published.mkdir()
        for gender in standings.GENDERS:
            for kind in ('standings_predictions','magic_numbers'):
                (published/f'{gender}_{kind}.json').write_text('STALE')
        standings.publish_outputs(self.output/'alpine',published,DAY)
        before={p.name:p.read_bytes() for p in published.iterdir()}
        standings.publish_outputs(self.output/'alpine',published,DAY)
        self.assertEqual(before,{p.name:p.read_bytes() for p in published.iterdir()})
        self.assertEqual(set(before),{Path(n).name for n in hashes})
        class Published:
            def content(inner,repo,path,revision,**kwargs):
                if path.endswith('.md'):return stamped.encode()
                return (published/Path(path).name).read_bytes()
        self.assertTrue(readiness.published(Published(),'f'*40,DAY,input_key='a'*64))
        (self.output/'alpine/men_standings_predictions.json').write_text('{}')
        with self.assertRaises(publication.WeeklyRecapError):publication.validate_sport_artifacts(self.output,'alpine')
        (self.output/'alpine/men_standings_predictions.json').unlink()
        corrupted=json.loads((self.output/'alpine'/standings.RECEIPT).read_text());corrupted['mode']='full'
        (self.output/'alpine'/standings.RECEIPT).write_text(json.dumps(corrupted))
        with self.assertRaises(ValueError):publication.validate_sport_artifacts(self.output,'alpine')

    def test_full_mode_and_legacy_six_artifact_contract(self):
        receipt=self.refresh(HTTP(men='Man Fixture 0'))
        self.assertEqual(receipt['mode'],'full')
        for gender in standings.GENDERS:
            self.assertTrue((self.data/f'{gender}_standings.csv').is_file())
        self.assertEqual(standings.artifact_types(self.data),standings.TYPES)
        from tests.test_weekly_recap_publication import _write_artifacts
        _write_artifacts(self.output,'alpine')
        legacy=publication.render_post(DAY,('alpine',),self.output)
        self.assertEqual(len(publication.validate_sport_artifacts(self.output,'alpine')),6)
        shutil.copyfile(self.data/standings.RECEIPT,self.output/'alpine'/standings.RECEIPT)
        self.assertEqual(publication.render_post(DAY,('alpine',),self.output),legacy)
        self.assertEqual(len(publication.validate_sport_artifacts(self.output,'alpine')),7)

    def test_transport_unknown_empty_and_required_history_errors_stop(self):
        for error in (RuntimeError('transport failure'),ValueError('unexpected error')):
            with self.subTest(error=str(error)):
                with self.assertRaises(type(error)):self.refresh(HTTP(error=error))
                self.assertFalse((self.data/standings.RECEIPT).exists())
        with self.assertRaisesRegex(RuntimeError,'no men standings rows'):
            self.refresh(HTTP(empty=True))
        with self.assertRaisesRegex(ValueError,'malformed standings source rows'):
            self.refresh(HTTP(men='Man Fixture 0',malformed=True))
        self.assertFalse((self.data/standings.RECEIPT).exists())
        both=self.refresh(HTTP(ladies='Unknown Lady'))
        self.assertEqual(both['mode'],'elo-only')
        self.assertTrue(all(x['status']=='identity_pending' for x in both['genders'].values()))
        (self.data/'men_chrono.csv').write_text('ID,Skier\n1,Missing required schema\n')
        with self.assertRaisesRegex(RuntimeError,'history is missing columns'):self.refresh()
        self.assertFalse((self.data/standings.RECEIPT).exists())

    def test_receipt_unknown_partial_types_and_mode_mismatch_stop(self):
        value=self.refresh()
        import copy
        for change in ('unknown','partial','type','mismatch'):
            bad=copy.deepcopy(value)
            if change=='unknown':bad['schema']='unknown/v1'
            if change=='partial':del bad['genders']['ladies']
            if change=='type':bad['genders']['men']['row_count']=True
            if change=='mismatch':bad['genders']['men']['status']='available'
            with self.subTest(change=change),self.assertRaises(ValueError):standings.validate_availability(bad)

if __name__=='__main__':unittest.main()
