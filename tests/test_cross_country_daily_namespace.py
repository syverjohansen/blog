import hashlib,json,unittest
from pathlib import Path

from pipelines.cross_country_daily_field import _source_rows as parse, DailyFieldEvidenceError as error
FIXTURE=Path(__file__).parent/"fixtures/xc-startlist-52099"

class NamespaceControls(unittest.TestCase):
    def fixture(self):
        root=FIXTURE
        raw=root.with_suffix('.html').read_bytes()
        proof=json.loads(root.with_suffix('.json').read_text())
        self.assertEqual(hashlib.sha256(raw).hexdigest(),proof['projection_sha256'])
        return raw
    def test_retained_all82_physical_identity_rows(self):
        rows=parse(self.fixture())
        self.assertEqual(len(rows),82);self.assertEqual(len({r['fis_competitor_id'] for r in rows}),82)
        self.assertEqual(rows[0]['fis_competitor_id'],'184205');self.assertEqual(rows[0]['fis_code'],'3422819')
        self.assertEqual(rows[-1]['fis_competitor_id'],'215049')
        self.assertTrue(all(r['fis_name'] and r['fis_nation'] and r['fis_code'].isdigit() for r in rows))
    def test_exact_four_ASCII_namespace_cases_only(self):
        body=self.fixture();expected=parse(body)
        for value in (b'CC',b'Cc',b'cC',b'cc'):
            with self.subTest(value=value):self.assertEqual(parse(body.replace(b'sectorcode=cc',b'sectorcode='+value)),expected)
    def test_foreign_missing_empty_repeated_mixed_and_nonASCII_namespace_reject(self):
        body=self.fixture()
        for value in (b'AL',b'',b'CC&amp;sectorcode=CC',b'CC&amp;sectorcode=AL',b'%20CC',b'%EF%BC%A3%EF%BC%A3'):
            with self.subTest(value=value),self.assertRaises(error):parse(body.replace(b'sectorcode=cc',b'sectorcode='+value,1))
        with self.assertRaises(error):parse(body.replace(b'sectorcode=cc',b'badsector=cc',1))
    def test_duplicate_even_in_extra_status_group_and_conflicting_fields_reject(self):
        body=self.fixture();start=body.index(b'<a class="table-row"');end=body.index(b'</a>',start)+4;first=body[start:end]
        for row in (first,first.replace(b'3422819',b'9999999'),first.replace(b'KLAEBO',b'OTHER'),first.replace(b'>NOR<',b'>SWE<')):
            extra=b'<div class="result-group"><h3>Other status</h3><div class="tbody">'+row+b'</div></div>'
            with self.subTest(row=row[:80]),self.assertRaises(error):parse(body.replace(b'</body>',extra+b'</body>'))
