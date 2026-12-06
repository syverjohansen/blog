"""Native AL namespace values are case-insensitive; identity checks remain strict."""
import hashlib
import json
from pathlib import Path
import tempfile
import unittest

try:
    from .alpine_identity_fixture import write_fixture
except ImportError:
    from alpine_identity_fixture import write_fixture
from pipelines.alpine_prediction_quality import validate_identity_report, IdentityQualityError


class NativeLinkCaseTests(unittest.TestCase):
    def test_sector_case_preserves_pool_and_invalid_native_links_still_fail(self):
        cases = [('AL', True), ('al', True), ('Al', True), ('aL', True), ('CC', False), ('', False),
                 ('AL&amp;sectorcode=CC', False), ('AL&amp;sectorcode=al', False)]
        for sector, valid in cases:
            with self.subTest(sector=sector), tempfile.TemporaryDirectory() as t:
                root = Path(t); path = write_fixture(root)
                source = root / 'reports/sources/L-999.html'
                source.write_text(source.read_text().replace('sectorcode=AL&amp;competitorid=', f'sectorcode={sector}&amp;competitorid='))
                self.rebind_source(path, source)
                if valid:
                    result = validate_identity_report(path, '2026-11-21')
                    self.assertEqual((5, 4, 1), tuple(result['events'][0][k] for k in ('official_athletes', 'modeled_athletes', 'unknown_omissions')))
                else:
                    with self.assertRaisesRegex(IdentityQualityError, 'native identity duplicate/invalid'):
                        validate_identity_report(path, '2026-11-21')

    def test_lowercase_does_not_mask_duplicate_wrong_host_or_conflicting_code(self):
        for mutation in ('duplicate', 'wrong-host', 'wrong-code', 'multiple-profile', 'repeated-profile'):
            with self.subTest(mutation=mutation), tempfile.TemporaryDirectory() as t:
                root = Path(t); path = write_fixture(root)
                source = root / 'reports/sources/L-999.html'
                text = source.read_text().replace('sectorcode=AL&amp;', 'sectorcode=al&amp;')
                if mutation == 'duplicate': text = text.replace('competitorid=102', 'competitorid=101')
                elif mutation == 'multiple-profile': text = text.replace('competitorid=101', 'competitorid=101&amp;competitorid=999')
                elif mutation == 'repeated-profile': text = text.replace('competitorid=101', 'competitorid=101&amp;competitorid=101')
                elif mutation == 'wrong-host': text = text.replace('www.fis-ski.com/DB/general/athlete', 'other.invalid/DB/general/athlete')
                else: text = text.replace('>1001</div>', '>9999</div>')
                source.write_text(text); self.rebind_source(path, source)
                with self.assertRaises(IdentityQualityError): validate_identity_report(path, '2026-11-21')

    def test_actual_consumer_preserves_blank_query_multiplicity(self):
        for suffix, valid in [('', True), ('&amp;sectorcode=', False), ('&amp;sectorcode', False),
                              ('&amp;competitorid=', False), ('&amp;competitorid', False)]:
            with self.subTest(suffix=suffix), tempfile.TemporaryDirectory() as t:
                root = Path(t); path = write_fixture(root)
                source = root / 'reports/sources/L-999.html'
                text = source.read_text().replace('sectorcode=AL&amp;', 'sectorcode=al&amp;')
                text = text.replace('competitorid=101"', f'competitorid=101{suffix}"')
                source.write_text(text); self.rebind_source(path, source)
                if valid:
                    quality = validate_identity_report(path, '2026-11-21')
                    self.assertEqual(4, quality['events'][0]['modeled_athletes'])
                else:
                    with self.assertRaisesRegex(IdentityQualityError, 'native identity duplicate/invalid'):
                        validate_identity_report(path, '2026-11-21')

    @staticmethod
    def rebind_source(path, source):
        """Keep trusted receipt hashes coherent so tests exercise the native-link guard."""
        import csv
        report = json.loads(path.read_text()); event = report['events'][0]
        event['source_sha256'] = hashlib.sha256(source.read_bytes()).hexdigest()
        event['source_bytes'] = source.stat().st_size
        path.write_text(json.dumps(report))
        replay_path = path.parent / 'replay.json'; replay = json.loads(replay_path.read_text())
        replay['prediction_identity_report_sha256'] = hashlib.sha256(path.read_bytes()).hexdigest()
        replay_path.write_text(json.dumps(replay))
        queue = path.parent / 'unresolved_identities.csv'
        with queue.open(newline='') as f: rows = list(csv.DictReader(f))
        for row in rows: row['source_sha256'] = event['source_sha256']
        with queue.open('w', newline='') as f:
            writer = csv.DictWriter(f, fieldnames=list(rows[0])); writer.writeheader(); writer.writerows(rows)
