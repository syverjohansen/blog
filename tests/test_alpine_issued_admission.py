"""Real issued metadata admission; no runtime/approval registry mocking."""
import json,subprocess,tempfile,unittest
from pathlib import Path
from pipelines import alpine_legacy_snapshot as m
from pipelines import alpine_qualified_selection as s
from pipelines.alpine_site_data import write_site_data,SiteDataError

PIN='490c4a0f9483a0c42a7ed26ac061efdc9b6a1bb4f1f855115b7b8d1db35b56e0'
class IssuedAdmissionTests(unittest.TestCase):
    def test_actual_source_admits_only_exact_issued_receipt_bytes(self):
        raw=Path(__file__).with_name('fixtures').joinpath('alpine-issued-selection.json').read_bytes()
        self.assertEqual(m.ACTIVE_SELECTION_SHA256,PIN);self.assertEqual(s.APPROVED_SELECTION_SHA256,frozenset({PIN}))
        self.assertEqual(m.receipt(raw,PIN)['as_of'],'2026-11-29')
        for changed in (raw+b' ',raw.replace(b'2026-11-29',b'2026-11-30'),raw.replace(b'61ca8836',b'71ca8836')):
            with self.assertRaises(ValueError):m.receipt(changed,PIN)
        self.assertEqual(m.d.REGISTERED_ENGINES,{})

    def test_actual_admission_never_silently_exports_without_transport(self):
        with tempfile.TemporaryDirectory() as directory:
            output=Path(directory)/'must-not-exist'
            with self.assertRaisesRegex(SiteDataError,'silently revert'):
                write_site_data(men_history=Path('/not-read'),ladies_history=Path('/not-read'),season=2027,output_root=output)
            self.assertFalse(output.exists())

    def test_changed_payload_cannot_bypass_actual_admission_even_git_bound(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);folder=root/m.ROOT;folder.mkdir(parents=True)
            raw=Path(__file__).with_name('fixtures').joinpath('alpine-issued-selection.json').read_bytes();r=json.loads(raw)
            (folder/'selection.json').write_bytes(raw);(folder/'projection.json').write_bytes(b'{}')
            (folder/'manifest.json').write_text(json.dumps({'schema_version':m.TRANSPORT,'projection_sha256':r['projection_sha256'],'selection_sha256':PIN}))
            def git(*args):return subprocess.check_output(['git','-C',str(root),*args],stderr=subprocess.DEVNULL).decode().strip()
            git('init','-q');git('config','user.name','Fixture');git('config','user.email','fixture@example.invalid');git('add','.');git('commit','-qm','invalid fixture payload');sha=git('rev-parse','HEAD')
            with self.assertRaisesRegex(ValueError,'projection bytes differ'):m.load_tracked(root,sha)
