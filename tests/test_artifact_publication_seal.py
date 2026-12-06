"""Original trusted boundary seals actual bytes, not publication-time substitutions."""
import hashlib,json,os,tempfile,unittest
from pathlib import Path
from unittest.mock import patch
from pipelines import artifact_publication_retry as m,model_run_evidence as producer
try:from .artifact_retry_fixture import receipt
except ImportError:from artifact_retry_fixture import receipt

class SealTests(unittest.TestCase):
    def test_original_boundary_and_mutation_controls(self):
        for mutation in (None,'output','fragment','schema','proof','index','source'):
            with self.subTest(mutation=mutation),tempfile.TemporaryDirectory() as t:
                root=Path(t)/'repo';root.mkdir();run='fixture';date='20261206'
                paths=[f'data/cross-country/drafts/race-picks/{date}/{g}_position_probabilities.json' for g in ('men','ladies')]+[f'race-picks/fragments/{date}/cross-country-individual.md',m.INDEX]+[f'static/data/models/run-evidence/{run}/{n}' for n in ('model-run-evidence.json','model_run_evidence.schema.json')]
                for p in (paths[0],paths[2],paths[-1]):
                    target=root/p;target.parent.mkdir(parents=True,exist_ok=True);target.write_text('{}' if p.endswith('.json') else 'fragment')
                receipt(root,paths,run)
                (root/paths[-1]).write_bytes(Path(producer.__file__).with_suffix('.schema.json').read_bytes())
                private=Path(t)/'original';private.mkdir();(private/'model-run-evidence.json').write_bytes((root/paths[-2]).read_bytes())
                entry=json.loads((root/m.INDEX).read_bytes())['entries'][0]
                report={'schema_version':'nordicnumbers.xc-daily-field-publication/v1','field_report_sha256':'a'*64,'source_bindings':[{'sha256':'a'*64}],'outputs':[{'file':Path(paths[0]).name,'sha256':hashlib.sha256((root/paths[0]).read_bytes()).hexdigest()}]}
                key={'output':0,'fragment':2,'schema':5,'proof':4,'index':3}.get(mutation)
                if key is not None:(root/paths[key]).write_text('{"tampered":true}')
                with patch.dict(os.environ,{'NORDIC_MODEL_EVIDENCE_ROOT':str(private)}),patch.object(producer,'validate_manifest',side_effect=lambda value,**kw:value) as validate,patch.object(producer,'index_item',return_value=entry):
                    call=lambda:m.seal(root,date,run,'d'*40 if mutation=='source' else 'b'*40,Path(t)/'sealed.json','c'*40,report,'fragment')
                    if mutation:
                        with self.assertRaises((ValueError,KeyError,TypeError)):call()
                    else:
                        digest=call();saved=Path(t)/'sealed.json';self.assertEqual(digest,hashlib.sha256(saved.read_bytes()).hexdigest());self.assertIsNone(json.loads(saved.read_bytes())['inventory'][paths[1]])
                        self.assertEqual(validate.call_args.kwargs,{'expected_run_id':run,'evidence_root':private})
