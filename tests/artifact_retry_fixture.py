"""Trusted validation-receipt fixture; no model execution."""
import hashlib,json
from pathlib import Path

def receipt(root,paths,run_id):
    manifest=next(p for p in paths if p.endswith('/model-run-evidence.json'))
    value={'schema_id':'nordicnumbers.model-run-evidence/v1','model_id':'xc-individual','run_id':run_id,'invocation':{'logical_date':'2026-12-06','ski_revision':'b'*40,'blog_revision':'c'*40}}
    (root/manifest).parent.mkdir(parents=True,exist_ok=True);(root/manifest).write_text(json.dumps(value))
    index='static/data/models/run-evidence/index.json';(root/index).write_text(json.dumps({'schema_id':'nordicnumbers.model-run-evidence-index/v1','entries':[{'run_id':run_id,'manifest_sha256':hashlib.sha256((root/manifest).read_bytes()).hexdigest()}]}))
    data={'schema_id':'nordicnumbers.validated-xc-artifacts/v1','run_id':run_id,'logical_date':'2026-12-06','ski_revision':'b'*40,'blog_revision':'c'*40,'publication_report':{'schema_version':'nordicnumbers.xc-daily-field-publication/v1','field_report_sha256':'a'*64,'source_bindings':[{'sha256':'a'*64}],'outputs':[]},'inventory':{p:hashlib.sha256((root/p).read_bytes()).hexdigest() if (root/p).exists() else None for p in paths}}
    target=root.parent/'trusted-receipt.json';target.write_text(json.dumps(data));return target,hashlib.sha256(target.read_bytes()).hexdigest()
