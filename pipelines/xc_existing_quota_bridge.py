"""Bounded owned-process call to a fixed production declaration, not a new quota policy."""
import hashlib
import json
import os
from pathlib import Path
import subprocess
import tempfile

ROOT=Path(__file__).resolve().parents[1]
PRODUCTION=ROOT/'content/post/cross-country/drafts/weekly-picks-simulation.R'
ADAPTER=ROOT/'pipelines/xc_athlete_quota_adapter.R'


def normalize(groups, expected_source_sha256):
    raw=PRODUCTION.read_bytes()
    if hashlib.sha256(raw).hexdigest()!=expected_source_sha256:
        raise ValueError('fixed production quota source hash mismatch')
    if not isinstance(groups,list) or len(groups)>32:
        raise ValueError('bounded quota groups required')
    with tempfile.TemporaryDirectory(prefix='xc-athlete-quota-') as name:
        root=Path(name);source=root/'production.R';request=root/'request.json';output=root/'response.json'
        adapter=root/'quota_adapter.R';adapter_raw=ADAPTER.read_bytes();adapter.write_bytes(adapter_raw)
        source.write_bytes(raw)
        request.write_text(json.dumps({'operation':'existing_contract_quota/v1','groups':groups},allow_nan=False))
        if request.stat().st_size>128*1024:raise ValueError('quota request exceeds bound')
        environment={**os.environ,**{key:'1' for key in ('OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS')}}
        try:
            result=subprocess.run(['Rscript','--vanilla',str(adapter),str(request),str(source),str(output)],
                                  capture_output=True,text=True,timeout=15,env=environment)
        except subprocess.TimeoutExpired as exc:
            raise ValueError('production quota adapter deadline exceeded') from exc
        if result.returncode:raise ValueError('production quota adapter failed: '+result.stderr[-1000:])
        if hashlib.sha256(source.read_bytes()).hexdigest()!=expected_source_sha256:
            raise ValueError('owned source snapshot changed')
        value=json.loads(output.read_bytes())
        if value.get('top_level_executed') is not False or value.get('draws')!=0 or value.get('fits')!=0:
            raise ValueError('invalid quota bridge receipt')
        if adapter.read_bytes()!=adapter_raw:raise ValueError('owned quota adapter snapshot changed')
        value['adapter_sha256']=hashlib.sha256(adapter_raw).hexdigest()
        return value
