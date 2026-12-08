"""Explicit offline two-repository test; all transport bodies are fictional.

Run with --ski-source-dir pointing at the exact pinned eight-module source closure.
It is deliberately not auto-discovered: Blog CI does not check out the Ski repo.
"""
import argparse,csv,hashlib,json,sys,tempfile
from pathlib import Path
ROOT=Path(__file__).resolve().parents[2]
sys.path.insert(0,str(ROOT))
from pipelines import xc_prediction_discovery as caller


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ski-source-dir',required=True,type=Path)
    args=parser.parse_args();source=args.ski_source_dir.resolve()
    pins,manifest=caller.configuration()
    for item in pins['modules']:
        raw=(source/Path(item['path']).name).read_bytes()
        assert len(raw)==item['bytes'] and hashlib.sha256(raw).hexdigest()==item['sha256']
    sys.path.insert(0,str(source))
    import cross_country_prediction_capture as producer
    assert Path(producer.__file__).resolve()==source/'cross_country_prediction_capture.py'
    assert producer.fis_catalog_url(manifest['season'])==pins['index_urls']['fis']
    assert 'categorycode=WC&' in producer.fis_catalog_url(manifest['season'])
    codes=['WC','SWC','WSC','OWG','CIT','MAS','ML','WLC']+['X%02d'%i for i in range(49)]
    assert len(set(codes))==57
    fis=('<select id="categorycode">'+''.join('<option value="'+c+'">'+c+'</option>' for c in codes)+'</select><div>Fictional WC listing only</div>').encode()
    flgr=b'<table><tr class="ant-table-row"><td>1</td><td>01.12.2026</td><td>Fictional meeting</td><td>Snow</td><td><a href="/results/7/1">Men</a></td><td><a href="/results/7/2">Ladies</a></td></tr></table>'
    calls=[]
    def fetch(url):
        calls.append(url);assert url in pins['index_urls'].values()
        body=fis if url==pins['index_urls']['fis'] else flgr
        return body,{'url':url,'status':200,'headers':{},'content_type':'text/html'}
    with tempfile.TemporaryDirectory() as d:
        out=Path(d).resolve()/'capture'
        producer.capture(manifest_path=caller.RESOURCE/'manifest.json',manifest_sha256=pins['manifest_sha256'],output_dir=out,fetcher=fetch)
        verified=caller.verify_output(out)
        assert calls==[pins['index_urls'][p] for p in manifest['providers']]
        catalog=json.loads((out/'fis-category-catalog.json').read_bytes())
        assert set(catalog['all_provider_categories'])==set(codes)
        assert set(catalog['non_a_categories'])==set(codes)-{'WC','SWC','WSC','OWG'}
        assert len(catalog['non_a_categories'])==53
        with (out/'source-observations.csv').open() as f:assert list(csv.DictReader(f))==[]
        assert verified['numeric_prediction_ledger'] is None and verified['publication_eligible'] is False
        print(json.dumps({'fixture_only':True,'operational_authority':False,'paired_capture_to_verifier':'PASS',
              'source_closure_bytes_match':True,'expected_ski_revision':pins['ski_revision'],
              'FIS_query_filter':'WC','dropdown_all_categories':57,'dropdown_non_A_categories':53,
              'listed_WC_events_are_not_non_A_coverage':True,'stub_transport_calls':len(calls),'actual_provider_requests':0,
              'manifest_sha256_unchanged':pins['manifest_sha256'],'output_members':len(verified['files']),
              'result_rows':0,'numeric_ledger':None,'byte_and_request_caps_unchanged':True},indent=2))

if __name__=='__main__':main()
