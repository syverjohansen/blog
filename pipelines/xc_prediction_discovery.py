"""Guard the one fixed, manual XC B-source index discovery. No rating consumer."""
from __future__ import annotations
import argparse
import csv
from datetime import datetime
import hashlib
import json
from pathlib import Path
import subprocess
import sys
from importlib.metadata import PackageNotFoundError, version

RESOURCE=Path(__file__).with_name('resources')/'xc-b-tier-discovery'
FIELDS=('provider','source_event_id','source_athlete_id','source_competitor_id','source_code',
        'source_name','source_nation','sex','date','place','category','source_url','source_sha256','canonical_athlete_id')


def require(value,message):
    if not value:raise ValueError(message)


def sha(raw):return hashlib.sha256(raw).hexdigest()


def configuration():
    pins=json.loads((RESOURCE/'source.json').read_text())
    raw=(RESOURCE/'manifest.json').read_bytes()
    require(sha(raw)==pins['manifest_sha256'],'fixed discovery manifest changed')
    manifest=json.loads(raw)
    require(manifest['races']==[] and manifest['providers']==['fis','flgr'] and
            manifest['bounds']=={'max_requests':2,'max_response_bytes':2000000,'max_total_bytes':4000000,'timeout_seconds':30},
            'only the fixed two-index discovery is supported')
    return pins,manifest


def verify_source(ski_root):
    pins,_=configuration();ski_root=Path(ski_root).resolve()
    actual=subprocess.check_output(['git','-C',str(ski_root),'rev-parse','HEAD'],text=True).strip()
    require(actual==pins['ski_revision'],'Ski checkout revision differs')
    for row in pins['modules']:
        raw=(ski_root/row['path']).read_bytes()
        require(len(raw)==row['bytes'] and sha(raw)==row['sha256'],'capture dependency bytes differ')
    return {'ski_revision':actual,'modules':pins['modules']}


def verify_output(output):
    pins,manifest=configuration();output=Path(output)
    require(output.is_dir() and not output.is_symlink(),'missing discovery output')
    report=json.loads((output/'report.json').read_text())
    require(not report.get('fixture_only',False),'fictional report is not hosted capture proof')
    require(report['schema_version']==manifest['schema_version'] and
            report['status']=='captured_evidence_not_numeric_ledger' and report['capture_mode']=='discovery_only',
            'capture did not complete fixed discovery')
    for key in ('as_of','from_date','season'):
        require(report[key]==manifest[key],'capture date/season scope differs')
    require(report['manifest_sha256']==pins['manifest_sha256'],'producer manifest binding differs')
    require(report['numeric_prediction_ledger'] is None and report['races']==[] and type(report['source_rows']) is int and report['source_rows']==0,
            'discovery cannot contain results or numeric predictions')
    for key in ('canonical_mapping_applied','accepted_history_modified','publication_eligible',
                'legacy_fuzzy_mapper_invoked','legacy_flgr_K1_replay_invoked'):
        require(report[key] is False,'unexpected capture side effect')
    require(report['reviewed_crosswalk_required_for_FLGR_FIS_link'] is True and
            report['prediction_only_source'] is True and type(report['retry_count']) is int and report['retry_count']==0,'capture boundary differs')
    require(type(report['pages']) is list and len(report['pages'])==2 and len(report['attempts'])==2,'two index receipts required')
    expected_files={'report.json','fis-category-catalog.json','flgr-discovered-races.json','source-observations.csv'}
    seen=set();total=0
    for page,attempt in zip(report['pages'],report['attempts']):
        provider=page['provider'];require(provider not in seen and provider in pins['index_urls'],'duplicate/unsupported provider')
        seen.add(provider);url=pins['index_urls'][provider]
        require(page['url']==attempt['url']==url and attempt['provider']==provider,'index URL/provider differs')
        response=page['response'];require(response['url']==url and response['status']==200,'HTTP provenance differs')
        require(response.get('content_type')=='text/html','index must be HTML')
        require('transport' not in response,'fixture transport is not capture evidence')
        for timestamp in (page['retrieved_at'],attempt['started_at']):
            parsed=datetime.fromisoformat(timestamp)
            require(parsed.tzinfo is not None and parsed.utcoffset().total_seconds()==0,'UTC retrieval timestamp required')
        filename='raw-'+sha(url.encode())+'.html';require(page['file']==filename,'raw receipt path differs')
        raw_path=output/filename;require(not raw_path.is_symlink(),'raw source cannot be symlink')
        raw=raw_path.read_bytes();require(type(page['bytes']) is int and 0<len(raw)<=2000000 and len(raw)==page['bytes'] and sha(raw)==page['sha256'],'raw source hash/size differs')
        total+=len(raw);expected_files.add(filename)
    require(seen=={'fis','flgr'} and total<=4000000 and total==report['bytes_consumed'],'capture request/byte totals differ')
    raw=(output/'source-observations.csv').read_bytes()
    require(sha(raw)==report['source_observations_sha256'],'source observation hash differs')
    with (output/'source-observations.csv').open(newline='') as handle:
        reader=csv.DictReader(handle);require(tuple(reader.fieldnames or ())==FIELDS and list(reader)==[],'discovery must retain a header-only observations file')
    actual={p.name for p in output.iterdir()}
    require(actual==expected_files and all(p.is_file() and not p.is_symlink() for p in output.iterdir()),'unexpected discovery output member')
    inventory=[]
    for path in sorted(output.iterdir()):
        require(path.stat().st_size<=4000000,'derived output exceeds bound')
        inventory.append({'file':path.name,'bytes':path.stat().st_size,'sha256':sha(path.read_bytes())})
    require(sum(x['bytes'] for x in inventory)<=8000000,'complete evidence output exceeds bound')
    return {'status':'two_index_discovery_complete_candidate_evidence_only','manifest_sha256':pins['manifest_sha256'],
            'ski_revision':pins['ski_revision'],'files':inventory,'numeric_prediction_ledger':None,
            'rating_replay_executed':False,'mapping_applied':False,'accepted_history_modified':False,
            'publication_eligible':False,'audience':'GitHub artifact on public Blog repository; no private retention claim'}


def main(argv=None):
    parser=argparse.ArgumentParser(description=__doc__);parser.add_argument('mode',choices=('source','verify'))
    parser.add_argument('--ski-root',type=Path);parser.add_argument('--capture-root',type=Path);parser.add_argument('--receipt',type=Path)
    args=parser.parse_args(argv)
    try:
        if args.mode=='source':
            require(sys.version_info[:2]==(3,12) and version('beautifulsoup4')=='4.14.2','capture interpreter/parser differs')
            result=verify_source(args.ski_root)
            result['runtime']={'python':sys.version.split()[0],'beautifulsoup4':version('beautifulsoup4')}
        else:result=verify_output(args.capture_root)
        if args.receipt:
            with args.receipt.open('x') as handle:json.dump(result,handle,indent=2);handle.write('\n')
    except (ValueError,OSError,TypeError,KeyError,PackageNotFoundError,subprocess.CalledProcessError):
        print('XC bounded discovery validation failed; retained evidence requires review.')
        return 1
    print('XC discovery source verified.' if args.mode=='source' else 'Two-index evidence verified; no numeric ratings or production activation.')
    return 0


if __name__=='__main__':raise SystemExit(main())
