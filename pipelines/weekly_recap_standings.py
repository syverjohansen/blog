"""Alpine recap-only optional standings boundary; forecasts keep strict inputs."""
from __future__ import annotations
import argparse
from datetime import date, datetime, timezone
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import sys
import shutil
import subprocess

SCHEMA = 'nordicnumbers.recap-optional-standings/v1'
RECEIPT = 'standings-availability.json'
GENDERS = ('men', 'ladies')
TYPES = ('elo_change', 'standings_predictions', 'magic_numbers')


def read_availability(root):
    path = Path(root) / RECEIPT
    if not path.exists():
        return None  # Existing complete six-artifact contract.
    return validate_availability(json.loads(path.read_text()))


def validate_availability(value):
    if (type(value) is not dict or set(value) != {'schema','mode','logical_date','genders'}
            or value['schema'] != SCHEMA or value['mode'] not in ('full','elo-only')
            or type(value['genders']) is not dict or set(value['genders']) != set(GENDERS)):
        raise ValueError('invalid optional standings receipt')
    if str(date.fromisoformat(value['logical_date'])) != value['logical_date']:
        raise ValueError('noncanonical logical date')
    for gender, item in value['genders'].items():
        if (type(item) is not dict or set(item) != {'status','reason','source_url','captured_at','provider_as_of','rows_sha256','row_count'}
                or item['status'] not in ('available','identity_pending')
                or item['reason'] != (None if item['status']=='available' else 'standings_identity_unresolved')
                or item['provider_as_of'] is not None
                or type(item['row_count']) is not int or item['row_count'] < 1
                or not isinstance(item['rows_sha256'],str) or not re.fullmatch('[a-f0-9]{64}',item['rows_sha256'])
                or not isinstance(item['source_url'],str) or not item['source_url'].startswith('https://www.fis-ski.com/DB/alpine-skiing/cup-standings.html?')):
            raise ValueError('invalid per-sex standings coverage')
        captured=datetime.fromisoformat(item['captured_at'])
        if captured.tzinfo is None:
            raise ValueError('standings capture timezone required')
    pending=any(x['status']=='identity_pending' for x in value['genders'].values())
    if (value['mode']=='elo-only') != pending:
        raise ValueError('standings mode and coverage differ')
    return value


def expected_artifacts(sports, availability=None):
    if not set(sports) <= {'alpine','cross-country','biathlon','skijump'}:
        raise ValueError('unsupported sealed sport')
    if availability is not None:
        validate_availability(availability)
        if 'alpine' not in sports:
            raise ValueError('standings receipt outside Alpine scope')
    expected=set()
    for sport in sports:
        kinds=('elo_change',) if sport=='alpine' and availability and availability['mode']=='elo-only' else TYPES
        expected.update(f'{sport}/{gender}_{kind}.json' for gender in GENDERS for kind in kinds)
    if availability:
        expected.add('alpine/'+RECEIPT)
    return expected


def artifact_types(root):
    receipt=read_availability(root)
    return ('elo_change',) if receipt and receipt['mode']=='elo-only' else TYPES


def refresh(ski_root, output_root, logical_date, *, session=None, captured_at=None):
    """Reuse accepted scraper/identity laws; only exact identity failures degrade."""
    ski_root=Path(ski_root); output_root=Path(output_root)
    sys.path.insert(0,str(ski_root))
    spec=importlib.util.spec_from_file_location('recap_alpine_standings',ski_root/'alpine/polars/standings_scrape.py')
    scraper=importlib.util.module_from_spec(spec); spec.loader.exec_module(scraper)
    from standings_contract import StandingsContractError
    output_root.mkdir(parents=True,exist_ok=True)
    # An interrupted refresh must never leave an old successful mode authoritative.
    (output_root/RECEIPT).unlink(missing_ok=True)
    genders={}; canonical={}
    for gender in GENDERS:
        url=scraper.standings_url(scraper.season_for_date(logical_date),gender)
        # The accepted parser skips malformed DOM rows. Observe the same HTTP
        # response and require every candidate row to survive before full coverage.
        class ObservedHTTP:
            def __init__(self):
                import requests
                self.client=session if session is not None else requests.Session()
                self.body=None
            def get(self, requested, **kwargs):
                response=self.client.get(requested,**kwargs)
                self.body=response.text
                return response
        observed=ObservedHTTP()
        rows=scraper.scrape(url,session=observed)
        from bs4 import BeautifulSoup
        candidate_rows=BeautifulSoup(observed.body,'html.parser').select('a.table-row')
        if len(candidate_rows) != len(rows):
            raise ValueError('malformed standings source rows were skipped by accepted parser')
        scraper.validate_standings(rows,gender)  # Malformed/empty/duplicate provider rows STOP.
        raw=json.dumps(rows,sort_keys=True,allow_nan=False,ensure_ascii=False).encode()
        (output_root/f'{gender}_standings-source.json').write_bytes(raw)
        status='available'
        try:
            canonical[gender]=scraper.canonicalize_standings(rows,output_root/f'{gender}_chrono.csv',gender,output_root/'fis_identity_aliases.csv')
        except StandingsContractError as exc:
            if not re.fullmatch(re.escape(gender)+r" standings contain (?:missing|ambiguous) athlete identity: .+",str(exc)):
                raise
            status='identity_pending'
        if status=='available':
            scraper.validate_standings(canonical[gender],gender)
        genders[gender]={'status':status,'reason':None if status=='available' else 'standings_identity_unresolved',
                        'source_url':url,'captured_at':captured_at or datetime.now(timezone.utc).isoformat(),
                        'provider_as_of':None,'rows_sha256':hashlib.sha256(raw).hexdigest(),'row_count':len(rows)}
    mode='elo-only' if any(v['status']=='identity_pending' for v in genders.values()) else 'full'
    for gender in GENDERS:
        path=output_root/f'{gender}_standings.csv'
        if mode=='full':
            scraper.atomic_write_standings(canonical[gender],path,gender)
        else:
            path.unlink(missing_ok=True)  # Neither stale nor partial standings feed joint projections.
    value={'schema':SCHEMA,'mode':mode,'logical_date':str(logical_date),'genders':genders}
    (output_root/RECEIPT).write_text(json.dumps(value,sort_keys=True,indent=2)+'\n')
    read_availability(output_root)
    return value


def convert(prepared_root, xlsx_root, json_root, logical_date, blog_root):
    """The production conversion/inventory boundary, also used by the E2E."""
    prepared_root=Path(prepared_root); json_root=Path(json_root)
    availability=read_availability(prepared_root)
    if availability and availability['logical_date'] != str(logical_date):
        raise ValueError('standings logical date differs')
    kinds=artifact_types(prepared_root)
    json_root.mkdir(parents=True,exist_ok=True)
    for gender in GENDERS:
        for kind in TYPES:
            target=json_root/f'{gender}_{kind}.json'
            if kind not in kinds:
                target.unlink(missing_ok=True)
                continue
            source=Path(xlsx_root)/logical_date.strftime('%Y%m%d')/f'{gender}_{kind}.xlsx'
            if not source.is_file() or source.is_symlink():
                raise ValueError('missing recap workbook: '+str(source))
            subprocess.run([sys.executable,str(Path(blog_root)/'static/python/excel_to_hugo_multiple_sheets.py'),str(source),str(json_root)],check=True)
    if availability:
        shutil.copyfile(prepared_root/RECEIPT,json_root/RECEIPT)
    else:
        (json_root/RECEIPT).unlink(missing_ok=True)
    from pipelines.weekly_recap_publication import validate_sport_artifacts
    return validate_sport_artifacts(json_root.parent,'alpine')


def publish_outputs(source, destination, logical_date):
    """Copy the exact validated inventory; remove obsolete optional tables."""
    source=Path(source);destination=Path(destination)
    receipt=read_availability(source)
    if receipt and receipt['logical_date'] != str(logical_date):
        raise ValueError('publication standings date differs')
    kinds=artifact_types(source)
    from pipelines.weekly_recap_publication import _load_artifact
    names=[f'{g}_{k}.json' for g in GENDERS for k in kinds]
    for name in names:
        _load_artifact(source/name,allow_empty=name.endswith('_elo_change.json'))
    if receipt:
        names.append(RECEIPT)
    destination.mkdir(parents=True,exist_ok=True)
    for name in [f'{g}_{k}.json' for g in GENDERS for k in TYPES]+[RECEIPT]:
        if name not in names:
            (destination/name).unlink(missing_ok=True)
    for name in names:
        shutil.copyfile(source/name,destination/name)


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--ski-root',type=Path)
    parser.add_argument('--output-root',type=Path,required=True)
    parser.add_argument('--logical-date',type=date.fromisoformat,required=True)
    parser.add_argument('--convert-from',type=Path)
    parser.add_argument('--json-root',type=Path)
    parser.add_argument('--publish-from',type=Path)
    args=parser.parse_args()
    if args.publish_from:
        publish_outputs(args.publish_from,args.output_root,args.logical_date)
    elif args.convert_from:
        if not args.json_root:
            parser.error('--json-root required for conversion')
        convert(args.output_root,args.convert_from,args.json_root,args.logical_date,Path(__file__).resolve().parents[1])
    else:
        if not args.ski_root:
            parser.error('--ski-root required for refresh')
        refresh(args.ski_root,args.output_root,args.logical_date)

if __name__=='__main__':
    main()
