"""Bind one explicitly selected normal SJ or Alpine artifact to run metadata.

No discovery or acquisition here: the normal workflow supplies exact downloaded
GitHub metadata and ZIP, and an independently admitted selection/digest. Result
intake is an observation; it never supplies a prematch field or model features.
"""
from __future__ import annotations
import argparse
from datetime import date
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import sys
import tempfile
import zipfile

from pipelines.result_intake_observation import (
    observe_result_intake, require, pin, AL_WORKFLOW, AL_CONTRACT, AL_MEMBERS)

SCHEMA = 'nordicnumbers.result-intake-transport-selection/v1'
RECEIPT = 'nordicnumbers.result-intake-artifact-transport/v1'
WORKFLOW = '.github/workflows/ski-jumping-results-update.yml'
CONTRACT = 'c8381681d33b0809bc06322d9ab6a1c05561c73ee08ffc65c179be7eaaf48ea7'
MEMBERS = {'report':'ski-jumping-results-update/intake/report.json',
           'publication':'ski-jumping-results-update/report.json'}
MAX_ARCHIVE = 256 * 1024 * 1024
MAX_MEMBER = 8 * 1024 * 1024


def producer_profile(workflow_path=WORKFLOW):
    """Return a fresh copy of one exact admitted producer contract.

    The SJ constants and default API remain unchanged. An Alpine caller must
    explicitly select its workflow; callers cannot supply arbitrary ZIP members.
    """
    if workflow_path == WORKFLOW:
        return dict(workflow_path=WORKFLOW, sector='JP', contract_sha256=CONTRACT,
                    members=dict(MEMBERS), artifact_prefix='ski-jumping-results', namespace='sj')
    require(workflow_path == AL_WORKFLOW, 'unreviewed producer workflow')
    return dict(workflow_path=AL_WORKFLOW, sector='AL', contract_sha256=AL_CONTRACT,
                members=dict(AL_MEMBERS), artifact_prefix='alpine-daily-pipeline', namespace='al')


def encoded(value):
    return (json.dumps(value,sort_keys=True,indent=2,allow_nan=False)+'\n').encode()


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def selection(raw, repository):
    if not raw:
        return None
    require(isinstance(raw,str) and len(raw.encode()) <= 8192, 'bounded selection JSON required')
    value=json.loads(raw)
    required={'schema_version','repository','run_id','head_sha','workflow_path','cutoff',
              'artifact_id','artifact_name','archive_sha256','publication_sha256','producer_contract_sha256'}
    require(isinstance(value,dict) and set(value)==required, 'exact transport selection fields required')
    require(value['schema_version']==SCHEMA and value['repository']==repository and
            bool(re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+',repository)), 'same repository selection required')
    for key in ['run_id','artifact_id']:
        require(isinstance(value[key],str) and bool(re.fullmatch('[1-9][0-9]*',value[key])), 'explicit numeric run/artifact ID required')
    pin(value['head_sha'],40);pin(value['archive_sha256'])
    if value['publication_sha256'] is not None:
        pin(value['publication_sha256'])
    profile = producer_profile(value['workflow_path'])
    require(value['producer_contract_sha256']==profile['contract_sha256'],
            'reviewed producer workflow/contract differs')
    require(date.fromisoformat(value['cutoff']).isoformat()==value['cutoff'], 'canonical cutoff required')
    require(value['artifact_name']==f"{profile['artifact_prefix']}-{value['cutoff']}-{value['run_id']}",
            'exact normal producer artifact name required')
    return value


def validate_github(value, run, artifact):
    profile = producer_profile(value['workflow_path'])
    require(type(run['id']) is int and str(run['id'])==value['run_id'] and
            run['repository']['full_name']==value['repository'] and
            run['head_repository']['full_name']==value['repository'] and
            run['path']==profile['workflow_path'] and run['head_sha']==value['head_sha'] and
            run['event']=='workflow_dispatch' and run['status']=='completed' and
            run['conclusion']=='success', 'normal producer run provenance differs')
    require(type(artifact['id']) is int and str(artifact['id'])==value['artifact_id'] and
            artifact['name']==value['artifact_name'] and artifact['expired'] is False and
            type(artifact['workflow_run']['id']) is int and
            str(artifact['workflow_run']['id'])==value['run_id'] and
            artifact['workflow_run']['head_sha']==value['head_sha'] and
            artifact['workflow_run']['repository_id']==run['repository']['id'] and
            artifact['workflow_run']['head_repository_id']==run['repository']['id'],
            'selected artifact/run relationship differs')
    require(type(artifact['size_in_bytes']) is int and
            0 < artifact['size_in_bytes'] <= MAX_ARCHIVE,'artifact metadata transport budget exceeded')


def receive_archive(stream, output):
    """Bound the actual download as well as GitHub's declared size."""
    with Path(output).open('xb') as handle:
        total=0
        while chunk:=stream.read(65536):
            total+=len(chunk)
            require(total<=MAX_ARCHIVE,'actual archive transport budget exceeded')
            handle.write(chunk)
        handle.flush();os.fsync(handle.fileno())


def selected_members(path, expected_sha256, *, workflow_path=WORKFLOW):
    """Hash the opaque archive, then read only two bounded JSON members."""
    members = producer_profile(workflow_path)['members']
    h=hashlib.sha256()
    require(not path.is_symlink(), 'archive symlink forbidden')
    with path.open('rb') as stream:
        before=os.fstat(stream.fileno());total=0
        while chunk:=stream.read(65536):
            total+=len(chunk);require(total<=MAX_ARCHIVE,'artifact transport budget exceeded');h.update(chunk)
        require(h.hexdigest()==expected_sha256,'externally bound archive digest differs')
        stream.seek(0)
        with zipfile.ZipFile(stream) as archive:
            names={}
            for info in archive.infolist():
                rel=PurePosixPath(info.filename)
                require(not rel.is_absolute() and '..' not in rel.parts and '\\' not in info.filename,
                        'unsafe archive member path')
                require(info.filename not in names,'duplicate artifact member')
                require((info.external_attr>>16)&0o170000 != 0o120000,'artifact symlink forbidden')
                names[info.filename]=info
            present=set(members.values()) & names.keys()
            foreign = AL_MEMBERS if workflow_path == WORKFLOW else MEMBERS
            require(not (set(foreign.values()) & names.keys()),
                    'artifact contains a different producer receipt namespace')
            if not present:
                result=None  # Normal no-gap success has no new intake report.
            else:
                require(present==set(members.values()),'incomplete source/final artifact pair')
                result={}
                for role,name in members.items():
                    info=names[name]
                    require(info.file_size<=MAX_MEMBER and not info.flag_bits&1,'bounded unencrypted JSON member required')
                    with archive.open(info) as member:
                        raw=member.read(MAX_MEMBER+1)
                    require(len(raw)==info.file_size and len(raw)<=MAX_MEMBER,'artifact member size differs')
                    result[role]=raw
        after=os.fstat(stream.fileno())
        identity=lambda s:(s.st_dev,s.st_ino,s.st_size,s.st_mtime_ns)
        require(identity(before)==identity(after) and total==before.st_size,'artifact changed during validation')
    return result


def atomic_metadata(path, raw, expected_raw):
    require(path.read_bytes()==expected_raw,'run metadata changed during handoff')
    with tempfile.NamedTemporaryFile(dir=path.parent,delete=False) as f:
        tmp=Path(f.name)
        try:
            f.write(raw);f.flush();os.fsync(f.fileno())
        except BaseException:
            tmp.unlink(missing_ok=True);raise
    try:
        require(path.read_bytes()==expected_raw,'run metadata changed during handoff')
        os.replace(tmp,path)
        fd=os.open(path.parent,os.O_RDONLY)
        try:os.fsync(fd)
        finally:os.close(fd)
    finally:tmp.unlink(missing_ok=True)


def bind(*, root, selection_raw, repository, run_raw, artifact_raw, archive_path, ski_repository):
    value=selection(selection_raw,repository)
    require(value is not None,'explicit selection required')
    profile=producer_profile(value['workflow_path'])
    require(len(run_raw)<=1024*1024 and len(artifact_raw)<=1024*1024,'bounded GitHub metadata required')
    run=json.loads(run_raw);artifact=json.loads(artifact_raw)
    validate_github(value,run,artifact)
    members=selected_members(Path(archive_path),value['archive_sha256'],
                             workflow_path=value['workflow_path'])
    root=Path(root).resolve();metadata=root/'run_metadata.json'
    require(metadata.is_file() and not metadata.is_symlink(),'normal run metadata required')
    original=metadata.read_bytes();meta=json.loads(original)
    require(meta['schema_version']=='nordicnumbers.cross-country-weekend-run/v1' and
            date.fromisoformat(meta['as_of_date']).isoformat()==meta['as_of_date'] and
            value['cutoff']<=meta['as_of_date'], 'future result update cannot bind this run')
    require(not meta.get('result_intakes'),'normal result handoff already bound; no replacement')
    receipt=dict(schema_version=RECEIPT,state='unavailable',reason='normal artifact contains no new intake reports',
        selection=value,selection_sha256=digest(selection_raw.encode()),
        run_metadata_sha256=digest(run_raw),artifact_metadata_sha256=digest(artifact_raw),
        archive_sha256=value['archive_sha256'])
    if members is None:
        require(value['publication_sha256'] is None,'expected publication missing from exact artifact')
        return receipt
    require(value['publication_sha256'] is not None,'external publication digest required for receipt pair')
    require(digest(members['publication'])==value['publication_sha256'],'externally bound publication digest differs')
    final=json.loads(members['publication'])
    require(final['published_ski_commit']==meta['ski_commit'], 'result receipt must match pinned normal Ski input')
    observed=observe_result_intake(report_raw=members['report'],report_sha256=final['source_report_sha256'],
        expected_cutoff=value['cutoff'],publication_raw=members['publication'],
        publication_sha256=value['publication_sha256'],ski_repository=ski_repository,
        accepted_ski_commit=meta['ski_commit'], expected_sector=profile['sector'])
    target=root/'result-intakes'/(profile['namespace']+'-'+value['run_id'])
    require(not (root/'result-intakes').is_symlink(),'receipt parent symlink forbidden')
    target.mkdir(parents=True,exist_ok=False,mode=0o700)
    refs={}
    for role,raw in members.items():
        path=target/(role+'.json')
        with path.open('xb') as handle:
            handle.write(raw);handle.flush();os.fsync(handle.fileno())
        refs[role]=dict(file=str(path.relative_to(root)),sha256=digest(raw))
    evidence={}
    for role,raw in [('run',run_raw),('artifact',artifact_raw),('selection',selection_raw.encode())]:
        path=target/(role+'-provenance.json')
        with path.open('xb') as handle:
            handle.write(raw);handle.flush();os.fsync(handle.fileno())
        evidence[role]=dict(file=str(path.relative_to(root)),sha256=digest(raw))
    receipt.update(state='bound',reason='explicit normal artifact bound as result observation only',
        source_report_sha256=refs['report']['sha256'],publication_sha256=refs['publication']['sha256'],
        accepted_ski_commit=meta['ski_commit'],rated_accepted_rows=observed['rated_accepted_rows'],
        complete_context=None,forecast_roster_admission=False,evidence_files=evidence)
    receipt_path=target/'transport.json'
    with receipt_path.open('xb') as handle:
        handle.write(encoded(receipt));handle.flush();os.fsync(handle.fileno())
    for directory in [target,target.parent,root]:
        fd=os.open(directory,os.O_RDONLY)
        try:os.fsync(fd)
        finally:os.close(fd)
    handoff=dict(schema_version='nordicnumbers.result-intake-handoff/v1',**refs,
        cutoff=value['cutoff'],accepted_ski_commit=meta['ski_commit'],
        transport_receipt=dict(file=str(receipt_path.relative_to(root)),sha256=digest(encoded(receipt))))
    if profile['sector'] == 'AL':
        handoff['sector'] = 'AL'
    meta['result_intakes']=[handoff]
    atomic_metadata(metadata,encoded(meta),original)
    return receipt


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    commands=parser.add_subparsers(dest='command',required=True)
    receiver=commands.add_parser('receive')
    receiver.add_argument('--output',type=Path,required=True)
    binder=commands.add_parser('bind')
    binder.add_argument('--root',type=Path,required=True)
    binder.add_argument('--selection',type=Path,required=True)
    binder.add_argument('--run',type=Path,required=True)
    binder.add_argument('--artifact',type=Path,required=True)
    binder.add_argument('--archive',type=Path,required=True)
    binder.add_argument('--ski-repository',type=Path,required=True)
    binder.add_argument('--repository',required=True)
    args=parser.parse_args()
    if args.command=='receive':
        receive_archive(sys.stdin.buffer,args.output)
        return
    result=bind(root=args.root,selection_raw=args.selection.read_text(),repository=args.repository,
        run_raw=args.run.read_bytes(),artifact_raw=args.artifact.read_bytes(),
        archive_path=args.archive,ski_repository=args.ski_repository)
    print(json.dumps(result,sort_keys=True))

if __name__=='__main__':main()
