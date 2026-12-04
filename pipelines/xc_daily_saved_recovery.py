"""One-off Dec4 saved XC recovery: integrity/export/publication, never calculation."""
from __future__ import annotations
import hashlib,json,os,shutil,stat,subprocess,sys,zipfile
from datetime import UTC,date,datetime
from pathlib import Path,PurePosixPath

ARTIFACT_ID=15856833331
ARTIFACT_BYTES=23701056
ARTIFACT_SHA='ab957748bea7542f36e28754d098238a181102c5ce81566271b9b8bd1407d670'
ORIGINAL_RUN='github-actions:syverjohansen-blog:47367056169:1'
ORIGINAL_BLOG='a638ceaae4bce5911e8c37bbe6827243f205d4b0'
ORIGINAL_SKI='00bdd0f1caa1d74993d48c96d543b5f59670ac80'
FIXED_EXPORTER_SHA='a20a16f366545bde1732cd29bca385d0740cae949232008eaf8cb4b472a40600'
DAY=date(2026,12,4)
CODE_FILES=('content/post/cross-country/drafts/race-picks-simulation.R','content/post/shared/sport_params.R',
            'pipelines/model_run_evidence.R','pipelines/model_run_evidence.py','pipelines/model_run_evidence.schema.json')
INPUT_FILES=('ladies_chrono_elevation.csv','men_chrono_elevation.csv','races.csv','startlist_races_ladies.csv','startlist_races_men.csv')
WORKFLOW='.github/workflows/cross-country-individual-predictions.yml'
PREFIX='cross-country-model-evidence/'
ALLOWED={PREFIX+x for x in ('acquired-schedule.csv','artifact-index.json','attempt-ledger.json','bootstrap-receipt.json',
    'capture-status.json','context.json','events/52092.json','events/52093.json','initial-schedule.csv',
    'models/ladies_Distance_C_Ind.rds','models/men_Distance_C_Ind.rds','plan-receipt.json','source-resolution.json')}
ALLOWED|={PREFIX+'snapshots/code/'+x for x in CODE_FILES}
ALLOWED|={PREFIX+'snapshots/inputs/'+x for x in INPUT_FILES}
ALLOWED|={'cross-country-individual-predictions/20261204/'+g+s for g in ('men','ladies')for s in ('_position_probabilities.xlsx','_Distance_C_Ind_calculation_audit.csv')}

def require(ok,message):
    if not ok:raise RuntimeError(message)
def sha(path):
    h=hashlib.sha256()
    with path.open('rb')as f:
        for chunk in iter(lambda:f.read(1024*1024),b''):h.update(chunk)
    return h.hexdigest()
def write(path,value):
    path.write_text(json.dumps(value,indent=2,ensure_ascii=False)+'\n')
def json_doc(path):
    def pairs(items):
        result={}
        for k,v in items:
            require(k not in result,'duplicate JSON key');result[k]=v
        return result
    return json.loads(path.read_bytes(),object_pairs_hook=pairs)
def command(args,**kwargs):return subprocess.run(args,check=True,timeout=180,**kwargs)
def validate_zip(z):
    infos=z.infolist();require(len(infos)==len(ALLOWED)and{n.filename for n in infos}==ALLOWED,'archive member allowlist/duplicates')
    require(sum(n.file_size for n in infos)<=128*1024*1024,'expanded byte cap')
    for n in infos:
        p=PurePosixPath(n.filename);kind=stat.S_IFMT(n.external_attr>>16)
        require(not p.is_absolute()and '..'not in p.parts and'\\'not in n.filename,'archive path')
        require(kind in (0,stat.S_IFREG)and not n.is_dir(),'archive member type')
        require(n.file_size<=64*1024*1024,'member byte cap')
def owned_destination(path,allowed_root):
    require(path.is_relative_to(allowed_root),'destination outside owned root')
    for parent in [path,*path.parents]:
        if parent==allowed_root.parent:break
        require(not parent.is_symlink(),'symlink destination')
    require(not path.exists(),'restore destination already exists')
    path.parent.mkdir(parents=True,exist_ok=True)
def restore_sources(root,workspace,temp):
    context=json_doc(root/'context.json')
    require(context['run_id']==ORIGINAL_RUN and context['logical_date']==DAY.isoformat(),'original run/date binding')
    require(context['blog_revision']==ORIGINAL_BLOG and context['ski_revision']==ORIGINAL_SKI and context['workflow_revision']==ORIGINAL_BLOG,'original source revisions')
    expected={'code/'+x:(root/'snapshots/code'/x,workspace/'blog'/x,workspace)for x in CODE_FILES}
    expected.update({'inputs/'+x:(root/'snapshots/inputs'/x,workspace/'external/ski/elo/python/ski/polars/excel365'/x,workspace)for x in INPUT_FILES})
    invoked=root/'snapshots/invoked_workflow'/WORKFLOW
    expected['invoked_workflow/'+WORKFLOW]=(invoked,temp/'invoked-xc-workflow.yml',temp)
    require(len(context['inputs'])==len(expected)and{r['logical_name']for r in context['inputs']}==set(expected),'closed original input roles')
    rows={r['logical_name']:r for r in context['inputs']}
    # actions/upload-artifact excluded the hidden .github directory. Recover
    # exactly the original invoked workflow from its pinned Git revision.
    b=subprocess.check_output(['gh','api','repos/syverjohansen/blog/contents/'+WORKFLOW+'?ref='+ORIGINAL_BLOG,'-H','Accept: application/vnd.github.raw+json'],timeout=60)
    require(hashlib.sha256(b).hexdigest()==rows['invoked_workflow/'+WORKFLOW]['sha256'],'original invoked-workflow bytes')
    require(not invoked.exists(),'unexpected archived workflow');invoked.parent.mkdir(parents=True);invoked.write_bytes(b)
    for role,(archived,dest,allowed_root)in expected.items():
        row=rows[role]
        require(row['archive_path']==str(archived.relative_to(root))and row['source_path']==str(dest),'exact original source locator')
        require(sha(archived)==row['sha256'],'original archived input digest')
        owned_destination(dest,allowed_root);shutil.copyfile(archived,dest)
        require(sha(dest)==row['sha256'],'restored source digest')
    return context

def main():
    require(os.environ.get('GITHUB_ACTIONS')=='true'and sys.platform=='linux','owned Linux hosted runner only')
    require(os.environ.get('GITHUB_REPOSITORY')=='syverjohansen/blog','repository binding')
    workspace=Path(os.environ['GITHUB_WORKSPACE']).resolve();temp=Path(os.environ['RUNNER_TEMP']).resolve()
    executor=Path(__file__).resolve().parents[1];publication=workspace/'publication'
    require(sha(executor/'pipelines/model_run_evidence.py')==FIXED_EXPORTER_SHA,'reviewed fixed exporter hash')
    require(shutil.disk_usage(temp).free>=2*1024**3,'free disk reserve')
    work=temp/('xc-saved-recovery-'+os.environ['GITHUB_RUN_ID']);work.mkdir(mode=0o700)
    archive=work/'original.zip'
    # Immutable artifact descriptor, bounded response and owned child cleanup.
    with archive.open('xb')as out:
        child=subprocess.Popen(['gh','api',f'repos/syverjohansen/blog/actions/artifacts/{ARTIFACT_ID}/zip'],stdout=subprocess.PIPE,stderr=subprocess.DEVNULL)
        try:
            total=0
            while True:
                chunk=child.stdout.read(1024*1024)
                if not chunk:break
                total+=len(chunk);require(total<=32*1024*1024,'archive transport cap');out.write(chunk)
            require(child.wait(timeout=30)==0,'artifact download failed')
        finally:
            if child.poll()is None:child.kill();child.wait(timeout=5)
    require(archive.stat().st_size==ARTIFACT_BYTES and sha(archive)==ARTIFACT_SHA,'immutable original artifact bytes')
    saved=work/'saved';saved.mkdir()
    with zipfile.ZipFile(archive)as z:
        validate_zip(z)
        for info in z.infolist():
            dest=saved/info.filename;owned_destination(dest,saved)
            with z.open(info)as src,dest.open('xb')as out:shutil.copyfileobj(src,out,1024*1024)
    evidence_root=saved/'cross-country-model-evidence';original_ledger=sha(evidence_root/'attempt-ledger.json')
    context=restore_sources(evidence_root,workspace,temp)
    # Import only the reviewed executor checkout; original producer code is
    # restored separately as data, never imported or evaluated.
    from pipelines import model_run_evidence as evidence
    evidence.finalize(evidence_root,ORIGINAL_RUN)
    manifest=evidence_root/'model-run-evidence.json'
    require(json_doc(evidence_root/'attempt-ledger.json')['export_ready']is True,'normal export gate')
    evidence.validate_manifest(json_doc(manifest),ORIGINAL_RUN,evidence_root=evidence_root)
    from pipelines import cross_country_individual_publication as publish
    prediction=saved/'cross-country-individual-predictions/20261204'
    target=publication/'data/cross-country/drafts/race-picks/20261204';target.mkdir(parents=True,exist_ok=True)
    for gender in ('men','ladies'):
        workbook=prediction/(gender+'_position_probabilities.xlsx')
        command([sys.executable,str(executor/'static/python/excel_to_hugo_multiple_sheets.py'),str(workbook),str(target)])
    events=publish.detect_individual_events(evidence_root/'snapshots/inputs/races.csv',DAY)
    require({e.gender for e in events}=={'men','ladies'},'both original individual events')
    rendered=publish.render_post(DAY,events,target)
    now=datetime.now(UTC).isoformat(timespec='seconds')
    rendered=rendered.replace('date: 2026-12-04T06:00:00+00:00','date: '+now,1)
    note=('> **Late-generated estimates.** These December 4 race estimates were calculated after the scheduled race times '
          'in [run 47367056169](https://github.com/syverjohansen/blog/actions/runs/47367056169) and recovered for publication at '+now+'. '
          'Source history files are byte-identical to the December 3 20:08 UTC snapshot; training derivatives were prepared from those files, without adding December 4 results. '
          'These are not forecasts published before the races.\n\n')
    require('## Cross-Country\n\n'in rendered,'sport heading binding');rendered=rendered.replace('## Cross-Country\n\n','## Cross-Country\n\n'+note,1)
    fragment=publication/'race-picks/fragments/20261204/cross-country-individual.md';publish.write_post(fragment,rendered)
    command([sys.executable,str(executor/'pipelines/model_run_evidence.py'),'stage','--manifest',str(manifest),'--expected-run-id',ORIGINAL_RUN,'--public-root',str(publication/'static/data/models/run-evidence')])
    receipt={'original_run':ORIGINAL_RUN,'original_artifact_sha256':ARTIFACT_SHA,'original_context_sha256':sha(evidence_root/'context.json'),'original_failed_ledger_sha256':original_ledger,
        'recovered_manifest_sha256':sha(manifest),'fixed_exporter_sha256':FIXED_EXPORTER_SHA,'recovery_workflow_sha':os.environ['GITHUB_SHA'],
        'helper_sha256':sha(Path(__file__)),'generated_at':now,'original_snapshot_at':context['snapshot_at'],'normal_source_input_preservation_checks':True,
        'model_fit':False,'model_predict':False,'rng_draw':False,'RDS_deserialization':False,'ratings_or_history_generation':False,
        'hidden_invoked_workflow_recovered_from_exact_git':ORIGINAL_BLOG,'status':'validated_unverified_producer_export_recovered','publication_authorized':True,'independent_retention_claim':False,'email':False}
    write(work/'recovery-receipt.json',receipt)
    with open(os.environ['GITHUB_ENV'],'a')as f:f.write('RECOVERY_WORK='+str(work)+'\n')
    print(json.dumps(receipt))
if __name__=='__main__':main()
