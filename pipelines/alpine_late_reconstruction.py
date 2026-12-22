"""Explicit Alpine late reconstruction: published pre-race field, original model.

No ordinary publisher guard is changed. Only women131604 is enabled in this
finite intake; men131711 remains unresolved. Preparing inputs does not fit or
publish. Normal model execution requires a separate bound operational release.
"""
from __future__ import annotations
import argparse
import ast
import contextlib
from collections import Counter
import csv
import copy
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import unicodedata

MODE='LATE_RECONSTRUCTION'
SCHEMA='nordicnumbers.alpine-late-reconstruction/v1'
DAY='2026-12-18'
NATIVE='131604'
NAMESPACE='alpine/drafts/race-picks-retrospective/20261218'
FEATURE_CONTRACT={'mode':'legacy-classified','cutoff_exclusive':DAY,'terminal_state_coverage':False,'bundle':None}


def require(ok,reason):
    if not ok:raise ValueError(reason)


def sha(path):return hashlib.sha256(Path(path).read_bytes()).hexdigest()
def read(path):return json.loads(Path(path).read_bytes())
def pin(path):
    p=Path(path).resolve();return {'path':str(p),'bytes':p.stat().st_size,'sha256':sha(p)}
def verify(item):
    p=Path(item['path']);require(p.is_file() and not p.is_symlink() and p.stat().st_size==item['bytes'] and sha(p)==item['sha256'],'bound source/input changed');return p

def stamp(value):
    t=datetime.fromisoformat(value.replace('Z','+00:00'));require(t.tzinfo is not None,'explicit timezone required');return t.astimezone(timezone.utc)

def feature_environment():
    """This finite reconstruction admits only the original classified-history path."""
    require(os.environ.get('NORDIC_ALPINE_FEATURE_MODE','legacy-classified')=='legacy-classified','ambient alternate feature mode is not admitted')
    require(not any(k in os.environ for k in ('NORDIC_ALPINE_BUNDLE','NORDIC_ALPINE_BUNDLE_SHA256')),'ambient feature bundle is not admitted')
    allowed=('PATH','HOME','TMPDIR','TMP','TEMP','LANG','LC_ALL','LC_CTYPE','TZ','PYTHONPATH','R_LIBS','R_LIBS_USER','R_LIBS_SITE')
    return {**{k:os.environ[k] for k in allowed if k in os.environ},'NORDIC_ALPINE_FEATURE_MODE':'legacy-classified',
            'GIT_NO_LAZY_FETCH':'1','GIT_NO_REPLACE_OBJECTS':'1','GIT_ALLOW_PROTOCOL':'','GIT_TERMINAL_PROMPT':'0'}

def validate_feature_binding(prep,manifest,workspace,source_pins):
    """Link normal consumed histories through its original snapshot receipts.

    Parquet materialization can change CSV formatting. Bind the original source
    digest, the normal materialization result and the actual R-consumed digest;
    never equate reformatted CSV bytes by assumption or accept a state bundle.
    """
    require(prep.get('feature_contract')==FEATURE_CONTRACT,'explicit admitted legacy feature contract required')
    parameters=manifest['parameters'];feature=manifest.get('feature_state_receipt',{})
    require(parameters.get('alpine_feature_mode')=='legacy-classified' and parameters.get('alpine_bundle_sha256') is None,'normal feature mode/bundle differs from admission')
    require(set(feature)=={'mode','cutoff_exclusive','terminal_state_coverage','fields','adapter_R_sha256','input_history_sha256'},'unexpected state/bundle feature receipt')
    require(feature['mode']=='legacy-classified' and feature['cutoff_exclusive']==DAY and feature['terminal_state_coverage'] is False and feature['fields']==[],'normal feature receipt cutoff/coverage differs')
    adapter=next((x for x in source_pins if Path(x['path']).as_posix().endswith('/content/post/shared/alpine_feature_state.R')),None)
    require(adapter is not None and feature['adapter_R_sha256']==adapter['sha256'],'feature adapter source differs')
    verify(adapter)
    workspace=Path(workspace)
    created=read(workspace/'snapshot-create.json');materialized=read(workspace/'snapshot-materialize.json')
    require(created['status']==materialized['status']=='passed','normal snapshot receipt did not pass')
    snapshot=created['snapshot'];transport=materialized['snapshot'];recorded=manifest['input_snapshot']
    require(snapshot['schema_version']==transport['schema_version']==recorded['schema_version']=='nordicnumbers.alpine-input-snapshot/v1' and snapshot['logical_date']==recorded['logical_date']==DAY,'normal snapshot schema/cutoff differs')
    require(snapshot['snapshot_id']==transport['snapshot_id']==recorded['snapshot_id'] and snapshot['datasets']==recorded['datasets'],'normal snapshot/source binding differs')
    expected={'races.csv','men_chrono.csv','ladies_chrono.csv','startlist_races_ladies.csv'}
    datasets=snapshot['datasets'];outputs=transport['outputs']
    require(len(datasets)==len(outputs)==4 and {x['source_file'] for x in datasets}=={x['file'] for x in outputs}==expected,'normal snapshot input field differs')
    consumed={}
    for data in datasets:
        name=data['source_file'];require(data['source_sha256']==prep['acquisition_files']['acquisition/'+name],'snapshot substituted a prepared input')
        out=next(x for x in outputs if x['file']==name)
        require(out['dataset_id']==data['dataset_id'] and out['rows']==data['rows'] and out['sha256']==sha(workspace/'input'/name),'normal materialized input differs')
        if name in {'men_chrono.csv','ladies_chrono.csv'}:consumed[name.removesuffix('_chrono.csv')]=out['sha256']
    require(feature['input_history_sha256']==consumed,'R-consumed histories differ from admitted normal snapshot')
    return {'contract':FEATURE_CONTRACT,'input_history_sha256':consumed,'snapshot_id':snapshot['snapshot_id'],
            'snapshot_create':pin(workspace/'snapshot-create.json'),'snapshot_materialize':pin(workspace/'snapshot-materialize.json'),
            'feature_receipt_sha256':hashlib.sha256(json.dumps(feature,sort_keys=True,separators=(',',':')).encode()).hexdigest()}

def write(path,value):
    path=Path(path);path.parent.mkdir(parents=True,exist_ok=True)
    with path.open('x') as f:json.dump(value,f,indent=2,ensure_ascii=False,allow_nan=False);f.write('\n')

def tokens(text):
    plain=''.join(c for c in unicodedata.normalize('NFKD',text).casefold() if not unicodedata.combining(c))
    return Counter(re.findall(r'[a-z0-9]+',plain))

def extract_pdf(path,helper,helper_sha256):
    require(sha(helper)==helper_sha256,'PDF extractor source changed')
    require(sys.platform=='darwin' and Path('/usr/bin/swift').is_file(),'PDFKit backend unavailable; no fallback to a classified field')
    before=sha(path)
    r=subprocess.run(['/usr/bin/swift',str(helper),str(path)],capture_output=True,timeout=30,check=True)
    require(len(r.stdout)<=262144 and sha(path)==before and sha(helper)==helper_sha256,'PDF extraction source changed or output unbounded')
    return json.loads(r.stdout)

def pdf_field(document,event):
    require(event['sex']=='L' and event['native_id']==NATIVE and event['race_date']==DAY and event['discipline']=='Super G','finite women131604 scope only; no men/status inference')
    text='\n'.join(document['pages'])
    require('START LIST SUPER-G' in text and "Women's" in text and '18 DEC 2026' in text and 'St. Moritz' in text,'published PDF event identity differs')
    require(stamp(document['creation_utc'])<stamp(event['earliest_phase_utc']),'PDF was not created before earliest phase')
    count=re.findall(r'Number of Competitors:\s*(\d+)',text);require(count and set(count)=={'62'},'published full62 declaration required')
    require(re.search(r'Generation date\s*:\s*THU\s+17\s+DEC\s+2026',text),'original pre-race printed generation date missing')
    # PDFKit line order is explicitly certified by the supplied physical PDF.
    lines=text.splitlines();rows=[]
    for i,line in enumerate(lines):
        m=re.fullmatch(r'\s*(\d{1,3})\s+(\d{4,8})\s+(\d{4})\s+([A-Z]{3})\s*',line)
        if m:
            require(i+1<len(lines),'missing PDF source name')
            bib,code,year,nation=m.groups();name=lines[i+1].strip()
            require(name and not re.match(r'^\d+\s+\d+',name),'missing PDF source name')
            rows.append({'bib':int(bib),'fis_code':code,'year':year,'nation':nation,'source_name_plus_ski':name})
    require(len(rows)==62 and [r['bib'] for r in rows]==list(range(1,63)) and len({r['fis_code'] for r in rows})==62,'PDF full ordered field incomplete/duplicated')
    return rows

def bind_native_field(pdf_rows,participants):
    require(len(participants)==len(pdf_rows)==62,'no classified survivor subset or field shrink')
    bycode={str(p['FisCode']):p for p in participants}
    require(len(bycode)==62 and set(bycode)=={r['fis_code'] for r in pdf_rows},'PDF and native identity code sets differ')
    native_ids=[str(p['FISCompetitorID']) for p in participants]
    require(all(re.fullmatch('[1-9][0-9]*',i) for i in native_ids) and len(set(native_ids))==62,'native identity collision')
    ordered=[]
    for row in pdf_rows:
        p=bycode[row['fis_code']]
        require(str(p['Nation'])==row['nation'] and str(p['Year'])==row['year'] and str(p['Bib'])==str(row['bib']),'PDF/native country, year or bib differs')
        require(tokens(str(p['Name'])) and not (tokens(str(p['Name']))-tokens(row['source_name_plus_ski'])),'PDF/native name conjunction differs')
        ordered.append({k:p.get(k,'') for k in ['ID','FISCompetitorID','FisCode','Name','Nation','Bib','Year']})
    return ordered

def verify_git_file(item,earliest):
    """Independent accepted pre-event Git snapshot, never a claimed current tree."""
    p=verify(item);repo=Path(item['repository']);revision=item['revision'];relative=item['repository_path']
    require(re.fullmatch('[0-9a-f]{40}',revision) and not Path(relative).is_absolute() and '..' not in Path(relative).parts,'exact accepted source revision/path required')
    env={**os.environ,'GIT_NO_LAZY_FETCH':'1','GIT_NO_REPLACE_OBJECTS':'1','GIT_ALLOW_PROTOCOL':'','GIT_TERMINAL_PROMPT':'0'}
    commit=subprocess.check_output(['git','-C',str(repo),'cat-file','commit',revision],env=env,text=True)
    m=re.search(r'^committer .+ (\d+) [+-]\d{4}$',commit,re.M);require(m and datetime.fromtimestamp(int(m[1]),timezone.utc)<stamp(earliest),'snapshot accepted after event; cannot claim pre-race state')
    blob=subprocess.check_output(['git','-C',str(repo),'rev-parse',revision+':'+relative],env=env,text=True).strip()
    b=p.read_bytes();require(hashlib.sha1(b'blob '+str(len(b)).encode()+b'\0'+b).hexdigest()==blob,'pre-race Git blob does not match input')
    return p

@contextlib.contextmanager
def normal_module(source_files,replay_path):
    """Use explicitly pinned normal Ski code, restore import state on exit."""
    files=[verify(p) for p in source_files];root=Path(replay_path).resolve().parent
    require(Path(replay_path).resolve() in [p.resolve() for p in files],'normal replay source not pinned')
    previous_path=list(sys.path);previous_modules=dict(sys.modules)
    expected={p.stem:p.resolve() for p in files if p.suffix=='.py'}
    require(len(expected)==sum(p.suffix=='.py' for p in files),'duplicate normal module names in source closure')
    roots={p.parent for p in expected.values()}
    local_modules={p.stem:p.resolve() for parent in roots for p in parent.glob('*.py')}
    for path in expected.values():
        for node in ast.walk(ast.parse(path.read_text())):
            names=([a.name.split('.')[0] for a in node.names] if isinstance(node,ast.Import) else [node.module.split('.')[0]] if isinstance(node,ast.ImportFrom) and node.module else [])
            require(not any(n in local_modules and n not in expected for n in names),'normal local import dependency unpinned')
    try:
        for name in local_modules:sys.modules.pop(name,None)
        sys.path[:0]=[str(root),*[str(p) for p in sorted(roots) if p!=root]]
        spec=importlib.util.spec_from_file_location('_alpine_late_exact_normal',replay_path)
        module=importlib.util.module_from_spec(spec);spec.loader.exec_module(module)
        for name,m in list(sys.modules.items()):
            file=getattr(m,'__file__',None)
            if file and Path(file).resolve().parent==root:
                require(Path(file).resolve() in [p.resolve() for p in files],'normal imported source dependency unpinned')
        for name,path in expected.items():
            if name in sys.modules:require(Path(sys.modules[name].__file__).resolve()==path,'ambient normal module origin differs')
        yield module
    finally:
        sys.path[:]=previous_path
        for name in list(sys.modules):
            if name not in previous_modules:sys.modules.pop(name,None)
            elif sys.modules[name] is not previous_modules[name]:sys.modules[name]=previous_modules[name]

def prepare(request_path,request_sha256,output):
    require(sha(request_path)==request_sha256,'independent request pin differs');r=read(request_path)
    require(r['schema_version']==SCHEMA and r['mode']==MODE,'explicit late mode required')
    require(r.get('feature_contract')==FEATURE_CONTRACT,'explicit admitted legacy feature contract required')
    output=Path(output);require(not output.exists(),'late preparation already exists; no retry/overwrite')
    event=r['event'];require(r['as_issued'] is False and r['excluded_from_prematch_evaluation'] is True,'no late-to-prematch promotion')
    raw_pdf=verify(r['published_startlist']);raw_html=verify(r['native_identity_html']);helper=verify(r['pdf_extractor'])
    document=extract_pdf(raw_pdf,helper,r['pdf_extractor']['sha256']);rows=pdf_field(document,event)
    schedules=verify_git_file(r['pre_race_schedule'],event['earliest_phase_utc'])
    for key in ['men_history','ladies_history','identity_aliases']:verify_git_file(r[key],event['earliest_phase_utc'])
    with schedules.open(newline='') as handle:schedule=list(csv.DictReader(handle))
    selected=[row for row in schedule if row['Date']=='12/18/2026' and row['Sex']=='L' and re.search(r'[?&]raceid=131604(?:&|$)',row['Startlist'])]
    require(len(selected)==1 and selected[0]['Distance']=='Super G','exact source schedule event row required')
    with normal_module(r['normal_source_files'],r['normal_replay_source']) as normal:
        html=raw_html.read_text();parsed,actual=normal.parse_archived_results(html)
        normal.validate_prediction_source(html,normal.pd.Series(selected[0]),parsed)
        soup=normal.BeautifulSoup(html,'html.parser')
        links=soup.select('[data-ga-download="Start List"][data-link]')
        require(len(links)==1 and links[0]['data-link']==r['published_startlist']['url'] and re.fullmatch(r'https://assets\.fis-ski\.com/DB/v2/download/competition-attachment/[a-f0-9-]+\.pdf',r['published_startlist']['url']),'PDF is not the exact official own-page start-list link')
        times=[stamp(x['data-iso-date']) for x in soup.select('.event-header__schedule [data-iso-date]')]
        require(times and min(times)==stamp(event['earliest_phase_utc']),'native earliest phase clock differs')
        ordered=bind_native_field(rows,parsed)
        # ORIGINAL normal helpers; PDF bib order replaces classified-row order.
        # The unmodified actual HTML/result evidence remains separately retained.
        histories={sex:normal.filter_history_before(normal.pd.read_csv(r[key]['path'],low_memory=False),DAY)
                   for sex,key in [('M','men_history'),('L','ladies_history')]}
        aliases=normal.load_identity_aliases(Path(r['identity_aliases']['path']))
        reviewed=r.get('reviewed_identity_resources')
        reviewed_files={}
        if reviewed is not None:
            helper_path=verify(reviewed['source'])
            require(helper_path.name=='alpine_reviewed_identity.py','exact reviewed identity helper required')
            spec=importlib.util.spec_from_file_location('_finite_alpine_reviewed_identity',helper_path)
            bridge=importlib.util.module_from_spec(spec);spec.loader.exec_module(bridge)
            require(set(reviewed['files'])==set(bridge.PINS),'complete reviewed identity evidence required')
            for name,ref in reviewed['files'].items():
                require(ref['sha256']==bridge.PINS[name],'reviewed identity authority differs')
                reviewed_files[name]=verify(ref)
            require(len({p.parent for p in reviewed_files.values()})==1 and all(p.name==name for name,p in reviewed_files.items()),'fixed reviewed evidence directory required')
            resolved,identity=bridge.resolve_field(normal,ordered,histories['L'],aliases,next(iter(reviewed_files.values())).parent)
        else:
            resolved,identity=normal.resolve_participant_identities(ordered,histories['L'],'L',aliases,omit_unresolved=True)
        require(len(resolved)==62 and len({str(x['ID']) for x in resolved})==62 and not identity['omitted_athletes'],'full62 cannot be resolved by existing normal policy; no shrink/new fallback')
        startlist=normal.build_startlist(normal.pd.Series(selected[0]),resolved,histories['L'],'Race1_Prob','historical_result_proxy')
        if reviewed is not None:
            source_roles={str(p['ID']):p.get('IdentitySourceRole','') for p in resolved}
            startlist['IdentitySourceRole']=startlist['ID'].map(lambda value:source_roles.get(str(value),''))
            canonical_names={str(p['ID']):p.get('CanonicalName','') for p in resolved}
            startlist['CanonicalName']=startlist['ID'].map(lambda value:canonical_names.get(str(value),''))
        require(not ({'Place','Rank','Time','Run1','Run2','Points'} & set(startlist.columns)),'target results entered model startlist')
        output.mkdir();acquisition=output/'acquisition';acquisition.mkdir()
        normal.atomic_csv(normal.pd.DataFrame(selected)[list(normal.RACES_COLUMNS)],acquisition/'races.csv')
        for sex,name in [('M','men'),('L','ladies')]:normal.atomic_csv(histories[sex],acquisition/(name+'_chrono.csv'))
        normal.atomic_csv(startlist,acquisition/'startlist_races_ladies.csv')
        source=acquisition/'reports/sources/L-131604.html';source.parent.mkdir(parents=True);shutil.copyfile(raw_html,source)
        mapped={str(x['FISCompetitorID']):str(x['ID']) for x in resolved}
        resolution_by_native={str(x['FISCompetitorID']):x for x in resolved}
        for name,path in reviewed_files.items():
            dest=acquisition/'reports/reviewed-identity'/name;dest.parent.mkdir(exist_ok=True)
            shutil.copyfile(path,dest)
        identity_event={'race_id':NATIVE,'sex':'L','probability_column':'Race1_Prob',
            'schedule_context':{k:str(selected[0][k]) for k in normal.RACES_COLUMNS},
            'source_url':selected[0]['Startlist'],'source_file':'reports/sources/L-131604.html',
            'source_sha256':sha(source),'source_bytes':source.stat().st_size,
            'source_participants':[{**p,'canonical_id':mapped[str(p['FISCompetitorID'])],**({'canonical_name':resolution_by_native[str(p['FISCompetitorID'])].get('CanonicalName'),'identity_source_role':resolution_by_native[str(p['FISCompetitorID'])].get('IdentitySourceRole')} if reviewed is not None else {})} for p in ordered],
            'modeled_ids':sorted(mapped.values()),**identity}
        identity_policy=identity.get('prediction_identity_policy','omit-unresolved-v2')
        if reviewed is None:
            normal.write_prediction_identity_report(acquisition,DAY,[identity_event],status='passed')
        else:
            # Original schema/queue producer is reused in a separate immutable
            # staging namespace. The admitted report is written ONCE, honestly
            # declaring 61 history matches plus one reviewed known-no-history.
            staged=output/'original-identity-transport'
            identity_report=normal.write_prediction_identity_report(staged,DAY,[identity_event],status='passed')
            identity_report.update(policy=identity_policy,as_issued=False,excluded_from_prematch_evaluation=True)
            write(acquisition/'reports/prediction-identity-report.json',identity_report)
            shutil.copyfile(staged/'reports/unresolved_identities.csv',acquisition/'reports/unresolved_identities.csv')
        identity_file=acquisition/'reports/prediction-identity-report.json'
        report={'schema_version':'nordicnumbers.alpine-startlist-replay/v1','logical_date':DAY,'status':'passed',
            'publication':{'status':'disabled'},'races':[{'race_id':NATIVE,'sex':'L','source':'historical_result_proxy',
            'athletes':62,**identity,'result_fields_in_prediction_input':False}],
            'prediction_identity_policy':identity_policy,'prediction_identity_report_sha256':sha(identity_file),
            'late_source_transport':{'mode':MODE,'pdf_field_order':True,'raw_source_preserved':True,'direct_normal_functions':True}}
        write(acquisition/'reports/replay.json',report)
        write(acquisition/'reports/actual-results.json',[{'race_id':NATIVE,'sex':'L',**x} for x in actual])
    identity=read(output/'acquisition/reports/prediction-identity-report.json');events=identity['events']
    require(len(events)==1 and events[0]['sex']=='L' and events[0]['race_id']==NATIVE,'normal identity receipt event differs')
    e=events[0]
    require(len(e['source_participants'])==62 and len(e['modeled_ids'])==62 and len(set(e['modeled_ids']))==62,'normal eligibility did not retain full62; no shrink/fallback-policy change')
    require({str(p['FisCode']) for p in e['source_participants']}=={p['fis_code'] for p in rows},'normal native source field differs from PDF')
    receipt={'schema_version':SCHEMA,'mode':MODE,'state':'INPUTS_PREPARED_NO_MODEL',
        'event':event,'as_issued':False,'excluded_from_prematch_evaluation':True,
        'request_sha256':request_sha256,'source_request':pin(request_path),'published_field':pin(raw_pdf),
        'native_identity_source':pin(raw_html),'source_capture_was_late':True,'ordered_pdf_rows':rows,
        'ordered_native_identity_rows':ordered,'source_count':62,'modeled_count':62,
        'normal_identity_receipt':pin(output/'acquisition/reports/prediction-identity-report.json'),
        'acquisition_files':{str(p.relative_to(output)):sha(p) for p in sorted((output/'acquisition').rglob('*')) if p.is_file()},
        'prepared_at':datetime.now(timezone.utc).isoformat(),'normal_model_calls':0,
        'model_execution':'Separate bound original alpine-current-smoke call; no source/RNG/parameter change',
        'retrospective_namespace':NAMESPACE,'normal_source_files':r['normal_source_files'],
        'accepted_data_revision':r['ladies_history']['revision'],'feature_contract':r['feature_contract']}
    if reviewed is not None:receipt['reviewed_identity_resources']=reviewed
    write(output/'PREPARED.json',receipt);return receipt

def reviewed_pre_model_quality(acquisition, blog_root, source_pins):
    """Strict reviewed identity validation BEFORE any model command.

    Load only the separately pinned quality/helper postimages, restoring import
    state. The normal current-smoke caller does not provide this identity gate.
    """
    by_path={str(Path(ref['path']).resolve()):ref for ref in source_pins}
    paths={name:Path(blog_root)/'pipelines'/filename for name,filename in
           [('helper','alpine_reviewed_identity.py'),('quality','alpine_prediction_quality.py')]}
    for path in paths.values():
        require(str(path.resolve()) in by_path,'reviewed preflight source unpinned')
        verify(by_path[str(path.resolve())])
    name='pipelines.alpine_reviewed_identity';previous=sys.modules.get(name)
    try:
        spec=importlib.util.spec_from_file_location(name,paths['helper'])
        helper=importlib.util.module_from_spec(spec);spec.loader.exec_module(helper)
        sys.modules[name]=helper
        spec=importlib.util.spec_from_file_location('_late_pinned_identity_quality',paths['quality'])
        quality=importlib.util.module_from_spec(spec);spec.loader.exec_module(quality)
        identity_path=Path(acquisition)/'reports/prediction-identity-report.json'
        identity=read(identity_path)
        require(identity.get('policy')==helper.POLICY and len(identity.get('events',[]))==1 and identity['events'][0].get('sex')=='L' and identity['events'][0].get('race_id')==NATIVE,'reviewed preflight report policy/event differs')
        result=quality.validate_identity_report(identity_path,DAY)
        require(result['status']=='passed','reviewed preflight did not pass full field')
        return result
    finally:
        if previous is None:sys.modules.pop(name,None)
        else:sys.modules[name]=previous

def execute_once(preparation_path, *, blog_root, ski_root, source_pins, output, command_runner=subprocess.run):
    """One ORIGINAL normal model command, only after a separate operator release.

    No acquisition here. The existing normal snapshot, model and converter read
    the exact prepared input root. Scientific functions and RNG remain original.
    """
    prep=read(preparation_path);require(prep['schema_version']==SCHEMA and prep['mode']==MODE,'late prepared input required')
    blog_root=Path(blog_root).resolve();ski_root=Path(ski_root).resolve();output=Path(output).resolve()
    require(output!=blog_root and blog_root not in output.parents and output!=ski_root and ski_root not in output.parents,'late model output must be outside source repositories')
    require(not output.exists(),'late model attempt already exists; no retry')
    require(prep.get('feature_contract')==FEATURE_CONTRACT,'explicit admitted legacy feature contract required')
    env=feature_environment()
    for item in source_pins:verify(item)
    original={str(item['path']):item['sha256'] for item in source_pins}
    acquisition=Path(preparation_path).parent/'acquisition'
    for rel,digest in prep['acquisition_files'].items():require(sha(Path(preparation_path).parent/rel)==digest,'prepared model input changed')
    script=Path(blog_root)/'pipelines/test_pipeline.py'
    required=['pipelines/test_pipeline.py','pipelines/alpine_snapshot.py','pipelines/alpine_feature_state.py','pipelines/alpine_publication_candidate.py','pipelines/alpine_prediction_quality.py','pipelines/config/alpine-daily-inputs.json','content/post/alpine/drafts/race-picks-simulation.R','content/post/shared/sport_params.R','content/post/shared/alpine_feature_state.R','content/post/shared/logging-utils.R','static/python/excel_to_hugo_multiple_sheets.py']
    require(all(str(Path(blog_root)/rel) in original for rel in required),'normal entrypoint/model/parameters/converter dependency pins incomplete')
    reviewed_preflight=None
    if prep.get('reviewed_identity_resources') is not None:
        require(str(Path(blog_root)/'pipelines/alpine_reviewed_identity.py') in original,'reviewed identity runtime dependency unpinned')
        reviewed_preflight=reviewed_pre_model_quality(acquisition,blog_root,source_pins)
    # Prevent the existing converter selector from silently creating/installing
    # an isolated uv environment. Operator must supply the admitted existing
    # Python/R PATH (the original selector then uses its existing fallback).
    require(shutil.which('uv') is None,'existing normal converter would create an isolated env; bind existing Python/R PATH before release')
    blog_revision=subprocess.check_output(['git','-C',str(blog_root),'rev-parse','HEAD'],text=True).strip()
    require(re.fullmatch('[0-9a-f]{40}',blog_revision),'exact original model source revision required')
    manifest=output/'normal-manifest.json';report=output/'normal-report.json'
    command=[sys.executable,'-B',str(script),'alpine-current-smoke','--blog-root',str(blog_root),
        '--ski-root',str(ski_root),'--ski-input-root',str(acquisition),'--ski-commit-sha',prep['accepted_data_revision'],
        '--logical-date',DAY,'--expected-season','2027','--n-simulations','10000',
        '--run-id','alpine-late-131604-20261218','--workspace-root',str(output/'normal-workspace'),
        '--report',str(report),'--manifest',str(manifest)]
    output.mkdir(parents=True)
    if reviewed_preflight is not None:write(output/'REVIEWED-IDENTITY-PREFLIGHT.json',reviewed_preflight)
    write(output/'MODEL-ATTEMPT.json',{'mode':MODE,'started_at':datetime.now(timezone.utc).isoformat(),'command':command,'preparation':pin(preparation_path),'source_pins':source_pins,'feature_contract':FEATURE_CONTRACT,'controlled_environment':env})
    result=command_runner(command,cwd=blog_root,env=env,check=False)
    require(result.returncode==0 and manifest.is_file() and report.is_file(),'normal model failed; no retry or publication')
    for path,digest in original.items():require(sha(path)==digest,'normal source changed during execution')
    for rel,digest in prep['acquisition_files'].items():require(sha(Path(preparation_path).parent/rel)==digest,'normal input changed during execution')
    require(read(report)['status']=='passed','normal current-smoke did not pass')
    feature_binding=validate_feature_binding(prep,read(manifest),output/'normal-workspace',source_pins)
    receipt={'schema_version':SCHEMA,'mode':MODE,'state':'ORIGINAL_NORMAL_COMMAND_COMPLETED',
        'preparation':pin(preparation_path),'normal_manifest':pin(manifest),'normal_report':pin(report),
        'command':command,'normal_model_commands':1,'normal_source_pins':source_pins,'model_blog_revision':blog_revision,
        'feature_binding':feature_binding,'controlled_environment':env}
    if reviewed_preflight is not None:receipt['reviewed_identity_preflight']=pin(output/'REVIEWED-IDENTITY-PREFLIGHT.json')
    write(output/'EXECUTION.json',receipt);return receipt


def build_candidate(*,execution_path,execution_sha256,normal_manifest_path,identity_path,preparation_path,source_json,normal_checks,output,clock):
    """Reuses normal checks, but publishes only a separate explicit late product."""
    require(re.fullmatch('[a-f0-9]{64}',execution_sha256) and sha(execution_path)==execution_sha256,'externally admitted execution digest differs')
    prep=read(preparation_path);require(prep['schema_version']==SCHEMA and prep['mode']==MODE and prep['state']=='INPUTS_PREPARED_NO_MODEL','bound late preparation required')
    require(prep['source_count']==prep['modeled_count']==62 and prep['as_issued'] is False and prep['excluded_from_prematch_evaluation'] is True,'full late field required')
    for rel,digest in prep['acquisition_files'].items():require(sha(Path(preparation_path).parent/rel)==digest,'prepared normal input changed')
    execution=read(execution_path)
    require(execution['schema_version']==SCHEMA and execution['mode']==MODE and execution['state']=='ORIGINAL_NORMAL_COMMAND_COMPLETED' and execution['normal_model_commands']==1,'original normal execution receipt required')
    require(execution['preparation']==pin(preparation_path) and execution['normal_manifest']==pin(normal_manifest_path),'normal execution bound to different source/output')
    for item in execution['normal_source_pins']:verify(item)
    manifest=read(normal_manifest_path)
    require(execution.get('controlled_environment',{}).get('NORDIC_ALPINE_FEATURE_MODE')=='legacy-classified' and not any(k in execution['controlled_environment'] for k in ('NORDIC_ALPINE_BUNDLE','NORDIC_ALPINE_BUNDLE_SHA256')),'execution feature environment differs')
    require(execution.get('feature_binding')==validate_feature_binding(prep,manifest,Path(execution_path).parent/'normal-workspace',execution['normal_source_pins']),'normal feature consumption receipt differs')
    require(manifest['code']['blog']['commit_sha']==execution['model_blog_revision'] and manifest['code']['ski']['commit_sha']==prep['accepted_data_revision'],'normal code/data revisions differ from admitted execution')
    require(manifest['schema_version']=='nordicnumbers.pipeline-run/v1' and manifest['pipeline_id']=='alpine_current_season_smoke','original normal model manifest required')
    # Transparent shape adapter ONLY for reusing the same normal quality gate.
    # It does not rewrite the actual manifest or claim ordinary shadow execution.
    view=copy.deepcopy(manifest);view['schema_version']='nordicnumbers.alpine-production-shadow/v1'
    logical_date,genders=normal_checks.require_passed_shadow(view)
    require(logical_date.isoformat()==DAY and genders==['ladies'],'only exact normal passed women scope')
    checks_file=Path(normal_checks.__file__).resolve()
    declared_sources={str(Path(x['path']).resolve()):x for x in execution['normal_source_pins']}
    require(str(checks_file) in declared_sources and sha(checks_file)==declared_sources[str(checks_file)]['sha256'],'normal quality module source not bound')
    verify(prep['published_field']);verify(prep['native_identity_source'])
    raw_identity=read(identity_path)['events']
    require(len(raw_identity)==1,'one exact late native field required')
    rebound=bind_native_field(prep['ordered_pdf_rows'],raw_identity[0]['source_participants'])
    require([p['FISCompetitorID'] for p in rebound]==[p['FISCompetitorID'] for p in prep['ordered_native_identity_rows']],'normal model identity order differs from published PDF')
    identity=normal_checks.validate_identity_report(identity_path,DAY)
    require(len(identity['events'])==1 and prep['normal_identity_receipt']==pin(identity_path),'normal identity quality differs')
    expected={str(x) for x in identity['events'][0]['modeled_ids']};require(len(expected)==62,'no partial modeled field')
    require(manifest['parameters']['n_simulations']==10000 and str(manifest['parameters']['random_seed'])=='20261218','normal MC/seed differs')
    generated=stamp(manifest['completed_at']);actual=stamp(clock)
    require(stamp(prep['prepared_at'])<=generated<=actual and generated>=stamp(prep['event']['earliest_phase_utc']),'actual late generation timestamp must be retained')
    document=read(source_json);semantic=normal_checks.validate_prediction_semantics(Path(source_json))
    declared=next((e for e in manifest['outputs'] if e['file']=='ladies_position_probabilities.json'),None)
    require(declared and declared['sha256']==sha(source_json) and declared['rows']==semantic['rows']==62 and declared['semantic_contract']=='passed','normal model output binding differs')
    index=document['headers'].index('ID');ids=[str(row[index]).removesuffix('.0') for row in document['rows']]
    require(len(ids)==62 and set(ids)==expected,'late JSON does not match full identified field')
    output=Path(output);require(not output.exists(),'late candidate exists; never replace first reconstruction');output.mkdir(parents=True)
    relative='data/'+NAMESPACE+'/ladies_position_probabilities.json';dest=output/relative;dest.parent.mkdir(parents=True);shutil.copyfile(source_json,dest)
    fragment='race-picks/fragments/20261218/alpine.md'
    no_history_disclosure=('One reviewed known identity has no rows in this accepted history snapshot; its forecast uses the unchanged normal no-history handling, without creating ratings or state.\n\n' if prep.get('reviewed_identity_resources') is not None else '')
    prose=('---\n'
        'title: "Alpine late reconstruction — December 18, 2026"\n'
        f'date: {generated.isoformat()}\n'
        'draft: false\nforecast_timing: LATE_RECONSTRUCTION\nas_issued: false\nexcluded_from_prematch_evaluation: true\n---\n\n'
        '## Alpine — late reconstruction\n\n'
        '**Reconstructed after the event; this was not issued before the race and is excluded from pre-race model-performance evaluation.**\n\n'
        f'Women’s St. Moritz Super G (FIS {NATIVE}), December 18. Generated {generated.isoformat()}. '
        'Uses the original published 62-person pre-race start list and a verified pre-event state snapshot; current result values were not predictors. '
        'Forecasts remain conditional on that published field; no actual start/finish certainty is implied.\n\n'
        '{{< alpine/datatable "'+NAMESPACE+'/ladies_position_probabilities" >}}\n\n'
        'Men’s Super G 131711 remains pending: it was removed from the latest accepted calendar while its start-list page persists; event status has not been certified.\n')
    if prep.get('reviewed_identity_resources') is not None:
        prose=prose.replace('{{< alpine/datatable',no_history_disclosure+'{{< alpine/datatable',1)
    f=output/fragment;f.parent.mkdir(parents=True,exist_ok=True);f.write_text(prose)
    metadata_path='data/'+NAMESPACE+'/reconstruction.json'
    public_event={k:prep['event'][k] for k in ['sex','native_id','race_date','discipline','earliest_phase_utc']}
    public_meta={'mode':MODE,'as_issued':False,'excluded_from_prematch_evaluation':True,'event':public_event,'generated_at':generated.isoformat(),'preparation_sha256':sha(preparation_path),'normal_model_sha256':sha(normal_manifest_path),'source_capture_was_late':True,'source_count':62,'modeled_count':62}
    if prep.get('reviewed_identity_resources') is not None:
        public_meta['identity_partition']={'history_matched':61,'reviewed_known_no_history':1,'unknown':0}
    meta_file=output/metadata_path;write(meta_file,public_meta)
    receipt={'schema_version':SCHEMA,'mode':MODE,'as_issued':False,'excluded_from_prematch_evaluation':True,'generated_at':generated.isoformat(),'candidate_created_at':actual.isoformat(),'execution_sha256':execution_sha256,'preparation':pin(preparation_path),'normal_manifest':pin(normal_manifest_path),'allowed_paths':[relative,fragment,metadata_path],'files':{relative:sha(dest),fragment:sha(f),metadata_path:sha(meta_file)},'published':False}
    write(output/'CANDIDATE.json',receipt);return receipt

def stage(candidate,repository,*,expected_head):
    """Local staging only. Existing publisher owns explicit CAS commit/push."""
    candidate=Path(candidate).resolve();repository=Path(repository).resolve();r=read(candidate/'CANDIDATE.json')
    require(r['mode']==MODE and r['as_issued'] is False and r['excluded_from_prematch_evaluation'] is True,'late mode seal missing')
    require(re.fullmatch('[a-f0-9]{40}',expected_head),'exact target main head required')
    head=subprocess.check_output(['git','-C',str(repository),'rev-parse','HEAD'],text=True).strip();require(head==expected_head,'publication base changed')
    allowed={'data/'+NAMESPACE+'/ladies_position_probabilities.json','data/'+NAMESPACE+'/reconstruction.json','race-picks/fragments/20261218/alpine.md'}
    require(set(r['allowed_paths'])==set(r['files'])==allowed,'late publication allowlist differs')
    for rel,digest in r['files'].items():require(sha(candidate/rel)==digest,'late artifact changed')
    require(not (repository/'data/alpine/drafts/race-picks/20261218').exists(),'accepted ordinary first forecast exists; no late replacement')
    occupied=[(repository/rel).exists() for rel in r['allowed_paths']]
    if any(occupied):
        require(all(occupied) and all(sha(repository/rel)==digest for rel,digest in r['files'].items()),'accepted Alpine content exists or partial late write; no overwrite')
        return r['allowed_paths']
    # Validate every destination first: never partially copy on an existing path.
    for rel in r['allowed_paths']:
        dest=repository/rel;require(not any(p.is_symlink() for p in [dest,*dest.parents]),'unsafe publication symlink')
    for rel in r['allowed_paths']:
        dest=repository/rel;dest.parent.mkdir(parents=True,exist_ok=True);shutil.copyfile(candidate/rel,dest)
    return r['allowed_paths']

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    commands=parser.add_subparsers(dest='command',required=True)
    p=commands.add_parser('prepare')
    p.add_argument('--request',type=Path,required=True);p.add_argument('--request-sha256',required=True);p.add_argument('--output',type=Path,required=True)
    p=commands.add_parser('execute-once')
    for name in ['preparation','blog-root','ski-root','source-pins','output']:p.add_argument('--'+name,type=Path,required=True)
    p.add_argument('--preparation-sha256',required=True);p.add_argument('--source-pins-sha256',required=True)
    p=commands.add_parser('candidate')
    for name in ['execution','normal-manifest','identity','preparation','source-json','output']:p.add_argument('--'+name,type=Path,required=True)
    p.add_argument('--execution-sha256',required=True,help='Independent digest from closed actual-run/root handoff; never derive from untrusted adjacent metadata')
    p=commands.add_parser('stage')
    p.add_argument('--candidate',type=Path,required=True);p.add_argument('--repository',type=Path,required=True);p.add_argument('--expected-head',required=True)
    args=parser.parse_args()
    if args.command=='prepare':prepare(args.request,args.request_sha256,args.output)
    elif args.command=='execute-once':
        require(sha(args.preparation)==args.preparation_sha256 and sha(args.source_pins)==args.source_pins_sha256,'operative numerical source/input binding differs')
        execute_once(args.preparation,blog_root=args.blog_root,ski_root=args.ski_root,source_pins=read(args.source_pins),output=args.output)
    elif args.command=='candidate':
        from pipelines import alpine_publication_candidate as normal_checks
        build_candidate(execution_path=args.execution,execution_sha256=args.execution_sha256,normal_manifest_path=args.normal_manifest,identity_path=args.identity,
            preparation_path=args.preparation,source_json=args.source_json,normal_checks=normal_checks,output=args.output,clock=datetime.now(timezone.utc).isoformat())
    else:stage(args.candidate,args.repository,expected_head=args.expected_head)
if __name__=='__main__':main()
