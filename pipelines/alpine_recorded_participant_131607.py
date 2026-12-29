"""One-event recorded-participant reconstruction. No acquisition or ID inference."""
from datetime import date, datetime, UTC
from pathlib import Path
import json, math, re, hashlib, os, stat, copy
import pandas as pd
from bs4 import BeautifulSoup

DAY = date(2026,12,22)
NAMESPACE = 'alpine/drafts/race-picks-retrospective/20261222'
SAFE = {'ID','FISCompetitorID','FisCode','Name','Nation','Year'}


def prepare(html, identity_rows, histories, output, *, expected_count=76):
    """Authority is a bound normal identity output, never a name-only suggestion."""
    # Preparation requires the separately pinned accepted Ski runtime on PYTHONPATH.
    from alpine_startlist_replay import parse_archived_results, build_startlist
    from alpine_results_identity import normalized_name
    participants, outcomes = parse_archived_results(html)
    # Compare against every source competitor link, so skipped/duplicate rows fail.
    source_rows = BeautifulSoup(html,'html.parser').select('a.table-row[href*="competitorid="]')
    if len(source_rows) != expected_count or len(participants) != expected_count:
        raise ValueError('complete recorded participant coverage required')
    authority = {}
    for row in identity_rows:
        native = str(row['fis_competitor_id'])
        canonical = str(row['canonical_athlete_id'])
        if row['sex'] != 'L' or not native.isdigit() or not canonical.isdigit() or native in authority:
            raise ValueError('invalid/duplicate accepted identity authority')
        authority[native] = row
    if set(authority) != {str(p['FISCompetitorID']) for p in participants}:
        raise ValueError('exact accepted identity field required')
    output = Path(output); output.mkdir(parents=True,exist_ok=True)
    prefixes = {}
    for sex in ('men','ladies'):
        frame = histories[sex].copy()
        dates = pd.to_datetime(frame['Date'],errors='raise')
        frame = frame.loc[dates < pd.Timestamp(DAY)].copy()
        if frame.empty or frame['ID'].isna().any():
            raise ValueError('required prior classified history missing')
        prefixes[sex] = frame
    # Match alpine_classified_history validation then the unchanged R Place!=0 filter.
    classified = {}
    for sex,frame in prefixes.items():
        if frame['Event'].isna().any(): raise ValueError('missing history Event')
        places = pd.to_numeric(frame['Place'],errors='raise')
        competitive = frame['Event'].ne('Offseason')
        if any(not math.isfinite(float(x)) or x < 1 or x != math.floor(x) for x in places[competitive]):
            raise ValueError('terminal/unknown competitive history')
        if 'result_status' in frame and frame.loc[competitive,'result_status'].ne('FINISHED').any():
            raise ValueError('nonclassified competitive history')
        classified[sex] = frame.loc[places.notna() & places.ne(0)]
    known = set(classified['ladies']['ID'].astype(str))
    query = []
    for p in participants:
        row = authority[str(p['FISCompetitorID'])]
        if str(p['FisCode']) != str(row['fis_code']) or normalized_name(p['Name']) != normalized_name(row['fis_name']):
            raise ValueError('accepted identity tuple mismatch')
        safe = {k:p.get(k,'') for k in SAFE}
        safe['ID'] = str(row['canonical_athlete_id'])
        safe['Name'] = row['canonical_name']
        safe['IdentityMatchMethod'] = 'accepted_normal_identity_receipt'
        safe['HistoryMatched'] = safe['ID'] in known
        query.append(safe)
    ids = [p['ID'] for p in query]
    if len(set(ids)) != expected_count:
        raise ValueError('canonical identity collision')
    # Stable canonical ordering prevents result order from becoming StartOrder/Bib.
    query.sort(key=lambda p:int(p['ID']))
    race = pd.Series({'Date':DAY.isoformat(),'Sex':'L','Distance':'Slalom','City':'Courchevel','Country':'FRA'})
    startlist = build_startlist(race,query,prefixes['ladies'],'Race1_Prob','recorded-participant-conditional')
    if len(startlist) != expected_count or set(startlist['ID'].astype(str)) != set(ids):
        raise ValueError('startlist field changed')
    for sex,frame in prefixes.items(): frame.to_csv(output/f'{sex}_chrono.csv',index=False)
    pd.DataFrame([race]).to_csv(output/'races.csv',index=False)
    startlist.to_csv(output/'startlist_races_ladies.csv',index=False)
    # Target outcomes never enter either query file or chronological prefixes.
    (output/'prediction-query.json').write_text(json.dumps(query,sort_keys=True,indent=2)+'\n')
    coverage = {'schema':'alpine-recorded-participant-conditional/v1','native':'131607','date':DAY.isoformat(),
        'cutoff_exclusive':DAY.isoformat(),'count':expected_count,'ids':sorted(ids),
        'no_prior_classified_history':[p['ID'] for p in query if not p['HistoryMatched']],
        'selection':'complete recorded participants; announced field unavailable',
        'outcomes_isolated':outcomes,'not_as_issued':True,'independent_validation':False}
    (output/'coverage-evidence.json').write_text(json.dumps(coverage,sort_keys=True,indent=2)+'\n')
    return coverage


def publish(repository, table, coverage, generated_at, model):
    """Validate full-field XLSX-derived table before exposing a retro fragment."""
    from pipelines.race_picks_aggregation import build_combined_post
    if model['feature_mode'] != 'legacy-classified' or type(model['simulations']) is not int or model['simulations'] < 1 or model['seed'] != 20260325:
        raise ValueError('bound unchanged model configuration required')
    for key in ('r_sha256','parameters_sha256'):
        if not re.fullmatch('[a-f0-9]{64}',model[key]): raise ValueError('model source hash required')
    headers,rows = table['headers'],table['rows']
    expected = ['Skier','ID','Nation','Sex','Participation','Win','Podium','Top-5','Top-10','Top-30']
    if headers != expected: raise ValueError('exact outcome-free prediction schema required')
    records = [dict(zip(headers,row,strict=True)) for row in rows]
    def canonical(value):
        if type(value) is int:
            if value < 1: raise ValueError('invalid canonical ID')
            return str(value)
        if type(value) is float:
            if not math.isfinite(value) or not value.is_integer() or not 1 <= value <= 9007199254740991: raise ValueError('unsafe/fractional canonical ID')
            return str(int(value))
        if type(value) is str and re.fullmatch('[1-9][0-9]*',value): return value
        raise ValueError('invalid canonical ID type or spelling')
    ids = [canonical(r['ID']) for r in records]
    if len(ids)!=coverage['count'] or len(set(ids))!=len(ids) or set(ids)!=set(coverage['ids']):
        raise ValueError('prediction field shrink or duplicate')
    for r in records:
        if r['Sex'] != 'L': raise ValueError('exact L event sex required')
        values = [float(r[k]) for k in ('Win','Podium','Top-5','Top-10','Top-30')]
        if not all(math.isfinite(x) and 0 <= x <= 100 for x in values) or values != sorted(values):
            raise ValueError('invalid full-field probability')
        if float(r['Participation']) != 100: raise ValueError('conditional full-field participation required')
    # XLSX percentages are rounded to 0.1, giving a known aggregate rounding bound.
    for column,cutoff in (('Win',1),('Podium',3),('Top-5',5),('Top-10',10),('Top-30',30)):
        if abs(sum(float(r[column]) for r in records)-100*min(cutoff,len(rows))) > len(rows)*.051:
            raise ValueError('invalid threshold probability mass')
    # Persist the validated canonical spelling, never an int-coerced input.
    table = copy.deepcopy(table)
    for row,actor in zip(table['rows'],ids,strict=True): row[1] = actor
    repo = Path(repository); data = repo/'data'/NAMESPACE;data.mkdir(parents=True,exist_ok=True)
    (data/'reconstruction.json').write_text(json.dumps({'schema':'alpine-retro-131607/v1','generated_at':generated_at.isoformat(),'model':model,'cutoff_exclusive':DAY.isoformat(),'recorded_field_count':coverage['count'],'not_as_issued':True,'selection_bias':'post-event recorded-participant membership; original announced field unavailable','independent_validation':False},indent=2)+'\n')
    (data/'ladies_position_probabilities.json').write_text(json.dumps(table,indent=2)+'\n')
    fragment=repo/'race-picks/fragments/20261222/alpine.md';fragment.parent.mkdir(parents=True,exist_ok=True)
    no_history=len(coverage['no_prior_classified_history'])
    fragment.write_text('---\ntitle: \"Alpine retrospective reconstruction for 2026-12-22\"\ndraft: false\n---\n\n## Alpine\n\n### Courchevel women’s slalom — retrospective conditional reconstruction\n\n'
        f'**Generated after the event on {generated_at.isoformat()}.** This is not an as-issued forecast. '
        f'All {coverage["count"]} recorded FIN/DNF/DNQ participants are included; the original announced field was unavailable. '
        'Recorded-field selection uses information available after the event and introduces selection bias. '
        'Target ranks, statuses, run qualification and outcomes are excluded from prediction inputs. '
        f'History cutoff: strictly before 2026-12-22. {no_history} entrants have no prior classified history and use the existing model’s newcomer law. '
        f'Model R SHA256 `{model["r_sha256"]}`; parameter SHA256 `{model["parameters_sha256"]}`; seed {model["seed"]}; {model["simulations"]} simulations; feature mode legacy-classified. '
        'This reconstruction is excluded from prospective scoring and is not independent model validation.\n\n'
        '{{< alpine/datatable "'+NAMESPACE+'/ladies_position_probabilities" >}}\n')
    return build_combined_post(repo,DAY,publication_time=generated_at,expected_sports=['alpine'])


def read_bound(path, *, expected_sha256, expected_bytes):
    """Single stable FD read. Only caller-bound named files; never a locator."""
    if not re.fullmatch('[a-f0-9]{64}',expected_sha256): raise ValueError('exact SHA256 required')
    fd=os.open(path,os.O_RDONLY|os.O_NOFOLLOW)
    try:
        before=os.fstat(fd)
        if not stat.S_ISREG(before.st_mode) or before.st_size!=expected_bytes: raise ValueError('bound input size/type mismatch')
        chunks=[];digest=hashlib.sha256();count=0
        while True:
            b=os.read(fd,min(1024*1024,expected_bytes-count+1))
            if not b:break
            count+=len(b)
            if count>expected_bytes: raise ValueError('input grew')
            digest.update(b);chunks.append(b)
        after=os.fstat(fd)
        if (before.st_dev,before.st_ino,before.st_size,before.st_mtime_ns,before.st_ctime_ns)!=(after.st_dev,after.st_ino,after.st_size,after.st_mtime_ns,after.st_ctime_ns): raise ValueError('bound FD drift')
        if count!=expected_bytes or digest.hexdigest()!=expected_sha256: raise ValueError('bound input digest mismatch')
        return b''.join(chunks)
    finally:os.close(fd)
