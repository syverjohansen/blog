"""Optional transport of existing weekly all-five matrices, never a new model."""
from __future__ import annotations
import argparse
import csv
import hashlib
import io
import json
import math
from datetime import date, datetime, timezone
from pathlib import Path
from urllib.parse import parse_qs, urlparse

PHASE = Path(__file__).with_name('cross_country_davos_phase_20261212.json')
HEADERS = ['Skier','ID','Nation','Sex','Participation','Win','Podium','Top-5','Top-10','Top-30']
TARGETS = ['Win','Podium','Top-5','Top-10','Top-30']
PLAN_FIELDS = ['sex','race_index','race_date','source_race_id','final_native_id','distance','technique','ms','output_file']


def digest(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def require(condition, message):
    if not condition:
        raise ValueError(message)


def iso(value):
    for fmt in ('%Y-%m-%d','%m/%d/%Y'):
        try:
            return datetime.strptime(value,fmt).date().isoformat()
        except ValueError:
            pass
    raise ValueError('invalid schedule date')


def rows(path):
    return list(csv.DictReader(io.StringIO(Path(path).read_text(encoding='utf-8-sig'))))


def load_authority(args):
    """Explicit future plans are separately reviewed inputs, never inferred IDs.

    The legacy command remains bound to its original Davos authority. The normal
    delivery command always supplies an exact, externally pinned phase plan.
    """
    explicit=getattr(args,'phase_authority',None)
    path=explicit or PHASE
    authority=json.loads(path.read_bytes())
    require(authority['logical_date']==args.logical_date,'unreviewed phase authority date')
    if explicit:
        expected=getattr(args,'phase_authority_sha256',None)
        require(isinstance(expected,str) and len(expected)==64 and digest(path)==expected,
                'independent phase authority pin differs')
        require(authority.get('schema_version')=='nordicnumbers.xc-weekend-phase-plan/v1',
                'unsupported phase plan schema')
        deadline=datetime.fromisoformat(authority['forecast_deadline_utc'].replace('Z','+00:00'))
        require(deadline.tzinfo is not None,'phase deadline needs timezone')
        sources=authority.get('sources',[])
        require(sources,'phase plan needs retained official source evidence')
        for source in sources:
            relative=Path(source['file'])
            require(not relative.is_absolute() and '..' not in relative.parts,'unsafe phase source path')
            url=urlparse(source['url'])
            require(url.scheme=='https' and url.hostname in ('fis-ski.com','www.fis-ski.com'),
                    'phase evidence must be official FIS source')
            require(digest(path.parent/relative)==source['sha256'],'phase source evidence changed')
        for family in authority['families']:
            require(type(family.get('model_compatible')) is bool,'phase compatibility must be explicit')
            start=datetime.fromisoformat(family['earliest_phase_utc'].replace('Z','+00:00'))
            require(start.tzinfo is not None and deadline<=start,'common deadline follows modeled phase')
    return authority


def validate_modeled_schedule(path, logical_date, authority):
    """Bind every modeled weekend row, including later days, before any fit."""
    fields=('sex','race_date','source_race_id','meeting','distance','technique','ms')
    expected=[]
    for event in rows(path):
        if iso(event['Date'])!=logical_date or event['Distance'] in ('Rel','Ts'):
            continue
        native=parse_qs(urlparse(event['Startlist']).query).get('raceid',[])
        require(len(native)==1,'ambiguous modeled source event')
        expected.append((event['Sex'],iso(event['Race_Date']),native[0],event['City'],
                         event['Distance'],event['Technique'],event['MS']))
    supplied=[tuple(str(event[k]) for k in fields) for event in authority.get('modeled_events',[])]
    require(expected and len(expected)==len(set(expected)) and sorted(expected)==sorted(supplied),
            'phase plan does not bind every modeled schedule row')
    for event in authority['modeled_events']:
        start=datetime.fromisoformat(event['earliest_phase_utc'].replace('Z','+00:00'))
        deadline=datetime.fromisoformat(authority['forecast_deadline_utc'].replace('Z','+00:00'))
        require(start.tzinfo is not None and deadline<=start,'modeled event precedes common deadline')


def select_plan(schedule, logical_date, authority):
    """Exact source schedule index and independently retained native family."""
    selected=[]
    for sex in ('M','L'):
        events=[r for r in schedule if r['Sex']==sex and iso(r['Date'])==logical_date
                and r['Distance'] not in ('Rel','Ts')]
        for index,event in enumerate(events,1):
            if iso(event['Race_Date']) != logical_date:
                continue  # e.g. Sunday's event remains a weekly output, not today's Race Picks.
            native=parse_qs(urlparse(event['Startlist']).query).get('raceid',[])
            families=[f for f in authority['families'] if f['sex']==sex and f['race_date']==logical_date
                      and native==[f['qualification_roster_native_id']]]
            if authority.get('schema_version')=='nordicnumbers.xc-weekend-phase-plan/v1':
                require(len(families)<=1,'ambiguous native phase family')
                if not families or not families[0]['model_compatible']:
                    continue  # Explicit pending transport; no invented family or model law.
            else:
                require(len(families)==1,'unsupported or ambiguous native phase family')
            f=families[0]
            require(event['City']==f['meeting'] and event['Distance']==f['distance']
                    and event['Technique']==f['technique'],'phase/schedule route mismatch')
            selected.append(dict(zip(PLAN_FIELDS,[sex,index,logical_date,native[0],f['final_native_id'],
                event['Distance'],event['Technique'],event['MS'],
                f"{f['final_native_id']}-{'men' if sex=='M' else 'ladies'}-position-probabilities.csv"])))
    if authority.get('schema_version')!='nordicnumbers.xc-weekend-phase-plan/v1':
        require(len(selected)==2 and {r['sex'] for r in selected}=={'M','L'},'both registered daily families required')
    return selected


def admission(args, output):
    # Reconstruct raw source claims and accepted eligibility independently on
    # every invocation; a green producer receipt alone is never admission.
    from pipelines.cross_country_participation_gate import validate_participation, inspect_runtime
    gate=validate_participation(bundle_report=args.bundle/'report.json',roster_root=args.roster,
        source_schedule=args.source_schedule,run_metadata=args.run_metadata,output=output,
        accepted_ski_repository=args.accepted_ski_repository)
    require(gate['status']=='participation_dependency_validated' and not gate['public_fantasy_blocked'],
            'participation dependency blocked')
    masks=inspect_runtime(args.runtime,args.bundle/'report.json')
    run=json.loads(args.run_metadata.read_bytes())
    require(run['logical_date']==args.logical_date,'logical date differs')
    require(type(run['n_simulations']) is int and run['n_simulations']>0,'invalid simulation count')
    authority=load_authority(args)
    if getattr(args,'phase_authority',None):
        validate_modeled_schedule(args.runtime/'weekends.csv',args.logical_date,authority)
    plan=select_plan(rows(args.runtime/'weekends.csv'),args.logical_date,authority)
    deadline=authority.get('forecast_deadline_utc')
    end=(datetime.fromisoformat(deadline.replace('Z','+00:00')) if deadline else
         min(datetime.fromisoformat(f['earliest_phase_utc'].replace('Z','+00:00')) for f in authority['families']))
    require(datetime.now(timezone.utc)<end, 'earliest modeled phase has started; no prematch candidate')
    return run,gate,masks,plan


def common_pins(args):
    files=[args.bundle/'report.json',args.run_metadata,
        args.source_schedule,args.runtime/'runtime_report.json',args.runtime/'weekends.csv',
        args.runtime/'startlist_weekend_men.csv',args.runtime/'startlist_weekend_ladies.csv',
        getattr(args,'phase_authority',None) or PHASE,
        Path(__file__).with_suffix('.R'),Path(__file__),
        Path(__file__).with_name('cross_country_weekend_shadow.py'),
        Path(__file__).parents[1]/'content/post/cross-country/drafts/weekly-picks-simulation.R']
    # The normal producer now loads a shared literal CSV reader. Bind that
    # code dependency for standalone prepare/finalize as well as delivery.
    model_source = files[-1]
    if 'content/post/shared/prediction_csv.R' in model_source.read_text():
        files.append(Path(__file__).parents[1]/'content/post/shared/prediction_csv.R')
    # All-official normal inputs need no social handoff. Admission independently
    # verifies the official source; absence is never turned into fake social proof.
    handoff=args.roster/'participation-handoff.json'
    if handoff.is_file(): files.append(handoff)
    return {str(p.resolve()):digest(p) for p in files}


def prepare(args):
    require(not args.output.exists(),'export preparation already exists')
    args.output.mkdir(parents=True)
    run,gate,masks,plan=admission(args,args.output/'participation-gate.json')
    require(plan,'no compatible daily phase; leave product pending')
    with (args.output/'plan.csv').open('w',newline='') as handle:
        writer=csv.DictWriter(handle,fieldnames=PLAN_FIELDS);writer.writeheader();writer.writerows(plan)
    receipt={'schema_version':'nordicnumbers.weekly-existing-race-export/v1','status':'prepared',
        'logical_date':args.logical_date,'n_simulations':run['n_simulations'],'random_seed':run['random_seed'],
        'inputs':common_pins(args),'plan_sha256':digest(args.output/'plan.csv'),
        'events':plan,'participation_masks':masks,'claim_partition':gate['facts'].get('claim_partition'),
        'created_at':datetime.now(timezone.utc).isoformat(),'model_calls':0,'publication':{'status':'disabled'}}
    (args.output/'preparation.json').write_text(json.dumps(receipt,indent=2)+'\n')
    return receipt


def validate_table(table, expected, event, n_mc):
    require(table and list(table[0])==HEADERS,'all-five export headers missing')
    ids=[r['ID'] for r in table]
    require(len(ids)==len(set(ids)) and set(ids)<=set(expected),'unexpected or duplicate export athlete')
    # Unknown participation is estimated by the unchanged weekly model, not
    # invented here. Known official/announced zero and one must be preserved.
    for ident,known in expected.items():
        if known==1:
            require(ident in ids,'known entrant missing from model pool')
        if known==0:
            require(ident not in ids,'known absent actor in model pool')
    totals=[0]*5
    for row in table:
        require(row['Sex']==event['sex'] and row['Skier'] and row['Nation'],'identity/sex missing')
        q=float(row['Participation'])/100
        require(math.isfinite(q) and 0<q<=1,'invalid participation estimate')
        if expected[row['ID']] is not None:
            require(q==expected[row['ID']],'known participation changed')
        values=[float(row[k])/100 for k in TARGETS]
        require(all(math.isfinite(v) and 0<=v<=1 for v in values) and values==sorted(values),'invalid coherent probabilities')
        counts=[v*n_mc for v in values]
        require(all(abs(c-round(c))<1e-7 for c in counts),'counts not on original MC lattice')
        for j,c in enumerate(counts):totals[j]+=round(c)
    require(totals==[min(k,len(table))*n_mc for k in (1,3,5,10,30)],'whole candidate-pool probability mass differs')
    return table


def finalize(args):
    before=json.loads((args.output/'preparation.json').read_bytes())
    require(before['status']=='prepared' and before['logical_date']==args.logical_date,'preparation mismatch')
    require(before['inputs']==common_pins(args) and before['plan_sha256']==digest(args.output/'plan.csv'),'prepared source changed')
    run,gate,masks,plan=admission(args,args.output/'participation-gate-after.json')
    require(plan==before['events'] and masks==before['participation_masks'],'consumed participation/phase changed')
    # Existing normal workbook/model manifest validation is also mandatory.
    from pipelines.cross_country_weekend_shadow import validate_weekend_shadow
    validate_weekend_shadow(runtime_dir=args.runtime,prediction_root=args.prediction_root,
        logical_date=date.fromisoformat(args.logical_date),n_simulations=run['n_simulations'],
        random_seed=run['random_seed'],report_path=args.output/'weekly-validation.json',
        validate_fantasy_inputs=False)
    require(not (args.output/'publication').exists(),'publication candidate already exists')
    tables=[]
    for event in plan:
        native=event['source_race_id'];sex=event['sex']
        expected={a['canonical_athlete_id']:next(e['probability'] for e in a['events'] if e['race_id']==native)
                  for a in masks['athletes'] if a['sex']==sex}
        path=args.export_root/event['output_file']
        table=validate_table(rows(path),expected,event,run['n_simulations'])
        tables.append((event,path,table))
    public=args.output/'publication';public.mkdir()
    partition=gate['facts'].get('claim_partition') or {}
    omitted=partition.get('certified_no_prediction_history_omissions',0)
    official=all(next(e for e in a['events'] if e['race_id']==event['source_race_id']).get('official',False)
                 for event in plan for a in masks['athletes'] if a['sex']==event['sex'])
    basis='official-startlists' if official else 'qualified-announcements-and-historical-participation'
    prose=('These forecasts are conditional on the independently validated official start lists.' if official else
        'These forecasts use qualified FantasyXC announcements plus the existing historical participation estimates where an announcement is unknown. They are conditional on the projected positive-participation candidate pool, not a confirmed full official start list.')
    fragment=['---', f'title: "Cross-country Race Picks for {args.logical_date}"',
        f'date: {args.logical_date}T00:00:00+00:00', 'draft: false',
        f'source_basis: "{basis}"', '---', '',
        f'## Cross-country — {args.logical_date}', '',
        prose, '',
        f'{omitted} known source claims lack eligible accepted prediction history and are omitted from the modeled field; they are not classified as DNS or assigned zero finish probabilities. Participation estimates are separate from the conditional finish probabilities.','']
    outputs=[]
    for event,path,table in tables:
        stem=event['output_file'].replace('.csv','.json')
        # Ordinary prediction JSON percentage units, with no rounding or renormalization.
        document={'headers':HEADERS,'rows':[[r[k] if k in HEADERS[:4] else float(r[k]) for k in HEADERS] for r in table]}
        target=public/stem;target.write_text(json.dumps(document,ensure_ascii=False,indent=2)+'\n')
        route=f"{event['distance']} {event['technique']}"
        fragment += [f"### {'Men' if event['sex']=='M' else 'Women'} — {route}",'',
            f"Native final {event['final_native_id']}; roster source {event['source_race_id']}. {len(table)} modeled candidates; {run['n_simulations']} simulations.",'',
            '{{< cross-country/datatable "cross-country/drafts/race-picks/'+args.logical_date.replace('-','')+'/'+stem.removesuffix('.json')+'" >}}','']
        outputs.append({'event':event,'csv_sha256':digest(path),'json_file':stem,'json_sha256':digest(target),'rows':len(table)})
    fragment_name='cross-country-individual.md'
    (public/fragment_name).write_text('\n'.join(fragment)+'\n')
    receipt={**before,'status':'validated_publication_candidate','outputs':outputs,
        'completed_at':datetime.now(timezone.utc).isoformat(),'model_calls':0,
        'semantics':'conditional projected q>0 pool; participation not multiplied into finish probabilities',
        'publication':{'status':'candidate_only_no_remote_write',
            'fragment_file':fragment_name,
            'fragment_destination':'race-picks/fragments/'+args.logical_date.replace('-','')+'/'+fragment_name}}
    (args.output/'completion.json').write_text(json.dumps(receipt,indent=2)+'\n')
    return receipt


def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('command',choices=['prepare','finalize'])
    for key in ('bundle','roster','source-schedule','run-metadata','runtime','accepted-ski-repository','output'):
        p.add_argument('--'+key,type=Path,required=True)
    p.add_argument('--logical-date',required=True)
    p.add_argument('--phase-authority',type=Path)
    p.add_argument('--phase-authority-sha256')
    p.add_argument('--prediction-root',type=Path);p.add_argument('--export-root',type=Path)
    a=p.parse_args()
    if a.command=='finalize':require(a.prediction_root and a.export_root,'finalize needs model and export roots')
    (prepare if a.command=='prepare' else finalize)(a)

if __name__=='__main__':main()
