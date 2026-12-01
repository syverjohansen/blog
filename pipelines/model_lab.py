"""Internal synthetic-only model lab. No real backend or public output is enabled."""
from __future__ import annotations
import argparse
import copy
import hashlib
import json
import math
import os
import subprocess
import time
from datetime import date, datetime, timezone
from pathlib import Path
from statistics import mean
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
SOURCE = 'content/post/cross-country/drafts/race-picks-simulation.R'
PARAMETERS = 'content/post/shared/sport_params.R'
ADAPTER = ROOT / 'pipelines/model_lab_adapter.R'
MANIFEST = ROOT / 'internal/model_lab/experiment.json'
ARMS = ('legacy', 'no_extra_adjustment')
ROLES = ('selection', 'calibration', 'final')
IDS = tuple(f'synthetic:athlete:{i:02}' for i in range(1, 9))

class LabError(ValueError):
    pass

class RealExecutionDisabled(LabError):
    pass

def canonical(value: Any) -> bytes:
    return json.dumps(value, sort_keys=True, separators=(',', ':'), allow_nan=False).encode()

def digest(value: Any) -> str:
    return hashlib.sha256(canonical(value)).hexdigest()

def file_hash(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()

def write(path: Path, value: Any) -> None:
    path.write_text(json.dumps(value, indent=2, allow_nan=False) + '\n')

def require(value: bool, reason: str) -> None:
    if not value:
        raise LabError(reason)

def exact(value: dict, keys: set[str], label: str) -> None:
    require(isinstance(value, dict) and set(value) == keys, f'{label}: unexpected/missing fields')

def validate_manifest(m: dict, root: Path = ROOT) -> None:
    exact(m, {'schema_version','experiment_id','visibility','source_revision','source_sha256','parameter_sha256','adapter','scope','variants','fit_policy','windows','simulation','metrics','automatic_adoption','registration'}, 'manifest')
    require(m['schema_version'] == 'nordicnumbers.internal-model-lab/fixture-v1' and m['visibility'] == 'internal_only', 'Internal fixture schema only')
    require(m['experiment_id'] == 'synthetic-condition-mean-ablation-v1', 'Narrow experiment identity required')
    require(m['adapter'] == 'production-xc-declarations-v1', 'No implemented model adapter selected')
    require(m['scope'] == {'sport':'cross-country','sex':'men','race_type':'Distance_F_Ind'}, 'Cohort changed')
    require(m['variants'] == [{'id':'legacy','condition_mean_adjustment':'current_gated'}, {'id':'no_extra_adjustment','condition_mean_adjustment':'none'}], 'Arms may differ only in condition mean toggle; no weights/features')
    require(m['fit_policy'] == {'features':'production_automatic_training_only','coefficients':'production_gam_fit','hyperparameters':'source_fixed_shared_no_search','calibration':'identity'}, 'Automatic training-only procedure required')
    require(m['automatic_adoption'] is False and m['registration'] == 'synthetic_fixture_only_not_real_approval', 'No adoption or asserted real approval')
    require(m['metrics'] == 'paired-event-macro-binary-v1', 'Metric normalization changed')
    exact(m['windows'], {'training', *ROLES}, 'windows')
    previous = None
    for role in ('training', *ROLES):
        w = m['windows'][role]; exact(w, {'start','end'}, role)
        start, end = date.fromisoformat(w['start']), date.fromisoformat(w['end'])
        require(start <= end and (previous is None or previous < start), 'Overlapping/unordered splits')
        previous = end
    exact(m['simulation'], {'n','fit_seed','event_seed'}, 'simulation')
    require(type(m['simulation']['n']) is int and 1 <= m['simulation']['n'] <= 128, 'Bounded fixture N required')
    require(all(type(m['simulation'][k]) is int and 0 <= m['simulation'][k] < 2**31 for k in ('fit_seed','event_seed')), 'Invalid shared seeds')
    for relative, key in ((SOURCE,'source_sha256'), (PARAMETERS,'parameter_sha256')):
        require(file_hash(root / relative) == m[key], f'Source/config hash mismatch: {relative}')
        try:
            pinned = subprocess.check_output(['git','show',f"{m['source_revision']}:{relative}"], cwd=root, stderr=subprocess.PIPE)
        except subprocess.CalledProcessError as exc:
            raise LabError('Source revision not available') from exc
        require(hashlib.sha256(pinned).hexdigest() == m[key], 'Source revision/blob mismatch')


def synthetic_fixture() -> dict:
    """Generated small evidence, never downloaded/real athlete data."""
    history = []
    for race in range(1, 13):
        for i, athlete in enumerate(IDS):
            # Valid race permutations with varying within-period performance.
            order = list(range(8)) if race <= 6 else list(reversed(range(8)))
            if race % 3 == 0:
                order[0], order[1] = order[1], order[0]
                order[6], order[7] = order[7], order[6]
            place = order.index(i) + 1
            day = date(2019, 1, race)
            skill = 1600 - place*20 + math.sin(race+i)*7
            row = dict(ID=athlete,Date=str(day),available_at=f'{day}T20:00:00Z',Season=2019,Race=race,
                event_id=f'synthetic:history:{race}',Distance='10',Technique='F',MS=0,City='Synthetic',Place=place,
                Period=1 if race <= 6 else 2,AltitudeCategory=1 if race <= 6 else 0)
            for j, name in enumerate(('Pelo','Distance_Pelo','Distance_C_Pelo','Distance_F_Pelo','Sprint_Pelo','Sprint_C_Pelo','Sprint_F_Pelo','Classic_Pelo','Freestyle_Pelo')):
                row[name] = skill + math.cos(race*(j+1)+i)*10
            history.append(row)
    events = []
    for role, year in zip(ROLES, (2020,2021,2022)):
        events.append(dict(event_id=f'synthetic:{role}',source_namespace='synthetic',source_event_id=role,stage='final',
            target='unconditional_declared_entrants_top_k',role=role,date=f'{year}-02-01',cutoff_at=f'{year}-01-31T23:00:00Z',
            scheduled_start_at=f'{year}-02-01T10:00:00Z',actual_start_at=f'{year}-02-01T10:00:00Z',
            athlete_ids=list(IDS),elevation=1500,period=1,
            roster_receipt={'kind':'synthetic_fixture','observed_at':f'{year}-01-31T22:00:00Z','ordered_roster_sha256':digest(list(IDS))},
            retention_receipt={'kind':'synthetic_fixture_not_independent_real_evidence','artifact_sha256':digest(list(IDS))},
            feature_receipt={'kind':'synthetic_as_of_period_and_elevation','available_at':f'{year}-01-31T21:00:00Z'}))
    outcomes = {e['event_id']:[{'athlete_id':athlete,'Place':i+1 if i<7 else None,'Status':'FINISHED' if i<7 else 'DNS'} for i,athlete in enumerate(IDS)] for e in events}
    result = {'kind':'synthetic_fixture_only','history':history,'events':events,'outcomes':outcomes,
        'rating_state_provenance':{'status':'synthetic_inputs_not_causal_real_ratings'},'input_receipt':{}}
    result['input_receipt'] = {k+'_sha256':digest(result[k]) for k in ('history','events','outcomes')}
    return result


def utc(text: str) -> datetime:
    require(isinstance(text, str) and text.endswith('Z'), 'Explicit UTC availability required')
    return datetime.fromisoformat(text[:-1]+'+00:00')

def validate_fixture(data: dict, m: dict) -> None:
    exact(data, {'kind','history','events','outcomes','rating_state_provenance','input_receipt'}, 'fixture')
    require(data['kind'] == 'synthetic_fixture_only' and data['rating_state_provenance'] == {'status':'synthetic_inputs_not_causal_real_ratings'}, 'No real/causal eligibility claim')
    require(data['input_receipt'] == {k+'_sha256':digest(data[k]) for k in ('history','events','outcomes')}, 'Input artifact hash mismatch')
    require(len(data['history']) == 96, 'Frozen tiny automatic fit cohort required')
    seen = set()
    train = m['windows']['training']
    for row in data['history']:
        require(row['ID'] in IDS and row['Technique']=='F' and row['MS']==0 and row['Distance']=='10', 'Training schema/cohort mismatch')
        require(set(row) == {'ID','Date','available_at','Season','Race','event_id','Distance','Technique','MS','City','Place','Period','AltitudeCategory','Pelo','Distance_Pelo','Distance_C_Pelo','Distance_F_Pelo','Sprint_Pelo','Sprint_C_Pelo','Sprint_F_Pelo','Classic_Pelo','Freestyle_Pelo'}, 'Unexpected training fields (including labels/results in features)')
        require(train['start'] <= row['Date'] <= train['end'], 'Training label outside split')
        available = utc(row['available_at'])
        require(date.fromisoformat(row['Date']) <= available.date() <= date.fromisoformat(train['end']), 'Leaking/contradictory training label availability')
        require((row['event_id'],row['ID']) not in seen, 'Duplicate training key'); seen.add((row['event_id'],row['ID']))
        require(type(row['Season']) is int and row['Season']==2019 and type(row['Race']) is int and 1<=row['Race']<=12 and row['event_id']==f"synthetic:history:{row['Race']}" and row['Date']==f"2019-01-{row['Race']:02}" and row['City']=='Synthetic', 'Synthetic event source schema changed')
        require(type(row['Place']) is int and 1 <= row['Place'] <= 8, 'Invalid synthetic label')
        require(type(row['Period']) is int and row['Period'] in (1,2) and type(row['AltitudeCategory']) is int and row['AltitudeCategory'] in (0,1), 'Invalid as-of condition schema')
        require(all(type(row[k]) in (int,float) and math.isfinite(row[k]) for k in row if k.endswith('Pelo') or k=='Pelo'), 'Invalid numeric feature schema')
    groups={}
    for row in data['history']:groups.setdefault(row['event_id'],[]).append(row)
    require(len(groups)==12 and all(len(v)==8 and {r['ID'] for r in v}==set(IDS) and {r['Place'] for r in v}==set(range(1,9)) for v in groups.values()), 'Training event/cohort cardinality changed')
    require(len(data['events'])==3 and [e['role'] for e in data['events']]==list(ROLES), 'Complete frozen event registry required')
    require(len({e['event_id'] for e in data['events']})==3 and set(data['outcomes'])=={e['event_id'] for e in data['events']}, 'Duplicate/missing event outcomes')
    for event in data['events']:
        exact(event, {'event_id','source_namespace','source_event_id','stage','target','role','date','cutoff_at','scheduled_start_at','actual_start_at','athlete_ids','elevation','period','roster_receipt','retention_receipt','feature_receipt'}, 'event')
        require(event['event_id']==f"synthetic:{event['role']}" and event['source_namespace']=='synthetic' and event['source_event_id']==event['role'] and event['stage']=='final' and event['target']=='unconditional_declared_entrants_top_k', 'Event identity/target changed')
        window=m['windows'][event['role']]
        require(window['start'] <= event['date'] <= window['end'], 'Event outside chronological split')
        require(event['athlete_ids']==list(IDS), 'Locked cohort or participant order changed')
        cutoff=utc(event['cutoff_at'])
        require(utc(event['scheduled_start_at']).date()==date.fromisoformat(event['date']), 'Invalid schedule evidence')
        require(cutoff < utc(event['actual_start_at']) and date.fromisoformat(event['date'])==utc(event['actual_start_at']).date(), 'Cutoff/start evidence mismatch')
        require(event['roster_receipt']=={'kind':'synthetic_fixture','observed_at':event['roster_receipt'].get('observed_at'),'ordered_roster_sha256':digest(list(IDS))}, 'Roster receipt mismatch')
        require(utc(event['roster_receipt']['observed_at']) <= cutoff, 'Roster observed after cutoff')
        require(event['retention_receipt']=={'kind':'synthetic_fixture_not_independent_real_evidence','artifact_sha256':digest(list(IDS))}, 'Missing/invalid retention evidence')
        require(type(event['elevation']) in (int,float) and math.isfinite(event['elevation']) and type(event['period']) is int and event['period'] in (1,2), 'Invalid event conditions')
        exact(event['feature_receipt'],{'kind','available_at'},'feature receipt')
        require(event['feature_receipt']['kind']=='synthetic_as_of_period_and_elevation' and utc(event['feature_receipt']['available_at']) <= cutoff, 'Feature available after cutoff')
        require(all(utc(row['available_at']) < cutoff and row['Date'] < event['date'] for row in data['history']), 'Inference history leaks past cutoff')
        validate_outcomes(data['outcomes'][event['event_id']], event['athlete_ids'])


def validate_outcomes(rows: list[dict], ids: list[str]) -> dict[str, float]:
    require(len(rows)==len(ids) and {r['athlete_id'] for r in rows}==set(ids), 'Outcome cohort changed')
    targets={}
    for row in rows:
        exact(row, {'athlete_id','Place','Status'}, 'outcome')
        place=row['Place'];status=row['Status']
        require(status in ('FINISHED','DNS','DNF','DSQ','UNKNOWN'), 'Unknown status schema')
        classified=type(place) is int and place>0
        loss=status in ('DNS','DNF','DSQ')
        require(not(classified and loss), 'Contradictory nonfinish and classified place')
        require(classified or loss, 'Unknown unresolved outcome; never infer DNS')
        targets[row['athlete_id']]=place if classified else math.inf
    require(sum(p==1 for p in targets.values())==1 and sum(p<=3 for p in targets.values())==3, 'Complete official win/podium target required')
    return targets

class ProductionAdapter:
    def __init__(self, m: dict, output: Path):
        self.m,self.output=m,output
        self.adapter_sha256=file_hash(ADAPTER);self.runner_sha256=file_hash(Path(__file__))
    def _call(self, operation: str, label: str, **fields: Any) -> dict:
        request={'mode':'synthetic_fixture','operation':operation,'production_source':str(ROOT/SOURCE),'parameter_source':str(ROOT/PARAMETERS),**fields}
        require(file_hash(ADAPTER)==self.adapter_sha256 and file_hash(Path(__file__))==self.runner_sha256, 'Adapter/runner code changed during run')
        require(file_hash(ROOT/SOURCE)==self.m['source_sha256'] and file_hash(ROOT/PARAMETERS)==self.m['parameter_sha256'], 'Source/config changed during run')
        path=self.output/f'{label}.request.json';result=self.output/f'{label}.response.json'
        require(not path.exists() and not result.exists(), 'Stage artifact would overwrite earlier evidence')
        write(path,request)
        started=time.monotonic()
        environment={**os.environ,**{key:'1' for key in ('OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS')}}
        completed=subprocess.run(['Rscript','--vanilla',str(ADAPTER),str(path),str(result)],capture_output=True,text=True,timeout=20,env=environment)
        (self.output/f'{label}.stdout.txt').write_text(completed.stdout)
        (self.output/f'{label}.stderr.txt').write_text(completed.stderr)
        require(file_hash(ADAPTER)==self.adapter_sha256 and file_hash(Path(__file__))==self.runner_sha256 and file_hash(ROOT/SOURCE)==self.m['source_sha256'] and file_hash(ROOT/PARAMETERS)==self.m['parameter_sha256'], 'Execution source changed during adapter call')
        require(completed.returncode==0, f'Production {operation} failed: {completed.stderr[-1200:]}')
        answer=json.loads(result.read_text());answer.update(adapter_wall_ms=(time.monotonic()-started)*1000,adapter_code_sha256=file_hash(ADAPTER),request_path=str(path),response_path=str(result),request_sha256=file_hash(path),response_sha256=file_hash(result))
        return answer
    def select(self, arm: str) -> dict:
        return self._call('select',f'{arm}-settings')
    def fit(self, arm: str, data: dict) -> dict:
        model=self.output/f'{arm}-model.rds'
        answer=self._call('fit',f'{arm}-fit',history=data['history'],train_end=self.m['windows']['training']['end'],seed=self.m['simulation']['fit_seed'],model_output=str(model),source_sha256=self.m['source_sha256'],parameter_sha256=self.m['parameter_sha256'],training_sha256=digest(data['history']))
        answer.update(model_path=str(model),model_sha256=file_hash(model),training_sha256=digest(data['history']),source_sha256=self.m['source_sha256'],parameter_sha256=self.m['parameter_sha256'],
            split_receipt={'role':'training','window':self.m['windows']['training'],'rowset_sha256':digest(data['history']),'max_label_available_at':max(r['available_at'] for r in data['history']),'kind':'synthetic_not_independently_authenticated'},
            learned_features_sha256=digest(answer['selected_features']),coefficients_sha256=digest(answer['coefficients']),procedure_sha256=digest(answer['recipe']['functions']))
        return answer
    def forecast(self, arm: str, fit: dict, data: dict, event: dict, index: int) -> dict:
        checked_model(fit,self.m,data)
        inputs={k:v for k,v in event.items() if k not in ('roster_receipt','retention_receipt','feature_receipt')}
        inputs['cutoff_date']=utc(event['cutoff_at']).date().isoformat()
        return self._call('forecast',f'{arm}-{event["role"]}',history=data['history'],model_input=fit['model_path'],event=inputs,variant=arm,
            source_sha256=self.m['source_sha256'],parameter_sha256=self.m['parameter_sha256'],training_sha256=digest(data['history']),n_simulations=self.m['simulation']['n'],seed=self.m['simulation']['event_seed']+index,expected_features=fit['selected_features'],expected_coefficients=fit['coefficients'])

def checked_model(fit: dict, m: dict, data: dict) -> None:
    require(file_hash(Path(fit['model_path']))==fit['model_sha256'], 'Fitted model artifact hash mismatch')
    require(file_hash(Path(fit['response_path']))==fit['response_sha256'] and file_hash(Path(fit['request_path']))==fit['request_sha256'], 'Fit transcript artifact changed')
    raw=json.loads(Path(fit['response_path']).read_text())
    require(raw['selected_features']==fit['selected_features'] and raw['coefficients']==fit['coefficients'], 'Learned feature/weight receipt differs from actual fit')
    require(fit['learned_features_sha256']==digest(fit['selected_features']) and fit['coefficients_sha256']==digest(fit['coefficients']) and raw['recipe']==fit['recipe'], 'Fit metadata integrity mismatch')
    require(fit['training_sha256']==digest(data['history']) and fit['source_sha256']==m['source_sha256'] and fit['parameter_sha256']==m['parameter_sha256'], 'Fitted model input/source/split mismatch')


def validate_forecast(result: dict, event: dict, n: int) -> dict[str, dict]:
    require(type(n) is int and 1<=n<=128 and result.get('n_simulations')==n, 'Simulation estimator/N changed')
    predictions=result['predictions'];counts=result['counts'];ids=event['athlete_ids']
    require(len(predictions)==len(counts)==len(ids) and {r['athlete_id'] for r in predictions}=={r['athlete_id'] for r in counts}==set(ids), 'Forecast dropped/changed cohort')
    p={r['athlete_id']:r for r in predictions};c={r['athlete_id']:r for r in counts}
    require(len(p)==len(c)==len(ids), 'Duplicate forecast key')
    for athlete in ids:
        previous=0
        for k in (1,3,5,10,30):
            value=c[athlete][f'top_{k}'];prob=p[athlete][f'prob_top_{k}']
            require(type(value) is int and previous<=value<=n, 'Invalid/non-nested raw rank counts')
            require(type(prob) in (int,float) and math.isfinite(prob) and abs(prob-value/n)<1e-12, 'Probability/count mismatch')
            previous=value
    for k in (1,3,5,10,30):
        require(sum(c[a][f'top_{k}'] for a in ids)==min(k,len(ids))*n, 'Joint rank coverage/coherence failure')
    return p

def event_metrics(result: dict, event: dict, outcomes: list[dict]) -> dict:
    p=validate_forecast(result,event,result['n_simulations']);targets=validate_outcomes(outcomes,event['athlete_ids']);metrics={}
    for k in (1,3):
        pairs=[(p[a][f'prob_top_{k}'],float(targets[a]<=k)) for a in event['athlete_ids']]
        metrics[f'brier_{k}']=mean((v-y)**2 for v,y in pairs)
        clipped=[(max(1e-7,min(1-1e-7,v)),y) for v,y in pairs]
        metrics[f'logloss_{k}']=mean(-y*math.log(v)-(1-y)*math.log(1-v) for v,y in clipped)
        bins=[[] for _ in range(10)]
        for v,y in pairs:bins[max(0,min(9,math.ceil(v*10)-1))].append((v,y))
        metrics[f'ece_{k}']=sum(abs(sum(v-y for v,y in bucket)) for bucket in bins)/len(pairs)
        metrics[f'brier_sum_{k}']=metrics[f'brier_{k}']*len(pairs)
    errors=[]
    for i,a in enumerate(event['athlete_ids']):
        for b in event['athlete_ids'][i+1:]:
            if math.isfinite(targets[a]) and math.isfinite(targets[b]) and targets[a]!=targets[b]:
                difference=p[a]['prob_top_3']-p[b]['prob_top_3']
                errors.append(.5 if difference==0 else float(difference*(targets[b]-targets[a])<0))
    metrics.update(ranking_pair_error=mean(errors) if errors else None,n_pairs=len(errors),n_entries=len(p),n_unresolved=0,n_unknown_status=sum(r['Status']=='UNKNOWN' for r in outcomes),n_classified=sum(math.isfinite(v) for v in targets.values()),n_known_nonfinish=sum(r['Status'] in ('DNS','DNF','DSQ') for r in outcomes),winner_coverage=1,podium_coverage=1)
    return metrics


def real_registration_gate(path: Path) -> None:
    # Source-owned reviewed allowlist, never a caller's approved=true or trust-key.
    registration=json.loads(path.read_text())
    registry=json.loads((ROOT/'internal/model_lab/approved_registrations.json').read_text())
    require(isinstance(registry,dict) and set(registry)=={'schema_version','approved'} and registry['schema_version']=='nordicnumbers.internal-model-lab/approval-registry-v1' and isinstance(registry['approved'],list), 'Approval registry schema invalid')
    require(isinstance(registration,dict) and 'approved' not in registration, 'A self-asserted approval boolean is not an independent registration')
    if digest(registration) not in registry['approved']:
        raise RealExecutionDisabled('No independently reviewed registration in source-owned approval registry; real execution disabled')
    raise RealExecutionDisabled('Registration is necessary but insufficient: real data/availability/retention/fit adapters are not enabled in this version')

def output_directory(path: Path) -> Path:
    path=path.resolve()
    require(not path.exists(), 'Output must be a new immutable directory')
    for parent in (path,*path.parents):
        if (parent/'.git').exists():
            parts=path.relative_to(parent).parts
            require(bool(parts) and parts[0] in ('research','evaluation'), 'Internal artifacts cannot enter source/publication trees')
            break
    path.mkdir(parents=True)
    return path

_DEFAULT=object()
def run_fixture(m: dict, output: Path, *, data: dict | None=None, adapter: Any=_DEFAULT) -> dict:
    out=output_directory(output);data=synthetic_fixture() if data is None else copy.deepcopy(data)
    try:manifest_sha=digest(m)
    except (TypeError,ValueError):manifest_sha=hashlib.sha256(json.dumps(m,sort_keys=True,default=str,allow_nan=True).encode()).hexdigest()
    ledger=[];terminal={};active=set();report={'schema_version':'nordicnumbers.internal-model-lab/report-v1','experiment_id':m.get('experiment_id') if isinstance(m,dict) and isinstance(m.get('experiment_id'),str) else None,'kind':'synthetic_fixture_only_not_model_accuracy','automatic_adoption':False,'public_summary':None,'metrics':None,'status':'blocked'}
    def record(stage: str, status: str, arm: str | None=None, event: str | None=None, **extra: Any) -> None:
        item={'sequence':len(ledger)+1,'manifest_sha256':manifest_sha,'stage':stage,'status':status,'variant_id':arm,'event_id':event,'recorded_at':datetime.now(timezone.utc).isoformat(),**extra}
        ledger.append(item)
        key=(stage,arm,event)
        if status=='started':active.add(key)
        elif status in ('completed','failed','blocked'):active.discard(key)
        with (out/'attempts.jsonl').open('a') as stream:stream.write(json.dumps(item,allow_nan=False)+'\n')
        if stage=='forecast' and status in ('completed','failed','blocked'):terminal[(arm,event)]=status
    record('preflight','started')
    try:
        validate_manifest(m);validate_fixture(data,m)
        require(adapter is not None, 'No implemented adapter; no research optimizer fallback')
        adapter=ProductionAdapter(m,out) if adapter is _DEFAULT else adapter
        write(out/'experiment.json',m);write(out/'input-receipt.json',data['input_receipt']);write(out/'fixture.json',data)
        report['code_pins']={'source_revision':m['source_revision'],'production_sha256':m['source_sha256'],'parameters_sha256':m['parameter_sha256'],'adapter_sha256':file_hash(ADAPTER),'runner_sha256':file_hash(Path(__file__))}
        record('preflight','completed',input_receipt_sha256=digest(data['input_receipt']))
        fits={};selections={};forecasts={}
        for arm in ARMS:
            record('selection','started',arm);selection=adapter.select(arm);selections[arm]=selection
            require(selection['policy']=='production-fixed-shared-no-search', 'Undeclared tuning')
            write(out/f'{arm}-selection-receipt.json',{'policy':selection['policy'],'kind':'fixed_shared_source_settings_not_historical_tuning_proof','source_revision':m['source_revision'],'recipe_sha256':digest(selection['recipe']),'inner_tuning_fits':0})
            record('selection','completed',arm,receipt_sha256=file_hash(out/f'{arm}-selection-receipt.json'),policy=selection['policy'])
            record('fit','started',arm);fit=adapter.fit(arm,data);checked_model(fit,m,data);fits[arm]=fit
            write(out/f'{arm}-fit-receipt.json',fit)
            record('fit','completed',arm,receipt_sha256=digest(fit),training_rowset_sha256=digest(data['history']),max_label_available_at=max(r['available_at'] for r in data['history']),model_sha256=fit['model_sha256'])
        require(selections[ARMS[0]]['recipe']==selections[ARMS[1]]['recipe'], 'Per-arm recipe/settings changed')
        for key in ('selected_features','coefficients','coefficient_names','training_rows','recipe'):
            require(fits[ARMS[0]][key]==fits[ARMS[1]][key], f'Learned fits differ outside allowed toggle: {key}')
        for arm in ARMS:
            record('calibration','started',arm)
            calibration={'method':'identity_frozen_no_fit','split':m['windows']['calibration'],'events_sha256':digest([e['event_id'] for e in data['events'] if e['role']=='calibration']),'artifact_sha256':digest({'method':'identity'}),'final_outcomes_used_for_fit':False}
            write(out/f'{arm}-calibration-receipt.json',calibration)
            record('calibration','completed',arm,receipt_sha256=digest(calibration))
            for index,event in enumerate(data['events']):
                record('forecast','started',arm,event['event_id'],role=event['role'],ordered_roster_sha256=digest(event['athlete_ids']),cutoff_at=event['cutoff_at'],fit_receipt_sha256=digest(fits[arm]),fitted_artifact_sha256=fits[arm]['model_sha256'],input_receipt_sha256=digest(data['input_receipt']),feature_receipt_sha256=digest(event['feature_receipt']),retention_receipt_sha256=digest(event['retention_receipt']),calibration_receipt_sha256=digest(calibration))
                try:
                    predicted=adapter.forecast(arm,fits[arm],data,event,index)
                    validate_forecast(predicted,event,m['simulation']['n'])
                except Exception as exc:
                    record('forecast','failed',arm,event['event_id'],reason=str(exc));raise
                forecasts[(arm,event['event_id'])]=predicted
                record('forecast','completed',arm,event['event_id'],artifact_sha256=digest(predicted),inference_wall_ms=predicted['adapter_wall_ms'])
        paired=[]
        for event in data['events']:
            baseline=forecasts[(ARMS[0],event['event_id'])];candidate=forecasts[(ARMS[1],event['event_id'])]
            require(baseline['base_distributions']==candidate['base_distributions'] and baseline['rng_before']==candidate['rng_before'], 'Input/fill/RNG parity changed')
            for before,after in zip(candidate['base_distributions'],candidate['applied_distributions']):
                allowed={'mean','adjustment','period_adj','altitude_adj'}
                require(all(before[k]==after[k] for k in set(before)-allowed), 'Candidate changed non-adjustment distribution fields')
                require(after['mean']==max(0,min(100,before['unadjusted_mean'])) and all(after[k]==0 for k in ('adjustment','period_adj','altitude_adj')), 'Wrong ablation')
            scores=[event_metrics(x,event,data['outcomes'][event['event_id']]) for x in (baseline,candidate)]
            paired.append({'event_id':event['event_id'],'role':event['role'],'baseline':scores[0],'candidate':scores[1],
                'candidate_minus_baseline':{k:scores[1][k]-scores[0][k] for k in ('brier_1','brier_3','logloss_1','logloss_3','ece_1','ece_3','ranking_pair_error')},
                'latency_wall_ms':{'baseline':baseline['adapter_wall_ms'],'candidate':candidate['adapter_wall_ms'],'difference':candidate['adapter_wall_ms']-baseline['adapter_wall_ms']},
                'interval':None,'interval_reason':'one synthetic event per role; no skill/uncertainty claim'})
        summaries={role:{'n_events':sum(p['role']==role for p in paired),'mean_paired_delta':{k:mean(p['candidate_minus_baseline'][k] for p in paired if p['role']==role) for k in paired[0]['candidate_minus_baseline']},'uncertainty':None,'reason':'synthetic single-event role; no prospective/statistical power claim'} for role in ROLES}
        report.update(status='fixture_completed',metrics=paired,paired_summary=summaries,coverage={'planned_event_arm_cells':6,'completed_event_arm_cells':6,'unknown_outcomes':0},
            fit_latency_ms={a:fits[a]['fit_elapsed_ms'] for a in ARMS},learned_features=fits[ARMS[0]]['selected_features'],
            learned_coefficients_sha256=digest(fits[ARMS[0]]['coefficients']),adoption='blocked_synthetic_unregistered_and_no_real_backend')
    except Exception as exc:
        report['failure_reason']=str(exc)
        for stage,arm,event in sorted(active,key=str):record(stage,'failed',arm,event,reason=str(exc))
        record('run','failed',reason=str(exc))
    finally:
        # The registry for fixture mode is built-in, not a successful-only subset.
        for arm in ARMS:
            for role in ROLES:
                event=f'synthetic:{role}'
                if (arm,event) not in terminal:record('forecast','blocked',arm,event,reason=report.get('failure_reason','run aborted'))
        report['terminal_event_arm_cells']=[{'variant_id':a,'event_id':e,'status':s} for (a,e),s in sorted(terminal.items())]
        report['ledger_sha256']=file_hash(out/'attempts.jsonl');write(out/'report.json',report)
        write(out/'SHA256SUMS.json',{str(p.relative_to(out)):file_hash(p) for p in sorted(out.iterdir()) if p.is_file() and p.name!='SHA256SUMS.json'})
    return report


def main() -> int:
    p=argparse.ArgumentParser(description=__doc__);sub=p.add_subparsers(dest='command',required=True)
    for name in ('plan','fixture'):
        child=sub.add_parser(name);child.add_argument('--manifest',type=Path,default=MANIFEST);child.add_argument('--output',type=Path,required=True)
    child=sub.add_parser('real');child.add_argument('--registration',type=Path,required=True)
    args=p.parse_args()
    try:
        if args.command=='real':real_registration_gate(args.registration)
        m=json.loads(args.manifest.read_text())
        if args.command=='plan':
            validate_manifest(m);out=output_directory(args.output);write(out/'plan.json',{'status':'synthetic_adapter_only_real_execution_disabled','manifest_sha256':digest(m),'automatic_adoption':False,'real_approved_registrations':0,'fits_executed':0,'required_real_adapters':['independently_approved_registration','causal_feature_and_rating_state','retained_rosters_and_actual_start','real_frozen_split_and_calibration_receipts']});return 0
        return 0 if run_fixture(m,args.output)['status']=='fixture_completed' else 2
    except (LabError,ValueError,OSError) as exc:
        print(json.dumps({'status':'blocked','reason':str(exc),'real_execution_enabled':False}));return 2

if __name__=='__main__':raise SystemExit(main())
