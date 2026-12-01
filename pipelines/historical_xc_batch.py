"""Internal batch extension of the historical diagnostic; default is no-fit planning.

A release file plus its independently supplied digest is a manual execution input,
not a self-certified approval, signature, or operational eligibility receipt.
"""
import argparse
import csv
import io
import json
import math
import os
from pathlib import Path
import random
import subprocess
import sys
import tarfile
import tempfile
import time

from pipelines import historical_xc_benchmark as h
from pipelines import model_capture_crypto as crypto
from pipelines.model_run_evidence import safe_run_id

PROPOSAL = h.ROOT / 'internal/historical_benchmark/study-proposal.json'
FIT_POLICY = 'production_automatic_BIC_positive_filter_REML_once_shared'
THREADS = ['OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS', 'MKL_NUM_THREADS', 'VECLIB_MAXIMUM_THREADS', 'NUMEXPR_NUM_THREADS']
LIMITS = {'GAM_fits_max': 12, 'selection_simulator_calls_max': 24,
          'development_simulator_calls_max': 12, 'parallel_R_children_max': 1,
          'per_child_wall_seconds': 1200, 'total_study_wall_seconds': 3600,
          'process_tree_RSS_threshold_bytes': 4294967296, 'poll_seconds': .1,
          'threads': 1, 'runtime_claim': 'caps_only_not_extrapolation_from_single_smoke'}


def read(path):
    return json.loads(Path(path).read_text())


def atomic(path, value):
    path = Path(path)
    temp = path.with_name(path.name + '.tmp')
    fd = os.open(temp, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    with os.fdopen(fd, 'wb') as f:
        f.write(h.canonical(value))
    os.replace(temp, path)


def outside_repository(path):
    path = Path(path).resolve()
    if path.is_relative_to(h.ROOT.resolve()):
        raise ValueError('Study outputs must remain outside the source/site repository')
    return path


def private(path):
    p = Path(path)
    if p.is_symlink() or not p.is_dir() or p.stat().st_mode & 0o077:
        raise ValueError('Private nonsymlink directory with mode0700 required')
    return p


def runtime():
    paths = [Path(__file__), Path(h.__file__), h.R_ADAPTER, h.SOURCE,
             Path(crypto.__file__), h.ROOT/'pipelines/model_run_evidence.py']
    return {str(p.relative_to(h.ROOT)): h.digest(p) for p in paths}


def point_rows(history, before, *, channels=False):
    """Read only prefix labels/features. No field restriction in feature normalization."""
    points = [float(x.strip()) for x in h.re.search(r'wc_points\s*<-\s*c\(([^)]+)\)', h.SOURCE.read_text()).group(1).split(',')]
    out = []
    with Path(history).open() as f:
        for line, row in enumerate(csv.DictReader(f), 2):
            if row['Date'] >= before:
                continue
            if row['Place'] == '0' or row['Distance'] == '0':
                continue
            keys = ['ID', 'Date', 'Distance', 'Technique', 'MS']
            if channels:
                keys += ['Season', 'Race', 'City', 'Country', 'Place'] + h.CHANNELS
            x = {k: row[k] for k in keys}
            place = h.number(row['Place'])
            x.update(points=points[int(place)-1] if place is not None and place >= 1 and place == int(place) and place <= len(points) else 0.0, _source_line=line)
            out.append(x)
    return out


def elevation_map(path):
    out={}
    with Path(path).open() as f:
        for row in csv.DictReader(f):
            key=(row['City'],row['Country']);value=h.number(row['Elevation'])
            if key in out and out[key]!=value:raise ValueError('Ambiguous elevation metadata')
            out[key]=value
    return out


def observed_field(history, event):
    """Labels are used ONLY for the whole observed field and later scoring."""
    labels, raw_labels = [], []
    with Path(history).open() as f:
        for row in csv.DictReader(f):
            if row['Date'] != event['Date'] or not all(row[k] == event[k] for k in h.EVENT_KEYS):
                continue
            if not row['ID'] or not row['Place'].isdigit() or int(row['Place']) < 1:
                raise ValueError('Unknown classified-field status/ID; no successful subset')
            labels.append({'athlete_id': row['ID'], 'place': int(row['Place']), 'status': 'recorded_classified'})
            raw_labels.append({'athlete_id': row['ID'], 'place': row['Place'], 'status': 'recorded_classified'})
    ids = [x['athlete_id'] for x in labels]
    if len(ids) < 3 or len(set(ids)) != len(ids) or sum(x['place'] == 1 for x in labels) != 1 or sum(x['place'] <= 3 for x in labels) != 3:
        raise ValueError('Ambiguous whole observed field/truth')
    return ids, labels, raw_labels


def prepare_event(history, elevation, proposal, plan_event, preparation, directory):
    """Same merged215 date-prefix/lag/normalizers, with earlier-learned prep decay."""
    directory.mkdir(mode=0o700)
    event = plan_event['event_key']; day = event['Date']
    prefix = point_rows(history, day, channels=True)
    lags = h.strict_lag(prefix, preparation['decay_lambda'])
    floor = max(int(r['Season']) for r in prefix)-10
    prefix = [r for r in prefix if int(r['Season']) >= floor]
    refs = [(r['_source_line'], r['ID'], r['Date']) for r in prefix]
    if h.study_hash(refs) != plan_event['prior_row_reference_sha256'] or max(r['Date'] for r in prefix) != plan_event['prior_max_date']:
        raise ValueError('Frozen prefix bytes/rowset mismatch')
    ids, labels, raw = observed_field(history, event)
    if len(ids) != plan_event['expected_observed_entries'] or h.study_hash(ids) != plan_event['cohort_sha256'] or h.study_hash(raw) != plan_event['recorded_labels_sha256']:
        raise ValueError('Frozen field/labels mismatch')
    maxima, ratings = {}, {}
    elevations=elevation_map(elevation)
    height = elevations.get((event['City'], event['Country']))
    if height is None:
        raise ValueError('Missing elevation metadata')
    for r in prefix:
        maxima[r['Season']] = max(maxima.get(r['Season'], 0), int(r['Race']))
        for c in h.CHANNELS:
            v = h.number(r[c]); key = (r['Season'], r['Race'], c)
            if v is not None:
                ratings[key] = max(ratings.get(key, -math.inf), v)
    prepared = []
    for r in prefix:
        x = {k: r[k] for k in ['ID', 'Date', 'Season', 'Race', 'City', 'Distance', 'Technique', 'MS', 'Place']}
        x.update(points=r['points'], prev_points_weighted=lags[r['_source_line']], Period=h.period(int(r['Race']), maxima[r['Season']]), AltitudeCategory=int((elevations.get((r['City'], r['Country'])) or 0) >= 1300))
        for c in h.CHANNELS:
            v = h.number(r[c]); maximum = ratings.get((r['Season'], r['Race'], c))
            x[c+'_pct'] = v/maximum if v is not None and maximum else None
        prepared.append(x)
    with (directory/'history.csv').open('x') as f:
        w = csv.DictWriter(f, fieldnames=list(prepared[0])); w.writeheader(); w.writerows(prepared)
    atomic(directory/'labels.json', labels)
    for p in directory.iterdir():
        p.chmod(0o400)
    return {'athlete_ids': ids, 'elevation': height, 'period': h.period(int(event['Race']), maxima[event['Season']]), 'history_csv': str(directory/'history.csv'), 'prepared_history_sha256': h.digest(directory/'history.csv'), 'labels_sha256': h.digest(directory/'labels.json'), 'prefix_max_date': max(r['Date'] for r in prepared)}


def plan_batch(plan_path, history, elevation, output, run_id):
    """No losses, fitting, draws or raw-data copies. Bind the actual runtime bytes."""
    safe_run_id(run_id); proposal = read(PROPOSAL); plan = read(plan_path)
    h.validate_frozen_study_plan(plan, proposal); h.study_candidates(proposal)
    if proposal['budget'] != LIMITS or h.digest(history) != proposal['history_sha256'] or h.digest(h.SOURCE) != proposal['source_sha256']:
        raise ValueError('Frozen budget/source/history mismatch')
    elevations=elevation_map(elevation)
    if any(elevations.get((e['event_key']['City'],e['event_key']['Country'])) is None for e in plan['events']):
        raise ValueError('Missing event elevation metadata before execution')
    # Independently reconstruct metadata from input bytes, rather than trust self hashes.
    with tempfile.TemporaryDirectory() as tmp:
        actual = h.materialize_study_plan(proposal, history, Path(tmp)/'plan')
    if actual != plan:
        raise ValueError('External frozen plan contradicts actual source/data bytes')
    out = outside_repository(output); out.mkdir(mode=0o700)
    atomic(out/'proposal.json', proposal); atomic(out/'plan.json', plan)
    binding = {'schema_id': 'nordicnumbers.study-batch-input/v1', 'run_id': run_id, 'work_directory':str(out.resolve()),
               'plan_file_sha256': h.digest(out/'plan.json'), 'plan_sha256': plan['plan_sha256'],
               'external_plan_file_sha256': h.digest(plan_path), 'proposal_file_sha256': h.digest(out/'proposal.json'),
               'history_path': str(Path(history).resolve()), 'history_sha256': h.digest(history),
               'elevation_path': str(Path(elevation).resolve()), 'elevation_sha256': h.digest(elevation),
               'runtime_sha256': runtime(), 'runtime_git_revision': subprocess.check_output(['git', 'rev-parse', 'HEAD'], cwd=h.ROOT, text=True).strip(),
               'budget': LIMITS, 'role': 'conditional_classified_field_development_pilot', 'real_backend_enabled': False}
    atomic(out/'inputs.json', binding)
    for p in out.iterdir():
        p.chmod(0o400)
    return binding


def validate_inputs(work):
    work = private(outside_repository(work)); b = read(work/'inputs.json'); p = read(work/'proposal.json'); m = read(work/'plan.json')
    if p != read(PROPOSAL) or b['schema_id'] != 'nordicnumbers.study-batch-input/v1' or b['role'] != 'conditional_classified_field_development_pilot' or b['real_backend_enabled'] is not False:
        raise ValueError('Frozen recipe/schema changed')
    h.validate_frozen_study_plan(m, p); h.study_candidates(p)
    safe_run_id(b['run_id'])
    if b.get('work_directory')!=str(work.resolve()):
        raise ValueError('Release/input binding belongs to another work directory; no copied-work retries')
    if b['runtime_git_revision'] != subprocess.check_output(['git','rev-parse','HEAD'],cwd=h.ROOT,text=True).strip():
        raise ValueError('Runtime Git revision changed; rematerialize no-fit binding')
    if b['budget'] != LIMITS or p['budget'] != LIMITS or b['runtime_sha256'] != runtime() or h.digest(h.SOURCE) != p['source_sha256']:
        raise ValueError('Runtime source/budget mismatch')
    for path, expected in [(work/'proposal.json', b['proposal_file_sha256']), (work/'plan.json', b['plan_file_sha256']), (Path(b['history_path']), p['history_sha256']), (Path(b['elevation_path']), b['elevation_sha256'])]:
        if path.is_symlink() or h.digest(path) != expected:
            raise ValueError('Actual input artifact bytes mismatch')
    if b['history_sha256'] != p['history_sha256'] or b['plan_sha256'] != m['plan_sha256']:
        raise ValueError('Input identity mismatch')
    # Regenerate the no-fit evidence too, not just the receipt's digest.
    with tempfile.TemporaryDirectory() as tmp:
        actual = h.materialize_study_plan(p, b['history_path'], Path(tmp)/'plan')
    if actual != m:
        raise ValueError('Frozen plan no longer matches actual inputs')
    return b, p, m


def validate_release(work, release_path, expected_sha256):
    b, p, m = validate_inputs(work)
    if not h.re.fullmatch('[0-9a-f]{64}', expected_sha256 or '') or h.digest(release_path) != expected_sha256:
        raise ValueError('Independent manual release file digest required')
    r = read(release_path)
    expected = {'schema_id': 'nordicnumbers.manual-study-compute-release/v1', 'run_id': b['run_id'],
                'inputs_file_sha256': h.digest(Path(work)/'inputs.json'), 'plan_sha256': m['plan_sha256'],
                'proposal_sha256': h.study_hash(p), 'runtime_sha256': runtime(), 'budget': LIMITS,
                'purpose': 'one_conditional_field_development_pilot_no_adoption', 'retry_policy': 'none'}
    if r != expected:
        raise ValueError('Manual release does not match exact plan/runtime/inputs/caps')
    return b, p, m


def schedule(proposal):
    cells = [{'id': 'preparation', 'kind': 'preparation'}, {'id': 'selection-lock', 'kind': 'lock'}]
    for e in proposal['events']:
        day = e['event_key']['Date']
        cells.append({'id': day+':fit', 'kind': 'fit', 'event_date': day})
        for c in h.study_candidates(proposal) if e['role'] == 'settings_selection' else [{'candidate_id': 'selected'}]:
            for arm in ['current_extra_mean'] if e['role'] == 'settings_selection' else proposal['arms']:
                cells.append({'id': day+':'+c['candidate_id']+':'+arm, 'kind': 'simulation', 'event_date': day, 'candidate_id': c['candidate_id'], 'arm': arm})
    return [{**c, 'status': 'pending'} for c in cells]


def verify_output(output, labels, ids, *, paired):
    """Recompute saved counts/metrics, full field, SD/components and RNG parity."""
    if output.get('action') != 'forecast' or type(output.get('fits')) is not int or output['fits'] != 0 or output.get('n_simulations') != 1000:
        raise ValueError('Invalid forecast stage/fit count/N')
    required = ['current_extra_mean', 'no_extra_mean'] if paired else ['current_extra_mean']
    if set(output['arms']) != set(required) or [x['athlete_id'] for x in labels] != ids or any(x.get('status') != 'recorded_classified' for x in labels):
        raise ValueError('Forecast/label arm field/status changed')
    if len(set(ids))!=len(ids) or any(type(x['place']) is not int or x['place']<1 for x in labels):
        raise ValueError('Unique known classified labels required')
    if type(output['n_simulations'])is not int:
        raise ValueError('Integer simulation denominator required')
    N = output['n_simulations']; thresholds = [1, 3, 5, 10, 30]
    settings = output['settings']; components = output['components']
    if set(components)!=set(ids):
        raise ValueError('Complete retained component/fill arrays required')
    for arm in output['arms'].values():
        if [str(x['athlete_id']) for x in arm['counts']] != ids or [str(x['athlete_id']) for x in arm['distributions']] != ids:
            raise ValueError('Full ordered field changed')
        for row in arm['counts']:
            values = [row['top_'+str(k)] for k in thresholds]
            if any(type(v) is not int or not 0 <= v <= N for v in values) or values != sorted(values):
                raise ValueError('Integer nested rank counts required')
        for k in thresholds:
            if sum(x['top_'+str(k)] for x in arm['counts']) != N*min(k, len(ids)):
                raise ValueError('Rank count sums inconsistent')
        probabilities = {str(x['athlete_id']):x for x in arm['probabilities']}
        if len(arm['probabilities'])!=len(ids) or set(probabilities)!=set(ids):
            raise ValueError('Probability field changed')
        for row in arm['counts']:
            if any(not math.isclose(probabilities[str(row['athlete_id'])]['prob_top_'+str(k)],row['top_'+str(k)]/N,rel_tol=1e-14,abs_tol=1e-14) for k in thresholds):
                raise ValueError('Probability/count mismatch')
        for d in arm['distributions']:
            for k in ['mean', 'unadjusted_mean', 'sd', 'adjustment', 'altitude_adj', 'period_adj']:
                if type(d[k]) not in (float, int) or not math.isfinite(d[k]):
                    raise ValueError('Invalid distribution component')
            if not 0 <= d['mean'] <= 100 or d['sd'] <= 0:
                raise ValueError('Invalid distribution bounds')
            c=components[str(d['athlete_id'])];points=c['points'];weights=c['weights'];H=settings['n_history_required']
            if len(points)!=H or len(weights)!=H or any(type(v)not in(int,float) or not math.isfinite(v) or not 0<=v<=100 for v in points) or any(type(v)not in(int,float) or not math.isfinite(v) or v<=0 for v in weights) or type(d['n_actual_races'])is not int or type(d['n_gam_fill'])is not int or d['n_actual_races']<0 or d['n_gam_fill']<0 or d['n_actual_races']+d['n_gam_fill']!=H:
                raise ValueError('Component/history/fill shape mismatch')
            mean=math.fsum(p*w for p,w in zip(points,weights))/math.fsum(weights)
            sd=max(5,math.sqrt(math.fsum(w*(p-mean)**2 for p,w in zip(points,weights))/math.fsum(weights)))
            if not math.isclose(d['unadjusted_mean'],mean,abs_tol=1e-10) or not math.isclose(d['sd'],sd,abs_tol=1e-10):
                raise ValueError('Base mean/SD contradict retained components')
            probability=probabilities[str(d['athlete_id'])]
            if not math.isclose(probability['mean_points'],d['mean'],abs_tol=1e-10) or not math.isclose(probability['sd_points'],d['sd'],abs_tol=1e-10) or not math.isclose(probability['simulation_sd'],max(settings['sd_min'],min(settings['sd_max'],d['sd']*settings['sd_scale_factor'])),abs_tol=1e-10):
                raise ValueError('Applied mean/SD differs from declared settings')
            if d['adjustment'] != d['altitude_adj']+d['period_adj'] or not math.isclose(d['mean'],max(0,min(100,d['unadjusted_mean']+d['adjustment'])),rel_tol=1e-14,abs_tol=1e-12):
                raise ValueError('Mean component formula mismatch')
        if not isinstance(arm['rng_before'], list) or not isinstance(arm['rng_after'], list) or len(arm['rng_before']) < 2 or len(arm['rng_after']) < 2:
            raise ValueError('Retained RNG states required')
    a = output['arms']['current_extra_mean']
    if paired:
        b = output['arms']['no_extra_mean']
        if a['rng_before'] != b['rng_before'] or a['rng_after'] != b['rng_after']:
            raise ValueError('Shared random streams changed')
        for x, y in zip(a['distributions'], b['distributions']):
            if {k:v for k,v in x.items() if k not in ['mean','adjustment','altitude_adj','period_adj']} != {k:v for k,v in y.items() if k not in ['mean','adjustment','altitude_adj','period_adj']} or y['mean'] != max(0, min(100, x['unadjusted_mean'])) or any(y[k] != 0 for k in ['adjustment','altitude_adj','period_adj']):
                raise ValueError('Arms differ beyond mean ablation')
    else:
        output = {**output, 'arms': {**output['arms'], 'no_extra_mean': a}}
    return h.score(output, labels)


class RStageDriver:
    def __init__(self, work, deadline, *, require_supervisor=True):
        if require_supervisor and (os.environ.get('NN_STUDY_SUPERVISOR_PID') != str(os.getppid()) or os.getpgrp() != os.getpid()):
            raise ValueError('Real study driver requires the guarded execute supervisor; direct worker/API disabled')
        self.work, self.deadline = Path(work), deadline

    def __call__(self, request, prefix):
        if time.monotonic() >= self.deadline:
            raise TimeoutError('Total study cap reached')
        atomic(prefix.with_suffix('.request.json'), request)
        env = {**os.environ, **{k:'1' for k in THREADS}}
        with prefix.with_suffix('.private.log').open('x') as log:
            guard = h.run_guarded(['Rscript', '--vanilla', str(h.R_ADAPTER), 'study-stage', str(prefix.with_suffix('.request.json')), str(prefix.with_suffix('.output.json'))], log,
                                  env=env, wall_seconds=min(1200, self.deadline-time.monotonic()), memory_bytes=LIMITS['process_tree_RSS_threshold_bytes'])
        atomic(prefix.with_suffix('.resource.json'), guard)
        if guard['returncode'] or guard['termination_reason']:
            raise RuntimeError('R stage failed; no retry/subset aggregate')
        return read(prefix.with_suffix('.output.json'))


def reconcile_progress(work,ledger):
    for cell in ledger['cells']:
        if 'stage_progress' not in cell:continue
        try:progress=read(Path(work)/cell['stage_progress'])
        except (OSError,ValueError):continue  # interrupted writer: retain unverified state
        key='fit' if cell['kind']=='fit' else cell['arm']
        state=progress.get('stages',{}).get(key)
        if state in ['pending','running','completed']:
            cell['execution_state']=state


def checked_artifact(path, expected):
    path = Path(path)
    if path.is_symlink() or h.digest(path) != expected:
        raise ValueError('Retained artifact byte hash mismatch')


def run_batch(work, release_path, release_sha256, *, driver_factory=RStageDriver):
    """One-shot worker. Caller supervises this entire Python/R tree as well."""
    os.umask(0o077)
    work = private(work); b, p, m = validate_release(work, release_path, release_sha256)
    fd = os.open(work/'execution-reserved', os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600); os.close(fd)
    ledger = {'schema_id': 'nordicnumbers.study-attempt-ledger/v1', 'status': 'started', 'cells': schedule(p), 'metrics': None, 'retry_authorized': False}
    atomic(work/'attempt-ledger.json', ledger)
    atomic(work/'manual-release.json', read(release_path))
    deadline = time.monotonic()+LIMITS['total_study_wall_seconds']; driver = None
    fits = []; forecasts = []; cells = []; pilot = []; artifacts = {}; active = []

    def retain(path):
        path = Path(path); sha = h.digest(path); artifacts[str(path.relative_to(work))] = sha; path.chmod(0o400); return sha

    def update(ids, status):
        nonlocal active
        active = ids if status == 'running' else active
        for cell in ledger['cells']:
            if cell['id'] in ids:
                cell['status'] = status
        atomic(work/'attempt-ledger.json', ledger)

    def persist():
        atomic(work/'artifact-index.json', artifacts)

    def stage(request, prefix):
        if runtime()!=b['runtime_sha256']:
            raise ValueError('Runtime changed during study')
        for cell in ledger['cells']:
            if cell['id'] in active:
                cell['stage_progress']=str(prefix.with_suffix('.progress.json').relative_to(work))
                cell['execution_state']='dispatched_unverified'
        atomic(work/'attempt-ledger.json',ledger)
        try:
            answer=driver(request,prefix)
            if read(prefix.with_suffix('.request.json'))!=request:
                raise ValueError('Actual retained stage request differs')
            return answer
        finally:
            for suffix in ['.request.json','.output.json','.resource.json','.progress.json','.private.log']:
                path=prefix.with_suffix(suffix)
                if path.exists():retain(path)
            reconcile_progress(work,ledger)
            persist();atomic(work/'attempt-ledger.json',ledger)

    try:
        driver = driver_factory(work, deadline)
        update(['preparation'], 'running')
        prep = h.learn_preparation_decay(point_rows(b['history_path'], p['preparation_decay']['fit_before']), p, m)
        atomic(work/'preparation.json', prep); retain(work/'preparation.json'); persist(); update(['preparation'], 'completed')
        selected = evidence = None
        for event in m['events']:
            day = event['event_key']['Date']; earlier = event['role'] == 'settings_selection'
            if not earlier and selected is None:
                update(['selection-lock'], 'running')
                evidence = h.indexed_study_receipt('nordicnumbers.study-selection-evidence/v2', {**h.study_receipt_context(p,m), 'preparation_receipt_sha256':h.study_hash(prep), 'fit_receipts':fits, 'forecast_receipts':forecasts, 'execution_authority':False})
                selected = h.select_study_candidate(cells, p, m, prep, evidence)
                atomic(work/'selection-evidence.json', evidence); atomic(work/'settings.json', selected)
                retain(work/'selection-evidence.json'); retain(work/'settings.json'); persist()
                # Re-read and verify every retained byte and both deterministic winners before pilot.
                verify_selection_artifacts(work, b, p, m, artifacts)
                update(['selection-lock'], 'completed')
            if not earlier:
                checked_artifact(work/'settings.json', artifacts['settings.json'])
                h.validate_study_settings_for_event(read(work/'settings.json'), day, p, read(work/'preparation.json'), metadata=m, selection_evidence=read(work/'selection-evidence.json'))
            fit_id = day+':fit'; update([fit_id], 'running')
            directory = work/day
            checked_artifact(b['history_path'],b['history_sha256']);checked_artifact(b['elevation_path'],b['elevation_sha256'])
            prepared = prepare_event(b['history_path'], b['elevation_path'], p, event, prep, directory)
            context = h.study_event_receipt_context(p,m,prep,day)
            binding = {**context, 'prepared_history_sha256':prepared['prepared_history_sha256'], 'runtime_sha256':b['runtime_sha256']}
            request = {'schema_id':'nordicnumbers.study-R-request/v1', 'action':'fit', 'event_date':day, 'role':event['role'], 'production_source':str(h.SOURCE), 'history_csv':prepared['history_csv'], 'model_output':str(directory/'fit.rds'), 'athlete_ids':prepared['athlete_ids'], 'fit_binding':binding, 'fit_seed':event['fit_seed'], 'n_simulations':p['n_simulations']}
            retain(directory/'history.csv'); retain(directory/'labels.json'); persist()
            answer = stage(request, directory/'fit')
            if next(c for c in ledger['cells'] if c['id']==fit_id).get('execution_state')!='completed':
                raise ValueError('Saved fit completion evidence missing')
            if answer.get('action') != 'fit' or type(answer.get('fits')) is not int or answer['fits'] != 1 or answer.get('binding') != binding or answer.get('automatic_fit_policy') != FIT_POLICY:
                raise ValueError('One actual automatic fit receipt required')
            model_sha = retain(directory/'fit.rds'); retain(directory/'fit.output.json')
            fit = h.indexed_study_receipt('nordicnumbers.study-fit-evidence/v2', {**context, 'model_sha256':model_sha, 'prepared_history_sha256':prepared['prepared_history_sha256'], 'automatic_fit_policy':FIT_POLICY, 'fit_count':1, 'execution_authority':False})
            atomic(directory/'fit-receipt.json', fit); retain(directory/'fit-receipt.json'); persist()
            if earlier:
                fits.append(fit)
            update([fit_id], 'completed')
            settings = h.study_candidates(p) if earlier else [selected['settings']]
            for setting in settings:
                name = setting['candidate_id']; sim_ids = [day+':'+(name if earlier else 'selected')+':'+a for a in (['current_extra_mean'] if earlier else p['arms'])]
                update(sim_ids, 'running')
                checked_artifact(directory/'fit.rds', model_sha); checked_artifact(directory/'history.csv', prepared['prepared_history_sha256'])
                q = {**request, 'action':'forecast', 'settings':setting, 'simulation_seed':event['simulation_seed'], 'fill_seeds':[h.study_seed(p,day,'fill',id) for id in prepared['athlete_ids']], 'elevation':prepared['elevation'], 'period':prepared['period']}
                prefix = directory/name
                output = stage(q, prefix)
                if any(output.get('components',{}).get(id,{}).get('fill_seed')!=seed for id,seed in zip(q['athlete_ids'],q['fill_seeds'])):
                    raise ValueError('Retained fill seed differs from request')
                if output.get('fit_binding') != binding or output.get('settings') != setting:
                    raise ValueError('Forecast settings/fit binding changed')
                if any(c.get('execution_state')!='completed' for c in ledger['cells'] if c['id'] in sim_ids):
                    raise ValueError('Saved simulator completion evidence missing')
                metrics = verify_output(output, read(directory/'labels.json'), prepared['athlete_ids'], paired=not earlier)
                checked_artifact(directory/'fit.rds', model_sha); checked_artifact(directory/'history.csv', prepared['prepared_history_sha256'])
                sha = retain(prefix.with_suffix('.output.json'))
                if earlier:
                    cell = {'event_date':day, 'candidate_id':name, 'role':'settings_selection', 'training_label_max_date':context['training_label_max_date'], 'n_entries':len(prepared['athlete_ids']), 'forecasted_entries':len(prepared['athlete_ids']), 'cohort_sha256':context['cohort_sha256'], 'fit_sha256':model_sha, 'podium_brier_entry_mean':metrics['current_extra_mean']['podium_brier_entry_mean'], 'win_brier_entry_mean':metrics['current_extra_mean']['win_brier_entry_mean']}
                    f = h.indexed_study_receipt('nordicnumbers.study-forecast-evidence/v2', {**context, 'candidate_id':name, 'candidate_settings_sha256':h.study_hash(setting), 'fit_receipt_sha256':h.study_hash(fit), 'output_artifact_sha256':sha, 'arm':'current_extra_mean', 'n_simulations':p['n_simulations'], 'cell':cell, 'execution_authority':False})
                    forecasts.append(f); cells.append({**cell, 'forecast_receipt_sha256':h.study_hash(f)})
                else:
                    pilot.append({'event_date':day, 'event_key':event['event_key'], 'n_entries':len(prepared['athlete_ids']), 'candidate_id':name, 'already_seen':event['already_examined_one_race_smoke'], 'output_artifact_sha256':sha, 'metrics':metrics, 'diagnostics':output_diagnostics(output,read(directory/'labels.json'))})
                persist(); update(sim_ids, 'completed')
        if any(c['status'] != 'completed' for c in ledger['cells']):
            raise ValueError('Complete attempt ledger required')
        validate_inputs(work)
        verify_selection_artifacts(work, b,p,m,artifacts)
        aggregate = paired_summary(pilot, p)
        ledger.update(status='completed', metrics=aggregate)
        atomic(work/'pilot-events.json', pilot); retain(work/'pilot-events.json'); persist(); atomic(work/'attempt-ledger.json', ledger)
        return aggregate
    except BaseException as exc:
        for cell in ledger['cells']:
            if cell['status'] == 'running':
                cell['status'] = 'failed'
        ledger.update(status='termination_unverified' if isinstance(exc,h.GuardCleanupError) else 'failed', metrics=None, failure_type=type(exc).__name__)
        atomic(work/'attempt-ledger.json', ledger); persist()
        raise


def output_diagnostics(output,labels):
    d = output['arms']['current_extra_mean']['distributions']; c = output['coverage']
    truth={x['athlete_id']:x['place'] for x in labels}
    def subgroup(rows):
        ids={x['athlete_id'] for x in rows};losses={}
        for arm,values in output['arms'].items():
            selected=[x for x in values['counts'] if x['athlete_id'] in ids];scores={}
            for k,target in [(1,'win'),(3,'podium')]:
                probabilities=[x['top_'+str(k)]/output['n_simulations'] for x in selected];ys=[int(truth[x['athlete_id']]<=k) for x in selected]
                scores[target+'_brier_entry_mean']=math.fsum((p-y)**2 for p,y in zip(probabilities,ys))/len(ys) if ys else None
                eps=1e-7
                scores[target+'_binary_log_loss_entry_mean']=math.fsum(-y*math.log(max(eps,min(1-eps,p)))-(1-y)*math.log(max(eps,min(1-eps,1-p))) for p,y in zip(probabilities,ys))/len(ys) if ys else None
            losses[arm]=scores
        return {'entries':len(rows),'nonzero_adjustment':sum(x['adjustment']!=0 for x in rows),'full_field_probability_losses_by_arm':losses,'normalization':'entry_mean_within_subgroup_of_original_full_field_no_probability_renormalization'}
    return {'total':len(d), 'gate_nonzero':sum(x['adjustment'] != 0 for x in d), 'period_nonzero':sum(x['period_adj'] != 0 for x in d), 'altitude_nonzero':sum(x['altitude_adj'] != 0 for x in d), 'filled':subgroup([x for x in d if x['n_gam_fill'] > 0]), 'complete_history':subgroup([x for x in d if x['n_gam_fill'] == 0]), 'fallback':subgroup([x for x in d if x['athlete_id'] in set(c['median_fallback_ids'])]), 'missing_history':subgroup([x for x in d if x['athlete_id'] in set(c['missing_any_prefix_history_ids'])]), 'missing_prefix_count':len(c['missing_any_prefix_history_ids']), 'median_fallback_count':len(c['median_fallback_ids']), 'latency_seconds':output['latency_seconds'], 'arm_latency_seconds':{k:v['latency_seconds'] for k,v in output['arms'].items()}}


def verify_selection_artifacts(work, binding, proposal, plan, artifacts):
    """Saved-file verifier: receipts alone are insufficient. No R/deserialization/fits."""
    work = Path(work)
    required = {'preparation.json','selection-evidence.json','settings.json'}
    for e in plan['events']:
        if e['role'] == 'settings_selection':
            day = e['event_key']['Date']
            required.update(day+'/'+x for x in ['fit.rds','history.csv','labels.json','fit.output.json','fit.request.json','fit.progress.json','fit-receipt.json'])
            required.update(day+'/'+c['candidate_id']+suffix for c in h.study_candidates(proposal) for suffix in ['.output.json','.request.json','.progress.json'])
    if not required.issubset(artifacts):
        raise ValueError('Complete retained artifact index required')
    for name, sha in artifacts.items():
        path = work/name
        if not path.resolve().is_relative_to(work.resolve()):
            raise ValueError('Unsafe artifact index path')
        checked_artifact(path, sha)
    checked_artifact(binding['history_path'],binding['history_sha256']);checked_artifact(binding['elevation_path'],binding['elevation_sha256'])
    prep = read(work/'preparation.json')
    # Independently reproduce training-only prep losses from pinned input bytes.
    recomputed = h.learn_preparation_decay(point_rows(binding['history_path'], proposal['preparation_decay']['fit_before']), proposal, plan)
    if prep != recomputed:
        raise ValueError('Preparation evidence contradicts actual input computation')
    evidence = read(work/'selection-evidence.json'); selected = read(work/'settings.json')
    h.validate_selection_evidence(evidence,proposal,plan,prep)
    conditions = {}
    for f in evidence['fit_receipts']:
        day = f['event_date']
        checked_artifact(work/day/'fit.rds', f['model_sha256']); checked_artifact(work/day/'history.csv', f['prepared_history_sha256'])
        answer = read(work/day/'fit.output.json')
        binding_expected = {**h.study_event_receipt_context(proposal,plan,prep,day), 'prepared_history_sha256':f['prepared_history_sha256'], 'runtime_sha256':binding['runtime_sha256']}
        conditions[day] = verify_fit_inputs(work,binding,proposal,plan,prep,f)
        if answer.get('action')!='fit' or type(answer.get('fits')) is not int or answer['fits']!=1 or answer.get('binding')!=binding_expected or answer.get('automatic_fit_policy')!=FIT_POLICY:
            raise ValueError('Saved actual fit-stage evidence mismatch')
        if read(work/day/'fit-receipt.json') != f:
            raise ValueError('Fit receipt file mismatch')
    for f in evidence['forecast_receipts']:
        e = next(e for e in plan['events'] if e['event_key']['Date'] == f['event_date'])
        path = work/f['event_date']/(f['candidate_id']+'.output.json')
        checked_artifact(path, f['output_artifact_sha256'])
        ids, labels, raw = observed_field(binding['history_path'],e['event_key'])
        if h.study_hash(ids) != e['cohort_sha256'] or h.study_hash(raw) != e['recorded_labels_sha256']:
            raise ValueError('Saved truth/field changed')
        output = read(path)
        fitted = next(x for x in evidence['fit_receipts'] if x['event_date']==f['event_date'])
        expected_binding = {**h.study_event_receipt_context(proposal,plan,prep,f['event_date']), 'prepared_history_sha256':fitted['prepared_history_sha256'], 'runtime_sha256':binding['runtime_sha256']}
        candidate = next(c for c in h.study_candidates(proposal) if c['candidate_id']==f['candidate_id'])
        if output.get('fit_binding')!=expected_binding or output.get('settings')!=candidate:
            raise ValueError('Saved selection output settings/fit mismatch')
        request = read(path.with_name(f['candidate_id']+'.request.json'))
        verify_forecast_request(request,read(work/f['event_date']/'fit.request.json'),candidate,proposal,e,conditions[f['event_date']])
        if any(output['components'][id]['fill_seed']!=seed for id,seed in zip(request['athlete_ids'],request['fill_seeds'])):
            raise ValueError('Saved fill seed changed')
        metrics = verify_output(output,labels,ids,paired=False)['current_extra_mean']
        if f['cell']['podium_brier_entry_mean'] != metrics['podium_brier_entry_mean'] or f['cell']['win_brier_entry_mean'] != metrics['win_brier_entry_mean']:
            raise ValueError('Selection loss differs from saved counts')
    return h.validate_study_settings_for_event(selected, next(e['event_key']['Date'] for e in plan['events'] if e['role']=='rolling_development'),proposal,prep,metadata=plan,selection_evidence=evidence)


def verify_fit_inputs(work,binding,proposal,plan,prep,fit):
    day=fit['event_date'];e=next(e for e in plan['events'] if e['event_key']['Date']==day);directory=Path(work)/day
    with tempfile.TemporaryDirectory() as tmp:
        prepared=prepare_event(binding['history_path'],binding['elevation_path'],proposal,e,prep,Path(tmp)/'prepared')
    checked_artifact(directory/'history.csv',prepared['prepared_history_sha256']);checked_artifact(directory/'labels.json',prepared['labels_sha256'])
    context=h.study_event_receipt_context(proposal,plan,prep,day)
    h.check_study_receipt(fit,'nordicnumbers.study-fit-evidence/v2',set(context)|{'model_sha256','prepared_history_sha256','automatic_fit_policy','fit_count','execution_authority'})
    if any(fit[k]!=v for k,v in context.items()) or type(fit['fit_count'])is not int or fit['fit_count']!=1 or fit['automatic_fit_policy']!=FIT_POLICY or fit['execution_authority']is not False:
        raise ValueError('Saved fit context/schema/policy/count contradiction')
    expected={'schema_id':'nordicnumbers.study-R-request/v1','action':'fit','event_date':day,'role':e['role'],'production_source':str(h.SOURCE),'history_csv':str(directory/'history.csv'),'model_output':str(directory/'fit.rds'),'athlete_ids':prepared['athlete_ids'],'fit_binding':{**context,'prepared_history_sha256':prepared['prepared_history_sha256'],'runtime_sha256':binding['runtime_sha256']},'fit_seed':e['fit_seed'],'n_simulations':proposal['n_simulations']}
    answer=read(directory/'fit.output.json')
    if answer.get('action')!='fit' or type(answer.get('fits'))is not int or answer['fits']!=1 or answer.get('binding')!=expected['fit_binding'] or answer.get('automatic_fit_policy')!=FIT_POLICY or type(answer.get('fit_nobs'))is not int or answer['fit_nobs']<50 or type(answer.get('selected_feature_count'))is not int or answer['selected_feature_count']<1:
        raise ValueError('Saved actual automatic fit/sample receipt contradiction')
    if read(directory/'fit.request.json')!=expected:
        raise ValueError('Saved actual fit request differs from causal prefix/source/seed/field')
    return {k:prepared[k] for k in ['elevation','period']}


def verify_forecast_request(request,fit_request,setting,proposal,event,conditions):
    # Conditions are reconstructed by verify_fit_inputs; forecast adds no label fields.
    expected={**fit_request,'action':'forecast','settings':setting,'simulation_seed':event['simulation_seed'],'fill_seeds':[h.study_seed(proposal,event['event_key']['Date'],'fill',id) for id in fit_request['athlete_ids']]}
    expected.update(conditions)
    if request!=expected:
        raise ValueError('Saved forecast request settings/source/fit/seed changed')


def paired_summary(events, proposal):
    if len(events) != 6 or len({e['event_date'] for e in events}) != 6:
        raise ValueError('No successful-subset aggregate')
    by_block = {}
    for e in events:
        iso = h.date.fromisoformat(e['event_date']).isocalendar()
        by_block.setdefault((iso.year,iso.week), []).append(e)
    rng = random.Random(proposal['seed']); blocks = list(by_block.values()); names = list(events[0]['metrics']['difference_no_extra_minus_current'])
    boot = {k:[] for k in names}
    for _ in range(proposal['uncertainty']['replicates']):
        sample = [e for block in rng.choices(blocks,k=len(blocks)) for e in block]
        for k in names:
            boot[k].append(math.fsum(e['metrics']['difference_no_extra_minus_current'][k] for e in sample)/len(sample))
    return {'event_count':len(events), 'weekend_blocks':len(blocks), 'event_mean':{arm:{k:math.fsum(e['metrics'][arm][k] for e in events)/len(events) for k in names} for arm in ['current_extra_mean','no_extra_mean','difference_no_extra_minus_current']}, 'paired_weekend_percentile_95_descriptive':{k:[sorted(v)[int(.025*(len(v)-1))],sorted(v)[int(.975*(len(v)-1))]] for k,v in boot.items()}, 'uncertainty_label':'six_event_development_only_not_power_accuracy_or_adoption', 'adoption_eligible':False}


def seal_work(work, recipient, public_output):
    """Existing authenticated envelope; no private key reads or plaintext fallback."""
    work = private(work); target = outside_repository(public_output); target.mkdir(mode=0o700)
    crypto.recipient(recipient)
    buffer = io.BytesIO()
    with tarfile.open(fileobj=buffer, mode='w:gz') as tar:
        for path in sorted(work.rglob('*')):
            if path.is_symlink():
                raise ValueError('No symlinks in private retained bundle')
            if path.is_file():
                tar.add(path, arcname=str(path.relative_to(work)), recursive=False)
    envelope = crypto.seal(buffer.getvalue(), recipient, read(work/'inputs.json')['run_id'])
    atomic(target/'private-study.envelope.json', envelope)
    ledger = read(work/'attempt-ledger.json') if (work/'attempt-ledger.json').exists() else {'status':'failed_before_ledger','cells':[],'metrics':None}
    # Closed public projection: no IDs, features, coefficients, counts, raw rows/logs.
    summary = {'schema_id':'nordicnumbers.historical-study-public-summary/v1','diagnostic_only':True,'phase':'development_pilot_not_accuracy_adoption','run_id':read(work/'inputs.json')['run_id'],'runtime_sha256':runtime(),'plan_sha256':read(work/'plan.json')['plan_sha256'],'status':ledger['status'],'attempt_counts':{s:sum(c['status']==s for c in ledger['cells']) for s in ['pending','running','completed','failed']},'metrics':ledger['metrics'] if ledger['status']=='completed' else None,'private_envelope_sha256':h.digest(target/'private-study.envelope.json'),'independent_retention':None,'causal_rating_certified':False,'real_backend_enabled':False}
    atomic(target/'summary.json',summary)
    return summary


def main():
    os.umask(0o077)
    parser = argparse.ArgumentParser(description=__doc__); sub=parser.add_subparsers(dest='command',required=True)
    plan=sub.add_parser('plan');plan.add_argument('--plan',type=Path,required=True);plan.add_argument('--history',type=Path,required=True);plan.add_argument('--elevation',type=Path,required=True);plan.add_argument('--output',type=Path,required=True);plan.add_argument('--run-id',required=True)
    for name in ['execute','_worker']:
        x=sub.add_parser(name);x.add_argument('--work',type=Path,required=True);x.add_argument('--release',type=Path,required=True);x.add_argument('--release-sha256',required=True)
        if name=='execute':
            x.add_argument('--recipient-public-key',type=Path,required=True);x.add_argument('--public-output',type=Path,required=True)
    verify=sub.add_parser('verify');verify.add_argument('--work',type=Path,required=True)
    a=parser.parse_args()
    if a.command=='plan':
        b=plan_batch(a.plan,a.history,a.elevation,a.output,a.run_id);print(json.dumps({'status':'no_fit_plan','plan_sha256':b['plan_sha256'],'fits':0,'draws':0}));return
    if a.command=='verify':
        verify_saved(a.work);print(json.dumps({'status':'verified_saved_bytes','fits':0,'draws':0}));return
    if a.command=='_worker':
        run_batch(a.work,a.release,a.release_sha256);return
    if Path.cwd().resolve()!=h.ROOT.resolve():raise ValueError('Execute from the pinned source checkout')
    validate_release(a.work,a.release,a.release_sha256);crypto.recipient(a.recipient_public_key)
    outside_repository(a.public_output)
    if a.public_output.exists():raise ValueError('No overwrite of public packet')
    with (a.work/'supervisor.private.log').open('x') as log:
        try:
            guard=h.run_guarded([sys.executable,'-m','pipelines.historical_xc_batch','_worker','--work',str(a.work),'--release',str(a.release),'--release-sha256',a.release_sha256],log,env={**os.environ,**{k:'1' for k in THREADS},'NN_STUDY_SUPERVISOR_PID':str(os.getpid())},wall_seconds=3600,memory_bytes=4294967296)
        except BaseException as exc:
            guard={'returncode':None,'termination_reason':'supervisor_exception','failure_type':type(exc).__name__,'cleanup':getattr(exc,'guard_cleanup',{'termination_confirmed':False})}
    atomic(a.work/'supervisor-resource.json',guard)
    if guard.get('cleanup',{}).get('termination_confirmed') is not True:
        ledger=read(a.work/'attempt-ledger.json') if (a.work/'attempt-ledger.json').exists() else {'cells':schedule(read(a.work/'proposal.json')),'retry_authorized':False}
        ledger.update(status='termination_unverified',metrics=None,failure_type='containment_unverified')
        atomic(a.work/'attempt-ledger.json',ledger)
        raise h.GuardCleanupError(guard.get('cleanup',{}))  # no terminal/public sealed packet
    if guard['returncode'] or guard['termination_reason']:
        ledger=read(a.work/'attempt-ledger.json') if (a.work/'attempt-ledger.json').exists() else {'schema_id':'nordicnumbers.study-attempt-ledger/v1','cells':schedule(read(a.work/'proposal.json')),'retry_authorized':False}
        reconcile_progress(a.work,ledger)
        for c in ledger['cells']:
            if c['status']=='running':c['status']='failed'
        ledger.update(status='failed',metrics=None,failure_type='supervisor_termination');atomic(a.work/'attempt-ledger.json',ledger)
    summary=seal_work(a.work,a.recipient_public_key,a.public_output);print(json.dumps({'status':summary['status'],'diagnostic_only':True}))
    if summary['status']!='completed':raise SystemExit(1)


def verify_saved(work):
    work=private(work);b,p,m=validate_inputs(work);index=read(work/'artifact-index.json')
    verify_selection_artifacts(work,b,p,m,index)
    ledger=read(work/'attempt-ledger.json')
    if ledger['status']!='completed' or [{k:v for k,v in c.items() if k not in ['execution_state','stage_progress']} for c in ledger['cells']]!=[{**c,'status':'completed'} for c in schedule(p)]:raise ValueError('Complete saved attempt ledger required')
    if any(c.get('execution_state')!='completed' for c in ledger['cells'] if c['kind'] in ['fit','simulation']):raise ValueError('Saved execution completion evidence missing')
    prep=read(work/'preparation.json');selected=read(work/'settings.json');events=[]
    for e in m['events']:
        if e['role']!='rolling_development':continue
        day=e['event_key']['Date'];directory=work/day;name=selected['selected_candidate_id']
        needed=[day+'/'+n for n in ['fit.rds','history.csv','labels.json','fit-receipt.json','fit.output.json','fit.request.json','fit.progress.json',name+'.output.json',name+'.request.json',name+'.progress.json']]
        if not set(needed).issubset(index):raise ValueError('Complete pilot artifact index required')
        fit=read(directory/'fit-receipt.json')
        checked_artifact(directory/'fit.rds',fit['model_sha256']);checked_artifact(directory/'history.csv',fit['prepared_history_sha256'])
        context=h.study_event_receipt_context(p,m,prep,day)
        if any(fit[k]!=v for k,v in context.items()):raise ValueError('Pilot cached fit context mismatch')
        o=read(directory/(name+'.output.json'));ids,labels,raw=observed_field(b['history_path'],e['event_key'])
        if o['settings']!=selected['settings'] or o['fit_binding']!={**context,'prepared_history_sha256':fit['prepared_history_sha256'],'runtime_sha256':b['runtime_sha256']}:raise ValueError('Saved pilot settings/fit mismatch')
        conditions=verify_fit_inputs(work,b,p,m,prep,fit)
        verify_forecast_request(read(directory/(name+'.request.json')),read(directory/'fit.request.json'),selected['settings'],p,e,conditions)
        request=read(directory/(name+'.request.json'))
        if any(o['components'][id]['fill_seed']!=seed for id,seed in zip(request['athlete_ids'],request['fill_seeds'])):raise ValueError('Saved pilot fill seed changed')
        metrics=verify_output(o,labels,ids,paired=True)
        events.append({'event_date':day,'event_key':e['event_key'],'n_entries':len(ids),'candidate_id':name,'already_seen':e['already_examined_one_race_smoke'],'output_artifact_sha256':h.digest(directory/(name+'.output.json')),'metrics':metrics,'diagnostics':output_diagnostics(o,labels)})
    if read(work/'pilot-events.json')!=events or ledger['metrics']!=paired_summary(events,p):raise ValueError('Saved aggregate contradicts retained forecasts')
    return ledger['metrics']


if __name__=='__main__':main()
