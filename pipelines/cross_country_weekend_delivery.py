"""Run the normal weekly model once and expose independent product readiness.

Acquisition/bundle construction stays in the existing workflow. This entrypoint
does not publish, collect odds, infer native phase families, or change model math.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import tempfile
from decimal import Decimal
from datetime import date, datetime, timezone
from pathlib import Path
from types import SimpleNamespace

from pipelines import cross_country_weekend_race_export as export
from pipelines.forecast_event_readiness import plan_event
from pipelines.forecast_coverage import consumed_roster
from pipelines.result_intake_observation import runtime_observations
from pipelines import cross_country_weekend_receipts as output_receipts
from pipelines.cross_country_individual_publication import verify_elevation_histories
from pipelines.cross_country_participation_gate import validate_participation, inspect_runtime
from pipelines.cross_country_weekend_shadow import validate_weekend_shadow
from pipelines.cross_country_weekend_publication import build_weekend_candidate

SCHEMA = 'nordicnumbers.xc-weekend-delivery/v1'
PRODUCTS = ('race_picks', 'weekly', 'fantasy', 'market', 'builder')


def now():
    return datetime.now(timezone.utc)


def read(path):
    return json.loads(Path(path).read_bytes())


def write(path, value):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(mode='w', dir=path.parent, delete=False) as f:
        json.dump(value, f, indent=2, sort_keys=True, allow_nan=False)
        f.write('\n'); f.flush(); os.fsync(f.fileno())
    os.replace(f.name, path)


def pins(root):
    return {str(p.relative_to(root)): export.digest(p)
            for p in sorted(root.rglob('*')) if p.is_file()}


def require_future(deadline):
    end = datetime.fromisoformat(deadline.replace('Z', '+00:00'))
    export.require(end.tzinfo is not None and now() < end,
                   'earliest modeled phase has started; no new forecast')


def typed_preflight(blog, runtime, output):
    """Evaluate only the production reader/route declarations, never top-level R."""
    program = r'''
args <- commandArgs(trailingOnly=TRUE)
helper <- file.path(args[[1]], 'content/post/shared/prediction_csv.R')
if (file.exists(helper)) source(helper)
exprs <- as.list(parse(file.path(args[[1]], 'content/post/cross-country/drafts/weekly-picks-simulation.R')))
for (name in c('read_weekend_schedule','validate_weekend_routes','determine_race_type_key','race_types')) {
  selected <- Filter(function(x) is.call(x) && identical(x[[1]],as.name('<-')) && identical(x[[2]],as.name(name)),exprs)
  stopifnot(length(selected)==1L)
  eval(selected[[1]])
}
schedule <- read_weekend_schedule(args[[2]])
stopifnot(nrow(schedule)>0L)
routes <- validate_weekend_routes(schedule)
stopifnot(length(routes)>0L)
cat(paste(routes,collapse='\n'),'\n')
'''
    path = output / 'typed-prefit.R'; path.write_text(program)
    with (output / 'typed-prefit.log').open('w') as log:
        subprocess.run(['Rscript', str(path), str(blog), str(runtime / 'weekends.csv')],
                       stdout=log, stderr=subprocess.STDOUT, check=True, timeout=30)


def model_once(args, report, save):
    """The persisted invocation marker precedes Popen, including failed starts."""
    metadata = read(args.root / 'run_metadata.json')
    env = os.environ.copy()
    env.update({
        'NORDIC_BLOG_ROOT': str(args.blog_root),
        'NORDIC_WEEKEND_RUNTIME_ROOT': str(args.root / 'runtime'),
        'NORDIC_SKI_DATA_ROOT': str(args.data_root),
        'NORDIC_PREDICTION_OUTPUT_ROOT': str(args.root / 'predictions'),
        'NORDIC_LOG_ROOT': str(args.root / 'logs'),
        'NORDIC_LOGICAL_DATE': args.logical_date,
        'NORDIC_N_SIMULATIONS': str(metadata['n_simulations']),
        'NORDIC_RANDOM_SEED': str(metadata['random_seed']),
    })
    for key in ('OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS', 'MKL_NUM_THREADS',
                'VECLIB_MAXIMUM_THREADS', 'NUMEXPR_NUM_THREADS'):
        env[key] = '1'
    if report['export_prepared']:
        env['NORDIC_WEEKEND_RACE_EXPORT_PLAN'] = str(args.root / 'delivery/export/plan.csv')
        env['NORDIC_WEEKEND_RACE_EXPORT_ROOT'] = str(args.root / 'delivery/exported-races')
    else:
        env.pop('NORDIC_WEEKEND_RACE_EXPORT_PLAN', None)
        env.pop('NORDIC_WEEKEND_RACE_EXPORT_ROOT', None)
    # The caller reuses the already-written event audit, never activates ambient extra exports.
    env.pop('NORDIC_WEEKEND_BUILDER_EVENT_PLAN', None)
    env.pop('NORDIC_WEEKEND_BUILDER_PROJECTIONS', None)
    command = ['Rscript', str(args.blog_root / 'content/post/cross-country/drafts/weekly-picks-simulation.R')]
    report['model'] = {'state': 'started', 'calls': 1, 'started_at': now().isoformat(),
                       'command': command, 'n_simulations': metadata['n_simulations'],
                       'random_seed': metadata['random_seed'], 'threads': 1,
                       'wall_seconds_limit': 2700}
    save()
    with (args.root / 'delivery/model.log').open('w') as log:
        subprocess.run(command, env=env, cwd=args.blog_root, check=True,
                       stdout=log, stderr=subprocess.STDOUT, timeout=2700)
    report['model'].update(state='completed', completed_at=now().isoformat())
    save()


def export_args(args):
    return SimpleNamespace(bundle=args.root / 'bundle', roster=args.root / 'roster',
        source_schedule=args.source_schedule, run_metadata=args.root / 'run_metadata.json',
        runtime=args.root / 'runtime', accepted_ski_repository=args.ski_repository,
        output=args.root / 'delivery/export', logical_date=args.logical_date,
        phase_authority=args.phase_authority, phase_authority_sha256=args.phase_authority_sha256,
        prediction_root=args.root / 'predictions', export_root=args.root / 'delivery/exported-races')



def event_readiness(args, authority, gate, masks, report, completed=None):
    """Plan from the exact schedule and ALREADY independently validated gate.

    No new source is admitted here. Unknown participation stays unknown; this
    receipt labels the conditional pool, it does not multiply place by p(start).
    """
    export.require(gate['status'] == 'participation_dependency_validated' and
                   not gate['public_fantasy_blocked'], 'normal source admission required')
    plans=[]
    receipts = output_receipts.snapshot(args.root, report) if completed is not None else None
    for event in authority['modeled_events']:
        families=[f for f in authority['families'] if f['sex']==event['sex']
                  and f['race_date']==event['race_date']
                  and f['qualification_roster_native_id']==event['source_race_id']]
        export.require(len(families)<=1,'ambiguous event readiness phase')
        family=families[0] if families else None
        identity=family['final_native_id'] if family else 'source-'+event['source_race_id']
        key=f"cross-country:{event['sex']}:{event['race_date']}:{identity}"
        members=[dict(id=a['canonical_athlete_id'], **e) for a in masks['athletes']
                 if a['sex']==event['sex'] for e in a['events'] if e['race_id']==event['source_race_id']]
        binding={'event_key':key,'gate':gate,'members':members,
                 'runtime_bindings':masks.get('bindings',{}),
                 'phase_sha256':args.phase_authority_sha256}
        source_sha=hashlib.sha256(json.dumps(binding,sort_keys=True,separators=(',',':'),allow_nan=False).encode()).hexdigest()
        roster_observation=consumed_roster(members)
        official=roster_observation['official_source']
        facts={'sport':'cross-country','sex':event['sex'],'race_date':event['race_date'],
               'event_key':key,'source_native_id':event['source_race_id'],
               'final_native_id':family['final_native_id'] if family else None,
               'format':dict(distance=event['distance'],technique=event['technique'],ms=event['ms']),
               'model_scope':'unchanged normal weekly route; no new physical-phase/progression certification',
               'schedule_sha256':export.digest(args.source_schedule),
               'phase_sha256':args.phase_authority_sha256,
               'forecast_deadline_utc':authority['forecast_deadline_utc'],
               'earliest_phase_utc':event['earliest_phase_utc']}
        capabilities={'model':True, 'race_picks':bool(family and family['model_compatible'] and event['race_date']==args.logical_date),
                      'fallback':True, 'fantasy':True}
        # 'ready' here derives from validate_participation + inspect_runtime, not
        # a caller's asserted approval bit or a merely nonempty social post.
        sources={'official':{'state':'ready' if official else 'pending','receipt_sha256':source_sha},
                 'fallback':{'state':'ready' if members and not official else 'pending',
                             'basis':'qualified_announced_projected','receipt_sha256':source_sha}}
        model = (output_receipts.model_receipt(receipts, event_key=key, source_sha256=source_sha,
                    event=facts, race_picks=capabilities['race_picks'])
                 if receipts is not None else None)
        fantasy=dict(report['products']['fantasy']) if completed is not None else None
        if fantasy and fantasy['state']=='ready':
            fantasy.update(deadline_utc=authority['fantasy_deadline_utc'],
                           receipt_sha256=export.digest(args.root/'reports/fantasy_optimizer_report.json'))
        planned=plan_event(facts,capabilities=capabilities,model=model,fantasy=fantasy,
                           clock=now().isoformat(),**sources)
        planned['roster']=roster_observation
        planned['delivery']={'generated': bool(model and model['state']=='ready'),
                             'published': False, 'live_verified': False}
        if receipts is not None:
            planned['model_receipt'] = model
            planned['output_receipts']={'schema_version':output_receipts.SCHEMA,
                'weekly':receipts['weekly'], 'daily_error':receipts.get('daily_error')}
        plans.append(planned)
    return plans


def seal_optional_capture(args):
    """Same bounded local seal as before; failure is visible and nonblocking."""
    try:
        from pipelines.cross_country_fantasy_decision_capture import main as capture_main
        code = capture_main(['--root', str(args.root), '--repository', str(args.blog_root),
                             '--ski-repository', str(args.ski_repository)])
        return {'exit_code': code, 'state': 'retained' if code == 0 else 'failed_nonblocking'}
    except Exception as exc:
        return {'exit_code': 1, 'state': 'failed_nonblocking', 'reason': type(exc).__name__}


def fantasy_product(args):
    # Normal public price adapter and DP; no model or odds requests here.
    from pipelines.cross_country_fantasy_prices import capture_and_enrich_prices
    from pipelines.cross_country_fantasy_optimizer import optimize_fantasy_teams
    meta = read(args.root / 'run_metadata.json')
    root = args.root / 'fantasy'
    price_report = args.root / 'reports/fantasy_price_report.json'
    optimizer_report = args.root / 'reports/fantasy_optimizer_report.json'
    builder_kwargs = {}
    if (args.root/'delivery/builder/prepared.json').exists():
        try:
            from pipelines import cross_country_builder_delivery as builder
            builder_kwargs = builder.price_kwargs(args)
            if builder_kwargs: builder_kwargs['now'] = now
        except Exception as exc:
            write(args.root/'delivery/builder/status.json', {'state':'failed','reason':str(exc)})
    try:
        prices = capture_and_enrich_prices(
            workbook_path=args.root / f'predictions/{args.logical_date.replace("-", "")}/weekend_fantasy_inputs.xlsx',
            logical_date=date.fromisoformat(args.logical_date), random_seed=meta['random_seed'],
            n_simulations=meta['n_simulations'], output_dir=root, report_path=price_report, **builder_kwargs)
        if builder_kwargs:
            try:
                builder.finish(args, prices, clock=now())  # Durable before optional capture/DP.
            except Exception as exc:
                write(args.root/'delivery/builder/status.json', {'state':'failed','reason':str(exc)})
    finally:
        # Preserve the before-decision capture even on the optional no-price
        # path. Raw inputs stay local; only the helper's safe metadata is uploaded.
        captured = seal_optional_capture(args)
    if prices['status'] != 'candidate':
        return {'state': 'pending', 'reason': prices.get('reason', prices['status']), 'decision_capture': captured}
    optimized = optimize_fantasy_teams(price_report_path=price_report,
        priced_input_path=root / 'fantasy_priced_inputs.json',
        logical_date=date.fromisoformat(args.logical_date), output_path=root / 'fantasy_teams.json',
        report_path=optimizer_report)
    return {'state': 'ready' if optimized['status'] == 'candidate' else 'pending',
            'reason': optimized.get('reason'), 'report': str(optimizer_report), 'decision_capture': captured}


def run(args):
    root = args.root / 'delivery'
    # A lock remains after crashes/failures. A repeated command never fits again.
    if root.exists():
        export.require((root / 'status.json').is_file(), 'incomplete attempt; inspect, do not retry')
        existing = read(root / 'status.json')
        export.require(existing.get('state') == 'closed', 'previous attempt failed or active; no automatic retry')
        export.require(existing['logical_date'] == args.logical_date, 'different existing attempt date')
        export.require(export.digest(args.root / 'run_metadata.json') == existing['run_metadata_sha256'],
                       'closed invocation changed')
        for relative, sha in existing['output_pins'].items():
            export.require(export.digest(args.root / relative) == sha, 'closed output changed')
        return existing
    root.mkdir(parents=True, exist_ok=False)
    report = {'schema_version': SCHEMA, 'logical_date': args.logical_date, 'state': 'preflight',
              'created_at': now().isoformat(), 'model': {'state': 'not_started', 'calls': 0},
              'export_prepared': False, 'publication': {'status': 'candidate_only'},
              'products': {p: {'state': 'pending', 'reason': 'not evaluated'} for p in PRODUCTS}}
    def save():
        write(root / 'status.json', report)
    save()
    try:
        meta = read(args.root / 'run_metadata.json')
        report['run_metadata_sha256'] = export.digest(args.root / 'run_metadata.json')
        export.require(meta['logical_date'] == args.logical_date and
                       type(meta['n_simulations']) is int and meta['n_simulations'] > 0 and
                       type(meta['random_seed']) is int, 'run metadata does not match')
        # Normal result-update receipts describe accepted raw/rating coverage,
        # not this forecast's roster or model admission. Pending identities in
        # another source context must not turn a valid forecast into a failed job.
        report['source_updates'], source_update_paths = runtime_observations(
            args.root, meta, args.ski_repository)
        write(root / 'source-update-observations.json', report['source_updates'])
        # No deadline/family is synthesized from today's date or a previous venue.
        if not args.phase_authority or not args.phase_authority.is_file():
            report['state'] = 'pending'
            report['reason'] = 'missing independently verified phase/deadline plan'
            save(); return report
        authority = export.load_authority(export_args(args))
        require_future(authority['forecast_deadline_utc'])
        report['forecast_deadline_utc'] = authority['forecast_deadline_utc']
        source_files = [
            Path(__file__).resolve(), Path(export.__file__).resolve(),
            Path(__file__).with_name('forecast_event_readiness.py'),
            Path(__file__).with_name('forecast_coverage.py'),
            Path(__file__).with_name('result_intake_observation.py'), *source_update_paths,
            Path(__file__).with_name('result_intake_transport.py'),
            Path(output_receipts.__file__).resolve(),
            Path(__file__).with_name('cross_country_weekend_shadow.py'),
            args.blog_root / 'content/post/cross-country/drafts/weekly-picks-simulation.R',
            args.blog_root / 'content/post/shared/sport_params.R', args.phase_authority,
            args.root / 'run_metadata.json', args.source_schedule, args.root / 'history-preparation.json',
            args.root / 'bundle/report.json', args.root / 'runtime/runtime_report.json',
            args.root / 'runtime/weekends.csv', args.root / 'runtime/startlist_weekend_men.csv',
            args.root / 'runtime/startlist_weekend_ladies.csv']
        source_files += [args.phase_authority.parent / s['file'] for s in authority['sources']]

        helper = args.blog_root / 'content/post/shared/prediction_csv.R'
        if helper.is_file():
            source_files.append(helper)
        report['source_pins'] = {str(p): export.digest(p) for p in source_files}
        # Never refit to fill a missing product if a first forecast already exists.
        key = args.logical_date.replace('-', '')
        occupied = [p for p in [args.blog_root / f'data/cross-country/drafts/race-picks/{key}',
                    args.blog_root / f'content/post/weekly-picks/{key}.md',
                    args.blog_root / f'data/fantasy-team-builder/{key}.json'] if p.exists()]
        export.require(not occupied, 'accepted first forecast exists; reuse its artifact, do not refit')
        verify_elevation_histories(args.data_root, args.root / 'history-preparation.json',
                                   date.fromisoformat(args.logical_date))
        gate = validate_participation(bundle_report=args.root / 'bundle/report.json',
            roster_root=args.root / 'roster', source_schedule=args.source_schedule,
            run_metadata=args.root / 'run_metadata.json', output=root / 'participation-before.json',
            accepted_ski_repository=args.ski_repository)
        export.require(gate['status'] == 'participation_dependency_validated' and
                       not gate['public_fantasy_blocked'], 'participation dependency blocked')
        masks_before = inspect_runtime(args.root / 'runtime', args.root / 'bundle/report.json')
        mask_report = args.root / 'reports/participation_masks.json'
        if mask_report.exists():
            export.require(read(mask_report) == masks_before, 'pre-model participation receipt differs')
        else:
            write(mask_report, masks_before)
        export.validate_modeled_schedule(args.root / 'runtime/weekends.csv', args.logical_date, authority)
        typed_preflight(args.blog_root, args.root / 'runtime', root)
        report['source_basis'] = ('official_startlists' if all(
            e['official'] for a in masks_before['athletes'] for e in a['events'])
            else 'qualified_announcements_and_historical_participation')
        # Unsupported per-race transport does not invent a phase or block weekly output.
        report['event_readiness'] = event_readiness(args, authority, gate, masks_before, report)
        write(root / 'event-readiness-before.json', report['event_readiness'])
        if any(e['generation']['state'] != 'ready' for e in report['event_readiness']):
            report['state']='pending'
            report['reason']='one shared weekly call needs admitted inputs for every modeled event'
            save(); return report
        plan = export.select_plan(export.rows(args.root / 'runtime/weekends.csv'), args.logical_date, authority)
        if getattr(args,'builder_request',None):
            try:
                from pipelines import cross_country_builder_delivery as builder
                report['products']['builder'] = builder.prepare(args, authority, plan, clock=now())
            except Exception as exc:
                report['products']['builder'] = {'state':'failed','reason':str(exc)}
            save()
        if plan:
            export.prepare(export_args(args)); report['export_prepared'] = True
        else:
            report['products']['race_picks'] = {'state': 'pending', 'reason': 'no compatible independently verified daily phase'}
        require_future(authority['forecast_deadline_utc'])
        model_once(args, report, save)
        for path, sha in report['source_pins'].items():
            export.require(export.digest(path) == sha, 'prepared source changed during model')
        verify_elevation_histories(args.data_root, args.root / 'history-preparation.json', date.fromisoformat(args.logical_date))
        after = validate_participation(bundle_report=args.root / 'bundle/report.json',
            roster_root=args.root / 'roster', source_schedule=args.source_schedule,
            run_metadata=args.root / 'run_metadata.json', output=args.root / 'reports/participation_gate_before_fantasy.json',
            accepted_ski_repository=args.ski_repository)
        export.require(after['status'] == 'participation_dependency_validated' and not after['public_fantasy_blocked']
                       and masks_before == inspect_runtime(args.root / 'runtime', args.root / 'bundle/report.json'),
                       'consumed participation changed')
        validation = root / 'weekly-validation.json'
        validate_weekend_shadow(runtime_dir=args.root / 'runtime', prediction_root=args.root / 'predictions',
            logical_date=date.fromisoformat(args.logical_date), n_simulations=meta['n_simulations'],
            random_seed=meta['random_seed'], report_path=validation, validate_fantasy_inputs=False)
        report['validation_completed_at'] = now().isoformat()
        completed = {'outputs': []}
        if report['export_prepared']:
            try:
                completed = export.finalize(export_args(args))
                report['products']['race_picks'] = {'state': 'ready', 'completion': str(root / 'export/completion.json'),
                                                    'events': completed['outputs']}
            except Exception as exc:
                report['products']['race_picks'] = {'state': 'failed', 'reason': str(exc)}
        # Persist actual validated event/output bindings BEFORE optional products.
        report['event_readiness'] = event_readiness(args, authority, after, masks_before, report, completed)
        report['receipt_projection_version'] = output_receipts.SCHEMA
        write(root / 'event-readiness-generated.json', report['event_readiness'])
        save()  # Race Picks readiness is durable BEFORE optional network/prices/DP.
        try:
            if not authority.get('fantasy_deadline_utc'):
                report['products']['fantasy'] = {'state': 'pending', 'reason': 'game selection deadline not bound by reviewed plan'}
            else:
                require_future(authority['fantasy_deadline_utc'])
                report['fantasy_deadline_utc'] = authority['fantasy_deadline_utc']
                # Full-pool game validation is independent of daily matrices.
                # Missing optional workbook cannot suppress ready Race Picks.
                validate_weekend_shadow(runtime_dir=args.root / 'runtime', prediction_root=args.root / 'predictions',
                    logical_date=date.fromisoformat(args.logical_date), n_simulations=meta['n_simulations'],
                    random_seed=meta['random_seed'], report_path=root / 'fantasy-validation.json')
                report['products']['fantasy'] = fantasy_product(args)
        except Exception as exc:
            report['products']['fantasy'] = {'state': 'failed', 'reason': str(exc)}
        builder_status = args.root/'delivery/builder/status.json'
        if builder_status.exists():
            report['products']['builder'] = read(builder_status)
            if report['products']['builder']['state']=='pending' and authority.get('fantasy_deadline_utc'):
                end=datetime.fromisoformat(authority['fantasy_deadline_utc'].replace('Z','+00:00'))
                if now()>=end:
                    report['products']['builder']={'state':'failed','reason':'game deadline passed before a valid dataset; no actionable output'}
                    write(builder_status,report['products']['builder'])
        save()
        try:
            fantasy = report['products']['fantasy']['state'] == 'ready'
            weekly_candidate = build_weekend_candidate(
                workbook_path=args.root / f'predictions/{key}/weekend_top_30_predicted_points.xlsx',
                runtime_report_path=args.root / 'runtime/runtime_report.json', validation_report_path=validation,
                logical_date=date.fromisoformat(args.logical_date), output_root=root / 'weekly-candidate',
                schedule_path=args.source_schedule,
                fantasy_report_path=args.root / 'reports/fantasy_optimizer_report.json' if fantasy else None,
                fantasy_teams_path=args.root / 'fantasy/fantasy_teams.json' if fantasy else None,
                **({'builder_report_path':args.root/'delivery/builder/status.json'} if report['products']['builder']['state']=='ready' else {}))
            report['products']['weekly'] = {'state': 'ready', 'candidate': str(root / 'weekly-candidate')}
            if report['products']['builder']['state']=='ready':
                included=weekly_candidate.get('builder',{}).get('included',False)
                report['products']['builder']['post_candidate_included']=included
                if not included:
                    report['products']['builder'].update(state='failed',dataset_state='ready',reason=weekly_candidate.get('builder',{}).get('reason','builder not included in validated post candidate'))

        except Exception as exc:
            report['products']['weekly'] = {'state': 'failed', 'reason': str(exc)}
        report['products']['market'] = {'state': 'pending', 'reason': 'separate derived-market handoff required; no collection here'}
        report['event_readiness'] = event_readiness(args, authority, after, masks_before, report, completed)
        write(root / 'event-readiness-after.json', report['event_readiness'])
        total = sum(p.stat().st_size for p in args.root.rglob('*') if p.is_file())
        export.require(total <= 256 * 1024 * 1024, 'delivery output budget exceeded')
        report['state'] = 'closed'
        report['closed_at'] = now().isoformat()
        report['output_pins'] = {str(p.relative_to(args.root)): export.digest(p)
            for sub in [root, args.root / 'predictions', args.root / 'fantasy', args.root / 'reports']
            for p in sorted(sub.rglob('*'))
            if p.is_file() and p != root / 'status.json'}
        save(); return report
    except Exception as exc:
        report['state'] = 'failed'; report['error'] = f'{type(exc).__name__}: {exc}'
        save(); raise


def qualify_builder(args):
    """Read a sealed normal run; package only into a separate fresh output root."""
    from pipelines import cross_country_builder_delivery as builder
    report=read(args.root/'delivery/status.json')
    export.require(report['state']=='closed','qualification needs a closed normal run')
    export.require(report['logical_date']==args.logical_date and args.phase_authority and args.source_schedule and args.ski_repository,'qualification date/source arguments differ or are missing')
    export.require(export.digest(args.root/'run_metadata.json')==report['run_metadata_sha256'],'closed model metadata changed')
    for rel,sha in report['output_pins'].items():
        export.require(export.digest(args.root/rel)==sha,'sealed normal output changed')
    for path,sha in report['source_pins'].items():
        export.require(export.digest(Path(path))==sha,'sealed normal source binding changed')
    export.require(args.builder_output and args.builder_request and args.builder_request_sha256,'fresh output + reviewed request required')
    destination=args.builder_output.resolve();original=args.root.resolve()
    export.require(destination!=original and original not in destination.parents and destination not in original.parents and not destination.exists(),'qualification output must be fresh and outside the sealed run')
    require_future(report['forecast_deadline_utc'])
    authority=export.load_authority(export_args(args))
    plan=export.select_plan(export.rows(args.root/'runtime/weekends.csv'),args.logical_date,authority)
    status=builder.prepare(args,authority,plan,clock=now())
    if status.get('prepared'):
        price_report=args.root/'reports/fantasy_price_report.json'
        status=builder.finish(args,read(price_report),clock=now()) if price_report.exists() else builder.save(args,{'state':'pending','reason':'saved normal price receipt absent; no acquisition in qualification'})
    # The new optional artifact cannot mutate or reseal the accepted first forecast.
    for rel,sha in report['output_pins'].items():
        export.require(export.digest(args.root/rel)==sha,'qualification changed sealed normal output')
    return status


def stage_races(root, blog):
    """Stage immutable generated candidates locally; the workflow owns Git push."""
    report = read(root / 'delivery/status.json')
    export.require(report['state'] == 'closed' and report['products']['race_picks']['state'] == 'ready', 'Race Picks not ready')
    require_future(report['forecast_deadline_utc'])
    for path, sha in report['source_pins'].items():
        export.require(export.digest(path) == sha, 'accepted producer source changed')
    for relative, sha in report['output_pins'].items():
        export.require(export.digest(root / relative) == sha, 'candidate output changed')
    if report.get('receipt_projection_version') == output_receipts.SCHEMA:
        receipts = output_receipts.snapshot(root, report)
        export.require(receipts['weekly']['state']=='ready' and not receipts.get('daily_error')
                       and receipts['daily'] and all(v['state']=='ready' for v in receipts['daily'].values()),
                       'actual normal output receipts no longer validate')
    completion = read(root / 'delivery/export/completion.json')
    source = root / 'delivery/export/publication'
    key = report['logical_date'].replace('-', '')
    targets = [(source / e['json_file'], blog / f'data/cross-country/drafts/race-picks/{key}' / e['json_file'])
               for e in completion['outputs']]
    publication = completion['publication']
    targets.append((source / publication['fragment_file'], blog / publication['fragment_destination']))
    # An accepted official table/fragment always wins. No partial overwrite.
    export.require(not any(dest.exists() for _, dest in targets), 'accepted forecast already exists')
    for src, dest in targets:
        dest.parent.mkdir(parents=True, exist_ok=True); shutil.copyfile(src, dest)
    return [str(dest.relative_to(blog)) for _, dest in targets]


def check_weekly_publication(root, blog):
    report = read(root / 'delivery/status.json')
    export.require(report['state'] == 'closed' and report['products']['weekly']['state'] == 'ready',
                   'weekly candidate not ready')
    require_future(report['forecast_deadline_utc'])
    if report['products']['fantasy']['state'] == 'ready' or report['products'].get('builder',{}).get('state') == 'ready':
        require_future(report['fantasy_deadline_utc'])
    for path, sha in report['source_pins'].items():
        export.require(export.digest(path) == sha, 'accepted producer source changed')
    key = report['logical_date'].replace('-', '')
    export.require(not (blog / f'content/post/weekly-picks/{key}.md').exists(),
                   'accepted weekly forecast exists; never replace')
    for relative, sha in report['output_pins'].items():
        export.require(export.digest(root / relative) == sha, 'closed weekly output changed')


def admit_market(root, handoff, sha):
    """Validate supplied derived comparisons only; never collect or de-vig odds.

    This is a staging seam for the separately owned market producer. It does not
    overwrite a race fragment or publish anything, including after a late handoff.
    """
    export.require(export.digest(handoff) == sha, 'independent market handoff pin differs')
    report = read(root / 'delivery/status.json'); supplied = read(handoff)
    export.require(report['state'] == 'closed' and report['products']['race_picks']['state'] == 'ready',
                   'market comparison needs validated model tables')
    export.require(supplied.get('schema_version') == 'nordicnumbers.xc-derived-market-handoff/v1'
                   and supplied.get('logical_date') == report['logical_date'], 'wrong market event date/schema')
    require_future(report['forecast_deadline_utc'])
    captured = datetime.fromisoformat(supplied['captured_at'].replace('Z', '+00:00'))
    deadline = datetime.fromisoformat(report['forecast_deadline_utc'].replace('Z', '+00:00'))
    export.require(captured.tzinfo is not None and captured <= now() < deadline, 'invalid market capture time')
    completion = read(root / 'delivery/export/completion.json')
    models = {e['event']['final_native_id']: e for e in completion['outputs']}
    verified = []
    tables = supplied.get('tables', [])
    export.require(tables, 'empty derived market handoff')
    seen = set()
    for table in tables:
        native, target = table['final_native_id'], table['target']
        export.require((native, target) not in seen and native in models and target in ('Win', 'Podium', 'Top-10'),
                       'duplicate or unsupported market event/target')
        seen.add((native, target)); model = models[native]
        source = root / 'delivery/export/publication' / model['json_file']
        export.require(export.digest(source) == table['model_json_sha256'] == model['json_sha256'], 'market forecast hash differs')
        doc = read(source); column = doc['headers'].index(target)
        by_id = {str(row[1]): row for row in doc['rows']}
        rows = []; ids = set()
        for row in table['rows']:
            ident = str(row['id'])
            export.require(ident in by_id and ident not in ids, 'unmatched or duplicate market athlete')
            ids.add(ident); actual = by_id[ident]
            export.require(Decimal(str(row['model_percent'])) == Decimal(str(actual[column])), 'model probability changed in market table')
            books = row['book_count']; implied = row['median_implied_percent']
            export.require(type(books) is int and books >= 0, 'invalid book coverage')
            if books == 0:
                export.require(implied is None, 'unknown market must be null')
            else:
                value = Decimal(str(implied))
                export.require(value.is_finite() and 0 <= value <= 100, 'invalid implied threshold percent')
            rows.append([actual[0], actual[1], actual[2], row['model_percent'], implied, books])
        export.require(rows, 'empty matched market table')
        verified.append({'final_native_id': native, 'target': target, 'model_json_sha256': model['json_sha256'],
            'headers': ['Athlete', 'ID', 'Nation', 'Model %', 'Median bookmaker implied %', 'Books'], 'rows': rows})
    target = root / 'delivery/market-candidate.json'
    export.require(not target.exists(), 'first derived market handoff already retained')
    write(target, {'captured_at': supplied['captured_at'], 'tables': verified,
        'attribution': {'label': 'Odds-API.io', 'url': 'https://odds-api.io/', 'nofollow': False},
        'disclosure': 'Bookmaker margin included; not de-vigged or normalized. Partial coverage; missing null. No fair-probability or expected-return claim.'})
    report['products']['market'] = {'state': 'ready', 'handoff_sha256': sha,
        'candidate': str(target), 'publication': 'separate derived-only staging; no remote write'}
    report['output_pins'][str(target.relative_to(root))] = export.digest(target)
    for event in report.get('event_readiness', []):
        matches=[t for t in verified if t['final_native_id']==event['event']['final_native_id']]
        if matches:
            event['products']['market']={'state':'ready','reason':'existing derived-market validator passed',
                'receipt_sha256':sha,'targets':[t['target'] for t in matches]}
    matrix=root/'delivery/event-readiness-after.json'
    if matrix.is_file():
        write(matrix, report['event_readiness'])
        report['output_pins'][str(matrix.relative_to(root))]=export.digest(matrix)
    write(root / 'delivery/status.json', report)
    return report['products']['market']


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('command', choices=['run', 'stage-races', 'check-weekly-publication', 'admit-market', 'qualify-builder'])
    for name in ['root', 'blog-root']:
        p.add_argument('--' + name, type=Path, required=True)
    for name in ['data-root', 'source-schedule', 'ski-repository', 'phase-authority']:
        p.add_argument('--' + name, type=Path)
    p.add_argument('--logical-date'); p.add_argument('--phase-authority-sha256')
    p.add_argument('--builder-request',type=Path); p.add_argument('--builder-request-sha256'); p.add_argument('--builder-output',type=Path)
    p.add_argument('--market-handoff', type=Path); p.add_argument('--market-handoff-sha256')
    a = p.parse_args()
    for key, value in vars(a).items():
        if isinstance(value, Path): setattr(a, key, value.resolve())
    if a.command == 'qualify-builder':
        print(json.dumps(qualify_builder(a))); return
    if a.command == 'stage-races':
        print(json.dumps(stage_races(a.root, a.blog_root))); return
    if a.command == 'check-weekly-publication':
        check_weekly_publication(a.root, a.blog_root); return
    if a.command == 'admit-market':
        export.require(a.market_handoff and a.market_handoff_sha256, 'exact derived handoff pin required')
        print(json.dumps(admit_market(a.root, a.market_handoff, a.market_handoff_sha256))); return
    p.error('run requires data-root, source-schedule, ski-repository, logical-date') if not all(
        [a.data_root, a.source_schedule, a.ski_repository, a.logical_date]) else None
    report = run(a)
    if os.environ.get('GITHUB_OUTPUT'):
        with open(os.environ['GITHUB_OUTPUT'], 'a') as f:
            for product in PRODUCTS:
                f.write(f'{product}_ready={str(report["products"].get(product, {}).get("state") == "ready").lower()}\n')
    print(json.dumps(report, indent=2))


if __name__ == '__main__':
    main()
