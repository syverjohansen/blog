"""Seal existing weekend inputs before optimization; never acquire, fit or score.

Supplemental evaluation evidence only. A captured bundle is not independently
certified as historical/pre-deadline evidence and cannot change production gates.
"""
from __future__ import annotations

import argparse
import csv
from datetime import date, datetime, timezone
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import subprocess
import sys
import time
from urllib.parse import parse_qs, urlparse

from pipelines.cross_country_fantasy_contract import BUDGET, TEAM_SIZE, ATHLETES_PER_SEX
from pipelines.cross_country_fantasy_optimizer import _normalized_rows, FantasyOptimizerError
from pipelines.cross_country_participation_gate import inspect_runtime

SCHEMA = 'nordicnumbers.cross-country-fantasy-decision-input-capture/v1'
MAX_POOL_ROWS = 4096
MAX_EVENT_ROWS = 24576
MAX_FILE_BYTES = 16 * 1024 * 1024
MAX_TOTAL_BYTES = 64 * 1024 * 1024
WALL_SECONDS = 30
SOURCE_FILES = (
    '.github/workflows/cross-country-weekend-shadow.yml',
    'pipelines/cross_country_fantasy_decision_capture.py',
    'pipelines/cross_country_fantasy_contract.py',
    'pipelines/cross_country_fantasy_optimizer.py',
    'pipelines/cross_country_fantasy_prices.py',
    'pipelines/cross_country_participation_gate.py',
    'pipelines/cross_country_weekend_delivery.py',
    'content/post/cross-country/drafts/weekly-picks-simulation.R',
    'content/post/shared/sport_params.R',
    'content/post/shared/prediction_csv.R',
)


class CaptureError(ValueError):
    pass


def need(ok):
    if not ok: raise CaptureError('evaluation input capture validation failed')


def sha(raw):
    return hashlib.sha256(raw).hexdigest()


def encode(value):
    return (json.dumps(value, sort_keys=True, indent=2, allow_nan=False)+'\n').encode()


def decode(raw):
    def unique(items):
        out = {}
        for key, value in items:
            need(key not in out); out[key] = value
        return out
    return json.loads(raw, object_pairs_hook=unique, parse_constant=lambda _: need(False))


def git(repo, *args):
    return subprocess.check_output(['git', '-C', str(repo), *args], stderr=subprocess.DEVNULL, timeout=5)


def write_receipt(destination, report):
    raw = encode(report)
    temp = destination/'capture.json.tmp'
    temp.write_bytes(raw); os.replace(temp, destination/'capture.json')
    # The repository is public. Upload only this closed projection, never the
    # local seal manifest, identities, raw subjects, or arbitrary report fields.
    public = {
        'schema_version': 'nordicnumbers.fantasy-evaluation-capture-metadata/v1',
        'status': 'metadata_only', 'local_capture_status': report['status'],
        'reason_code': report['reason_code'], 'local_manifest_sha256': sha(raw),
        'historical_evaluation_eligible': False,
        'raw_capture_upload_enabled': False,
        'independent_input_retention_operational': False,
        'audience_status': 'required_private_retention_audience_not_verified',
        'model_calls': 0, 'optimizer_calls': 0, 'scoring_calls': 0,
    }
    target = destination.parent/'evaluation_capture_metadata.json'
    metadata_temp = destination.parent/'evaluation_capture_metadata.json.tmp'
    metadata_temp.write_bytes(encode(public)); os.replace(metadata_temp, target)


def base_receipt():
    return {'schema_version': SCHEMA, 'status': 'failed', 'reason_code': 'input_capture_failed',
        'historical_evaluation_eligible': False, 'publication_policy_changed': False,
        'model_calls': 0, 'optimizer_calls': 0, 'scoring_calls': 0,
        'evidence': {key: {'status': 'unknown', 'value': None, 'source_sha256': None} for key in
            ('official_deadline', 'official_rules_version', 'exact_game_roster_constraints',
             'terminal_tie_settlement', 'independent_predecision_retention', 'settled_game_truth')},
        'current_optimizer_constraints': {'authority': 'internal_optimizer_not_game_certification',
            'budget': BUDGET, 'team_size': TEAM_SIZE, 'men': ATHLETES_PER_SEX, 'ladies': ATHLETES_PER_SEX}}


def capture(root: Path, repository: Path, ski_repository: Path, execution: dict):
    """One new immutable attempt directory, static failed receipt on input error.

    Exit status belongs to evaluation capture only; the normal delivery controller
    retains failure without blocking optimization or validated Race Picks. Refuse to overwrite any old attempt.
    """
    root = root.resolve(); repository = repository.resolve()
    output = root/'evaluation_capture'
    output.mkdir(mode=0o700, exist_ok=False)
    report = base_receipt(); write_receipt(output, report)
    start = time.monotonic(); buffers = {}; paths = {}; total = 0

    def snapshot(logical, source=None):
        nonlocal total
        need(time.monotonic()-start < WALL_SECONDS)
        need(logical not in buffers)
        p = (source if source is not None else root/logical)
        need(p.resolve().is_relative_to((repository if source is not None else root).resolve()))
        need(not p.is_symlink())
        with p.open('rb') as handle: raw = handle.read(MAX_FILE_BYTES+1)
        need(len(raw) <= MAX_FILE_BYTES)
        total += len(raw); need(total <= MAX_TOTAL_BYTES)
        buffers[logical] = raw; paths[logical] = p
        return raw

    try:
        # Missing/invalid price report is a failed capture. A valid noncandidate
        # report is the existing optional no-price path, not a capture failure.
        price_raw = snapshot('reports/fantasy_price_report.json'); price = decode(price_raw)
        need(type(price) is dict and price.get('schema_version') == 'nordicnumbers.cross-country-fantasy-price-report/v1')
        need(price.get('status') in {'candidate', 'unavailable', 'blocked'})
        need(type(price.get('logical_date')) is str and date.fromisoformat(price['logical_date']).isoformat() == price['logical_date'])
        need(price.get('publication') == {'status':'disabled'})
        if price['status'] != 'candidate':
            report.update(status='not_applicable', reason_code='no_priced_candidate')
            write_receipt(output, report); return report
        need(type(execution) is dict and set(execution) == {'repository', 'workflow_ref', 'workflow_sha', 'run_id', 'run_attempt'})
        need(execution['repository'] == 'syverjohansen/blog')
        for key in ('run_id', 'run_attempt'): need(type(execution[key]) is str and re.fullmatch(r'[1-9][0-9]{0,19}', execution[key]) is not None)
        need(type(execution['workflow_ref']) is str and re.fullmatch(r'syverjohansen/blog/\.github/workflows/cross-country-weekend-shadow\.yml@refs/(?:heads|tags)/[A-Za-z0-9_./-]{1,160}', execution['workflow_ref']) is not None)
        revision = git(repository, 'rev-parse', 'HEAD').decode().strip()
        need(execution['workflow_sha'] == revision)
        meta = decode(snapshot('run_metadata.json'))
        need(meta['schema_version'] == 'nordicnumbers.cross-country-weekend-run/v1' and meta['blog_commit'] == revision)
        need(meta['ski_commit'] == git(ski_repository, 'rev-parse', 'HEAD').decode().strip())
        logical_date = date.fromisoformat(meta['logical_date']); key = logical_date.strftime('%Y%m%d')
        need(price['logical_date'] == logical_date.isoformat() and price['publication'] == {'status': 'disabled'})
        for field in ('n_simulations', 'random_seed'): need(type(meta[field]) is int)
        need(meta['n_simulations'] > 0)
        priced = decode(snapshot('fantasy/fantasy_priced_inputs.json'))
        need(priced['schema_version'] == 'nordicnumbers.cross-country-fantasy-priced-input/v2')
        need(priced['logical_date'] == meta['logical_date'] and priced['publication'] == {'status': 'disabled'})
        need(type(priced['rows']) is list and 16 <= len(priced['rows']) <= MAX_POOL_ROWS)
        normalized = _normalized_rows(priced)  # validation only; never optimizes
        need(len({(r['sex'], r['canonical_athlete_id']) for r in normalized}) == len(normalized))
        pool = {str(r['fis_code']): r for r in normalized}
        need(len(pool) == price['outputs']['fantasy_priced_inputs.json']['rows'] == price['plan']['priced_prediction_count'])
        need(sha(buffers['fantasy/fantasy_priced_inputs.json']) == price['outputs']['fantasy_priced_inputs.json']['sha256'])
        price_bytes = snapshot('fantasy/fantasy_xc_prices.json')
        need(sha(price_bytes) == price['source']['sha256'] == priced['price_source']['sha256'] == price['outputs']['fantasy_xc_prices.json']['sha256'])
        captured_prices = decode(price_bytes); need(type(captured_prices) is list and len(captured_prices) <= MAX_POOL_ROWS)
        price_index = {}
        for row in captured_prices:
            code = str(row['athlete_id']); need(code not in price_index); price_index[code] = row
        for code, row in pool.items():
            actual = price_index[code]
            need(actual['active'] is True and actual['is_team'] is False and type(actual['price']) is int and actual['price'] == row['price'])
            need(str(actual['gender']).lower() in ({'m'} if row['sex'] == 'M' else {'f', 'l'}))
        workbook = f'predictions/{key}/weekend_fantasy_inputs.xlsx'
        snapshot(workbook)
        need(sha(buffers[workbook]) == price['input']['sha256'] == priced['prediction_source']['sha256'])
        need(price['input']['file'] == priced['prediction_source']['file'] == 'weekend_fantasy_inputs.xlsx')
        for field in ('n_simulations', 'random_seed'): need(priced['prediction_source'][field] == meta[field])
        fixed = ('runtime/runtime_report.json', 'runtime/weekends.csv', 'runtime/startlist_weekend_men.csv',
                 'runtime/startlist_weekend_ladies.csv', 'bundle/report.json', 'reports/participation_masks.json',
                 'roster/participation-handoff.json', 'reports/participation_gate_before_fantasy.json')
        for name in fixed: snapshot(name)
        audit_name = f'predictions/{key}/weekend_points_audit.csv'; snapshot(audit_name)
        for name in SOURCE_FILES:
            # Artifact actions exclude hidden directories; retain the workflow
            # under a nonhidden logical subject and bind its original Git path.
            logical = 'code/workflows/cross-country-weekend-shadow.yml' if name.startswith('.github/') else 'code/'+name
            snapshot(logical, repository/name)
            need(buffers[logical] == git(repository, 'show', revision+':'+name))
        need(buffers['code/pipelines/cross_country_fantasy_decision_capture.py'] == Path(__file__).read_bytes())
        import pipelines.cross_country_fantasy_contract as loaded_contract
        need(buffers['code/pipelines/cross_country_fantasy_contract.py'] == Path(loaded_contract.__file__).read_bytes())
        staged = output/'inputs'; staged.mkdir()
        for name, raw in buffers.items():
            target = staged/name; target.parent.mkdir(parents=True, exist_ok=True); target.write_bytes(raw)
        need(type(decode(buffers['runtime/runtime_report.json'])) is dict)
        need(type(decode(buffers['bundle/report.json'])) is dict)
        inspected = inspect_runtime(staged/'runtime', staged/'bundle/report.json')
        need(inspected == decode(buffers['reports/participation_masks.json']))
        runtime = decode(buffers['runtime/runtime_report.json']); need(runtime['logical_date'] == meta['logical_date'])
        gate = decode(buffers['reports/participation_gate_before_fantasy.json'])
        need(gate['schema_version'] == 'nordicnumbers.cross-country-weekend-participation-gate/v1' and
             gate['status'] == 'participation_dependency_validated' and gate['public_fantasy_blocked'] is False and gate['errors'] == [])
        need(gate['inputs']['bundle_report'] == sha(buffers['bundle/report.json']) and gate['inputs']['run_metadata'] == sha(buffers['run_metadata.json']))
        if 'handoff' in gate['inputs']:
            need(gate['inputs']['handoff'] == sha(buffers['roster/participation-handoff.json']))
        handoff = decode(buffers['roster/participation-handoff.json'])
        # The existing production participation gate has already authenticated
        # handoff freshness/source semantics. Seal its exact consumed bytes;
        # do not create a second weaker roster-approval protocol here.
        need(type(handoff) is dict)
        order = {'M': [], 'L': []}; registry = []
        for event in csv.DictReader(io.StringIO(buffers['runtime/weekends.csv'].decode())):
            sex = event['Sex']; need(sex in order)
            ids = parse_qs(urlparse(event['Startlist']).query).get('raceid', [])
            need(len(ids) == 1 and ids[0].isdigit())
            native = ids[0]; need(native not in order[sex])
            need(event['Date'] == meta['logical_date'])
            race_date = date.fromisoformat(event['Race_Date'])
            need(0 <= (race_date-logical_date).days <= 2)
            order[sex].append(native)
            registry.append({'sex': sex, 'native_event_id': native, 'race_index': len(order[sex]), 'race_date': race_date.isoformat(),
                             'source_mode': runtime['event_modes'][sex+'/'+native]})
        need(1 <= len(registry) <= 6 and {r['sex']+'/'+r['native_event_id'] for r in registry} == set(runtime['event_modes']))
        bundle = decode(buffers['bundle/report.json'])
        need(bundle['logical_date'] == meta['logical_date'] and type(bundle['events']) is list and len(bundle['events']) == len(registry))
        event_sources = {}
        for event in bundle['events']:
            key = event['sex']+'/'+event['race_id']; need(key not in event_sources)
            need(type(event['source_sha256']) is str and re.fullmatch(r'[0-9a-f]{64}', event['source_sha256']) is not None)
            event_sources[key] = event['source_mode']
        need(event_sources == runtime['event_modes'])
        runtime_native = {}
        for sex, gender in (('M','men'),('L','ladies')):
            for row in csv.DictReader(io.StringIO(buffers['runtime/startlist_weekend_'+gender+'.csv'].decode())):
                k = (sex,row['ID']); need(k not in runtime_native); runtime_native[k] = row['FIS_Code']
        masks = {(a['sex'], a['canonical_athlete_id']): a for a in inspected['athletes']}
        reader = csv.DictReader(io.StringIO(buffers[audit_name].decode())); seen = set(); count = 0
        required = {'schema_version', 'logical_date', 'sex', 'race_index', 'canonical_athlete_id', 'fis_code',
                    'participation_source', 'known_status', 'source_known', 'official', 'announced', 'confirmed_entry',
                    'q_before_quota', 'q_after_quota', 'modelled_row',
                    'scoring_target', 'conditional_wc_finish_points_score', 'participation_adjusted_wc_finish_points_estimate'}
        need(required <= set(reader.fieldnames or []) and len(reader.fieldnames) == len(set(reader.fieldnames)))
        for row in reader:
            count += 1; need(count <= MAX_EVENT_ROWS and None not in row)
            sex = row['sex']; index = int(row['race_index']); identity = row['canonical_athlete_id']
            need(row['schema_version'] == 'nordicnumbers.xc-weekend-points-audit/v1' and row['logical_date'] == meta['logical_date'])
            need(sex in order and 1 <= index <= len(order[sex]))
            k = (sex, identity, index); need(k not in seen); seen.add(k)
            mask = masks[(sex, identity)]['events'][index-1]
            need(mask['race_id'] == order[sex][index-1])
            expected_source = 'official_event' if mask['official'] else 'announced_event' if mask['announced'] else 'legacy_or_historical_fallback'
            need(row['participation_source'] == expected_source)
            q = None if row['q_after_quota'] == '' else float(row['q_after_quota'])
            before = None if row['q_before_quota'] == '' else float(row['q_before_quota'])
            need(q is not None and math.isfinite(q) and 0 <= q <= 1)
            need(before is not None and math.isfinite(before) and 0 <= before <= 1)
            need(row['known_status'] == ('UNKNOWN' if mask['probability'] is None else 'IN' if mask['probability'] else 'OUT'))
            need(mask['probability'] is None or q == mask['probability'])
            known = mask['probability'] is not None
            expected_flags = {'source_known': known, 'official': mask['official'],
                              'announced': mask['announced'], 'confirmed_entry': known and q == 1}
            for flag, expected in expected_flags.items():
                need(row[flag] == ('TRUE' if expected else 'FALSE'))
            need(not known or before == mask['probability'])
            code = row['fis_code']; need(code == runtime_native[(sex,identity)])
            if code in pool: need(pool[code]['canonical_athlete_id'] == identity and pool[code]['sex'] == sex)
            need(row['modelled_row'] in {'TRUE', 'FALSE'} and row['scoring_target'] == 'WC_finish_points_score')
            mu = None if row['conditional_wc_finish_points_score'] == '' else float(row['conditional_wc_finish_points_score'])
            points = None if row['participation_adjusted_wc_finish_points_estimate'] == '' else float(row['participation_adjusted_wc_finish_points_estimate'])
            for v in (mu, points): need(v is None or math.isfinite(v) and v >= 0)
            if row['modelled_row'] == 'TRUE': need(mu is not None and points is not None and math.isclose(mu*q, points, rel_tol=1e-10, abs_tol=1e-10))
            else: need(mu is None and (points == 0 if q == 0 else points is None))
        expected_keys = {(sex, identity, i+1) for sex, identity in masks for i in range(len(order[sex]))}
        need(seen == expected_keys)
        for row in pool.values():
            need(runtime_native[(row['sex'],row['canonical_athlete_id'])] == row['fis_code'])
            need(all((row['sex'], row['canonical_athlete_id'], i+1) in seen for i in range(len(order[row['sex']]))))
        # Detect mutations during capture. Evaluation binds immutable staged
        # bytes, not mutable paths later used by ordinary production steps.
        for name, p in paths.items():
            with p.open('rb') as handle: current = handle.read(MAX_FILE_BYTES+1)
            need(current == buffers[name])
        need(time.monotonic()-start < WALL_SECONDS)
        report.update(status='captured', reason_code='inputs_sealed_evaluation_evidence_unknown',
            execution=execution, source_revision=revision, ski_revision=meta['ski_commit'], logical_date=meta['logical_date'],
            sealed_at=datetime.now(timezone.utc).isoformat(),
            forecast_representation='WC_finish_points_score_surrogate_not_game_payoff_certification',
            ordered_priced_pool=[{'sex': row['sex'], 'canonical_athlete_id': row['canonical_athlete_id'], 'fis_code': str(row['fis_code'])} for row in priced['rows']],
            coverage={'priced_pool_rows':len(pool), 'audit_event_rows':count, 'runtime_athletes':len(masks)},
            event_registry=registry, optimizer_settings={'objectives':['normal','safe','upside','sprint','distance'],
                'seed':meta['random_seed'],'simulations':meta['n_simulations'],'ties':'objective_desc_cost_asc_fis_codes_lexicographic'},
            subjects=[{'file':name,'bytes':len(raw),'sha256':sha(raw)} for name,raw in buffers.items()],
            code_source_paths={'code/workflows/cross-country-weekend-shadow.yml': '.github/workflows/cross-country-weekend-shadow.yml'},
            caps={'pool_rows':MAX_POOL_ROWS,'event_rows':MAX_EVENT_ROWS,'subject_bytes':MAX_FILE_BYTES,'total_bytes':MAX_TOTAL_BYTES,'wall_seconds':WALL_SECONDS})
        write_receipt(output, report); return report
    except (CaptureError, OSError, ValueError, TypeError, KeyError, IndexError, ArithmeticError, csv.Error, FantasyOptimizerError, subprocess.SubprocessError):
        # Input bodies, source paths and chained exception text remain private.
        # Remove incomplete staged payloads from a failed capture: the static
        # failed receipt is retained, never a falsely successful partial seal.
        import shutil
        if (output/'inputs').exists(): shutil.rmtree(output/'inputs')
        report = base_receipt(); write_receipt(output, report); return report


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--root', type=Path, required=True)
    parser.add_argument('--repository', type=Path, required=True)
    parser.add_argument('--ski-repository', type=Path, required=True)
    args = parser.parse_args(argv)
    execution = {key: os.environ.get(env, '') for key,env in
        [('repository','GITHUB_REPOSITORY'),('workflow_ref','GITHUB_WORKFLOW_REF'),
         ('workflow_sha','GITHUB_SHA'),('run_id','GITHUB_RUN_ID'),('run_attempt','GITHUB_RUN_ATTEMPT')]}
    try:
        report = capture(args.root, args.repository, args.ski_repository, execution)
    except (OSError, ValueError):
        print('Evaluation input capture failed; existing attempt was not replaced.', file=sys.stderr); return 1
    print('Evaluation input capture: '+report['status'])
    return 1 if report['status'] == 'failed' else 0


if __name__ == '__main__': raise SystemExit(main())
