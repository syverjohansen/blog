"""Opt-in annual Tour direct-point build. Planning is default; outputs are drafts.

No acquisition, rating updates, Git writes, account action or deployment. External
scheduler admission is still required for numerical work. Nonfictional execution
also requires the exact externally bound unpublished operation/model receipt.
"""
from __future__ import annotations

import argparse
import copy
import csv
import hashlib
import importlib
import json
import os
from pathlib import Path
import subprocess
import sys
from datetime import date, datetime, timezone

from pipelines.cross_country_tour_point_contract import Held, canonical, persist, utc
from pipelines.cross_country_tour_features import project, save_projection, read_saved_roles, write_csv
from pipelines.cross_country_tour_direct_points import (
    SCHEMA, OBJECTIVE, build_direct, consume_direct, write_direct_post,
    validate_form_provenance, DELIVERY_MODE, DELIVERY_STATUS,
)
from pipelines.cross_country_tour_query import input_contract, write_query_contract

MODEL_VERSION = 'TOUR_FINAL_FIS50_ELO_FC_V2_PERSONAL_HISTORY_Q1'
ASSETS = Path(__file__).parent / 'resources/tour_fantasy_history_v2'


def sha(body):
    return hashlib.sha256(body).hexdigest()


def authenticated(descriptor):
    """Only named local immutable artifacts; never fetch missing objects."""
    path = Path(descriptor['path']).resolve(strict=True)
    if not path.is_file() or path.is_symlink():
        raise Held('local regular input required')
    before = path.stat()
    body = path.read_bytes()
    after = path.stat()
    keys = ('st_dev', 'st_ino', 'st_size', 'st_mtime_ns', 'st_ctime_ns')
    if (len(body) != descriptor['bytes'] or sha(body) != descriptor['sha256']
            or any(getattr(before, k) != getattr(after, k) for k in keys)):
        raise Held('named input hash/size/stat changed: ' + str(path))
    return path, body


def inspect_manifest(manifest):
    if (manifest.get('schema') != 'nordicnumbers.tour-fantasy-run/v1'
            or type(manifest.get('fixture')) is not bool
            or manifest.get('publication') != 'disabled'
            or manifest.get('model_version') != MODEL_VERSION):
        raise Held('unsupported run/model/publication contract')
    plan = manifest['plan']
    if not isinstance(manifest.get('run_id'), str) or not manifest['run_id'] or '/' in manifest['run_id']:
        raise Held('explicit single-component annual run ID required')
    if plan.get('fixture') is not manifest['fixture']:
        raise Held('fixture mismatch')
    query = next(c for c in plan['contexts'] if c['edition'] == plan['query_edition'])
    if (type(manifest['diagnostics'].get('simulations')) is not int
            or not 1 <= manifest['diagnostics']['simulations'] <= 10000
            or type(manifest['diagnostics'].get('seed')) is not int
            or type(manifest['runtime'].get('model_timeout_seconds')) is not int
            or not 1 <= manifest['runtime']['model_timeout_seconds'] <= 60):
        raise Held('bounded actual model runtime and seeded diagnostics required')
    if len({c['edition'] for c in plan['contexts']}) != len(plan['contexts']):
        raise Held('duplicate context edition')
    if (not manifest.get('game_selection_id') or not manifest.get('scoring_version')
            or set(manifest.get('first_race_sources', {})) != {'M', 'L'}
            or len(plan['rules'].get('rank_awards', [])) != 50):
        raise Held('annual field/game/rules binding required')
    if utc(manifest['price_capture_utc']) > utc(manifest['information_cutoff']):
        raise Held('price capture after information cutoff')
    if utc(manifest['information_cutoff']) > utc(manifest['as_of']):
        raise Held('information cutoff exceeds as-of')
    if utc(manifest['as_of']) >= utc(manifest['lock']):
        raise Held('locked manifest')
    if date.fromisoformat(query['opening']).year != plan['query_edition']:
        raise Held('query edition/opener mismatch')
    return query


def registry_api(manifest):
    descriptor = manifest['ski_code']
    root = Path(descriptor['root']).resolve(strict=True)
    ref = descriptor['ref']
    for entry in descriptor['members']:
        path = root / entry['path']
        _, body = authenticated({**entry, 'path': str(path)})
        result = subprocess.run(['git', '-C', str(root), 'show', ref + ':' + entry['path']],
                                capture_output=True, check=True,
                                env={**os.environ, 'GIT_NO_LAZY_FETCH': '1'}, timeout=10)
        if result.stdout != body:
            raise Held('Ski code does not match exact source revision')
    code = root / 'elo/python/ski/polars'
    sys.path.insert(0, str(code))
    importlib.invalidate_caches()
    from cross_country_archive_identity import read_registry
    from cross_country_athlete_registry import lookup
    return read_registry, lookup


def registry_candidate_index(registry):
    """Index the globally validated canonical view; the existing API still decides.

    Include every reviewed alias endpoint/target for every query, plus transitive
    exact-ID neighbors. This retains global alias and cross-sex conflict guards.
    """
    from cross_country_athlete_registry import IDENTIFIERS, FIS_SOURCE_ALIASES, resolve_local_id
    index = {}
    def key(sector, sex, field, value):
        return (sector, sex if field in {'canonical_athlete_id', 'firstskisport_id'} else None, field, value)
    for i, row in enumerate(registry):
        for field in IDENTIFIERS:
            if row.get(field):
                index.setdefault(key(row.get('sector', 'CC'), row['sex'], field, row[field]), set()).add(i)
    def closure(seeds):
        selected = set(seeds); pending = list(selected)
        while pending:
            row = registry[pending.pop()]
            for field in IDENTIFIERS:
                for i in index.get(key(row.get('sector', 'CC'), row['sex'], field, row.get(field)), ()):
                    if i not in selected:
                        selected.add(i); pending.append(i)
        return selected
    permanent = set()
    for alias in FIS_SOURCE_ALIASES:
        for field in ('fis_competitor_id', 'fis_code'):
            permanent.update(index.get(key(alias['sector'], alias['sex'], field, alias[field]), ()))
        permanent.update(index.get(key(alias['sector'], alias['sex'], 'canonical_athlete_id', alias['canonical_athlete_id']), ()))
    permanent = closure(permanent)
    audit = {'global_reader_invocations': 1, 'full_registry_rows': len(registry),
             'permanent_alias_closure_rows': len(permanent), 'lookup_input_rows': [],
             'global_validation_scope': 'one read_registry phase; maintained internal validations preserved',
             'identity_decider': 'unchanged maintained lookup on complete typed candidate closure'}
    def candidates(*, sex, identifiers):
        selected = set(permanent)
        for field, value in identifiers.items():
            selected.update(index.get(key('CC', sex, field, value), ()))
            if field in {'canonical_athlete_id', 'firstskisport_id'} and value:
                target = resolve_local_id(value, sex=sex, sector='CC')
                selected.update(index.get(key('CC', sex, 'canonical_athlete_id', target), ()))
        selected = closure(selected)
        audit['lookup_input_rows'].append(len(selected))
        return [registry[i] for i in sorted(selected)]
    return candidates, audit


def progress(stage, **facts):
    print(json.dumps({'tour_fantasy_stage': stage, **facts}, sort_keys=True), file=sys.stderr, flush=True)


def select_current_field(manifest, plan, *, api=None):
    """Authenticate model identity only AFTER the delivery's exact native price gate."""
    from pipelines.cross_country_fantasy_prices import _active_priced_predictions
    read_registry, lookup = api if api is not None else registry_api(manifest)
    inputs = manifest['inputs']
    for role in ['legacy_registry', 'unified_registry', 'prices']:
        authenticated(inputs[role])
    legacy = Path(inputs['legacy_registry']['path']).resolve()
    if legacy.name != 'fis_identity_registry.csv' or legacy.with_name('athlete_registry.csv') != Path(inputs['unified_registry']['path']).resolve():
        raise Held('reconciled registry pair must be explicit siblings')
    delivery = manifest.get('purpose') == 'FANTASY_POST_DELIVERY'
    policy = 'EXACT_OFFICIAL_FIS_CODE_ACTIVE_PRICE_V1'
    if delivery and manifest.get('game_price_policy') != policy:
        raise Held('exact official-code delivery price policy required')
    prices = json.loads(authenticated(inputs['prices'])[1])
    if not isinstance(prices, list):
        raise Held('price capture must be an athlete array')
    price_groups = {}
    for row in prices:
        if row.get('active') is True and row.get('is_team') is False:
            price_groups.setdefault(str(row.get('athlete_id', '')).strip(), []).append(row)
    if not delivery and any(len(v) != 1 for v in price_groups.values()):
        raise Held('duplicate active game price identity')
    progress('registry_read_start')
    registry = read_registry(legacy)
    candidates, audit = registry_candidate_index(registry)
    progress('registry_read_complete', rows=len(registry), alias_closure_rows=audit['permanent_alias_closure_rows'])
    context = next(c for c in plan['contexts'] if c['edition'] == plan['query_edition'])
    if sha(canonical(manifest['current_field'])) != context['field_sha256']:
        raise Held('current source field hash mismatch')
    selected = {}; relations = []
    for sex in ['M', 'L']:
        selected[sex] = []; natives = set(); canonical_ids = set()
        for actor in manifest['current_field'][sex]:
            native = actor['source_native_id']
            if not isinstance(native, str) or not native or native in natives:
                raise Held('duplicate/invalid original native actor')
            natives.add(native)
            official_code = str(actor.get('fis_code', '')).strip()
            held = {**actor, 'sex': sex, 'model_id': None,
                    'official_fis_code': actor.get('fis_code'),
                    'input_pending_reason': 'NO_ACCEPTED_CANONICAL_ID'}
            if delivery:
                matches = price_groups.get(official_code, []) if official_code.isdigit() else []
                reason = ('NO_ACTIVE_EXACT_CODE_PRICE' if not matches else
                          'NON_UNIQUE_ACTIVE_EXACT_CODE_PRICE' if len(matches) != 1 else None)
                if reason is None:
                    price = matches[0]
                    if {'M': 'M', 'F': 'L', 'L': 'L'}.get(str(price.get('gender', '')).upper()) != sex:
                        reason = 'EXACT_CODE_PRICE_SEX_MISMATCH'
                    elif type(price.get('price')) is not int or price['price'] <= 0:
                        reason = 'INVALID_EXACT_CODE_PRICE'
                if reason:
                    pending = {**held, 'input_pending_reason': reason}
                    selected[sex].append(pending); relations.append(pending); continue
                # Only original official code -> this exact record; no registry,
                # name, alias or finite reviewed bridge can rescue another code.
            identifiers = {k: str(actor[k]) for k in ['canonical_athlete_id', 'fis_competitor_id', 'fis_code'] if actor.get(k) is not None}
            subset = candidates(sex=sex, identifiers=identifiers) if identifiers else []
            relation = lookup(subset, sex=sex, sector='CC', **identifiers) if identifiers else None
            progress('identity_lookup_complete', sex=sex, native=native, candidate_rows=len(subset), accepted=relation is not None)
            if relation is None:
                selected[sex].append(held); relations.append(held); continue
            aid = relation['canonical_athlete_id']
            if aid in canonical_ids:
                raise Held('duplicate canonical actor after registry reconciliation')
            canonical_ids.add(aid)
            if delivery:
                bound = {'source_native_id': native, 'model_id': aid,
                         'athlete_id': str(price['athlete_id']), 'fis_code': official_code,
                         'official_fis_code': official_code, 'game_price_policy': policy,
                         'name': actor['name'], 'source_name': actor['name'],
                         'nation': actor['nation'], 'sex': sex, 'price': price['price']}
                selected[sex].append(bound); relations.append({**bound, 'identity_match_method': 'exact_official_fis_code'})
                continue
            # Unchanged historical test/integration mode; never used for delivery.
            prediction = {'canonical_athlete_id': aid, 'canonical_name': relation['display_name'],
                          'canonical_nation': relation['country'], 'sex': sex,
                          'fis_code': relation.get('fis_code', '')}
            if not prediction['fis_code']:
                pending = {**held, 'input_pending_reason': 'NO_EXACT_CODE_PRICE_RELATION'}
                selected[sex].append(pending); relations.append(pending); continue
            priced, _ = _active_priced_predictions([prediction], prices)
            allowed = {'exact_fis_code', 'root_curated_official_profile_price_bridge'}
            if not priced or priced[0]['identity_match_method'] not in allowed:
                pending = {**held, 'input_pending_reason': 'NO_ACTIVE_EXACT_CODE_PRICE'}
                selected[sex].append(pending); relations.append(pending); continue
            matched = priced[0]; price = price_groups[matched['fis_code']][0]
            if ({'M': 'M', 'F': 'L', 'L': 'L'}.get(str(price['gender']).upper()) != sex
                    or type(price['price']) is not int or price['price'] <= 0):
                pending = {**held, 'input_pending_reason': 'INVALID_SEX_OR_NATIVE_PRICE'}
                selected[sex].append(pending); relations.append(pending); continue
            bound = {'source_native_id': native, 'model_id': aid,
                     'athlete_id': str(price['athlete_id']), 'fis_code': matched['fis_code'],
                     'name': relation['display_name'], 'nation': relation['country'],
                     'sex': sex, 'price': price['price']}
            selected[sex].append(bound); relations.append({**bound, 'identity_match_method': matched['identity_match_method']})
    context['fields'] = selected
    plan['registry_lookup_audit'] = audit
    progress('field_selection_complete', lookup_count=len(audit['lookup_input_rows']), counts={s: {'original': len(selected[s]), 'identity_price_admitted': sum(a.get('model_id') is not None for a in selected[s])} for s in ['M', 'L']})
    plan['identity_sources'] = {
        'legacy_registry_sha256': inputs['legacy_registry']['sha256'],
        'unified_registry_sha256': inputs['unified_registry']['sha256'],
        'game_relation_sha256': inputs['prices']['sha256'],
    }
    return relations


def source_identity():
    # Exact static Python import closure, including both accepted resolver implementations.
    # Changing an imported helper changes the reusable-run identity too.
    files = [Path(__file__).parent / name for name in ['artifact_publication_retry.py', 'cross_country_daily_field.py', 'cross_country_fantasy_contract.py', 'cross_country_fantasy_optimizer.py', 'cross_country_fantasy_prices.py', 'cross_country_history.py', 'cross_country_individual_publication.py', 'cross_country_native_reply.py', 'cross_country_participation_gate.py', 'cross_country_prediction_eligibility.py', 'cross_country_provider_ledger.py', 'cross_country_site_data.py', 'cross_country_source_identity_curation.py', 'cross_country_tour_direct_points.py', 'cross_country_tour_fantasy.py', 'cross_country_tour_fantasy_publication.py', 'cross_country_tour_features.py', 'cross_country_tour_point_contract.py', 'cross_country_tour_query.py', 'cross_country_weekend_consumer.py', 'cross_country_weekend_race_export.py', 'cross_country_weekend_shadow.py', 'fantasy_builder_dataset.py', 'fantasy_team_builder_export.py', 'model_run_evidence.py', 'registry_display_source.py', 'site_all_time.py', 'site_athletes.py', 'site_head_to_head.py', 'site_official_results.py', 'site_rankings.py', 'site_season_snapshot.py']]
    files += sorted(p for p in ASSETS.iterdir() if p.is_file())
    return {str(p.relative_to(Path(__file__).parent)): sha(p.read_bytes()) for p in files}


def external_binding(manifest, manifest_sha, now, admission_path=None):
    if manifest['fixture']:
        return {}
    admission = json.loads(Path(admission_path).read_bytes()) if admission_path is not None else None
    if not isinstance(admission, dict):
        raise Held('real execution requires external unpublished operation admission')
    _, lease_raw = authenticated(admission['lease'])
    _, receipt_raw = authenticated(admission['model_receipt'])
    lease = json.loads(lease_raw); receipt = json.loads(receipt_raw)
    if (lease.get('status') != 'LEASED' or lease.get('candidate') != 'TOUR_FINAL_FIS50_ELO_FC_HISTORY_V2'
            or not utc(lease['issued_utc']) <= utc(now) < utc(lease['expires_utc'])
            or receipt.get('status') != (DELIVERY_STATUS if manifest.get('purpose')=='FANTASY_POST_DELIVERY' else 'USER_ADMITTED_FOR_UNPUBLISHED_DIRECT_TEST_ONLY')
            or receipt.get('publication') != 'disabled'
            or receipt.get('model_version') != MODEL_VERSION
            or lease.get('model_admission_receipt_sha256') != sha(receipt_raw)
            or lease.get('input_manifest_sha256') != manifest_sha
            or lease.get('model_source_sha256') != sha((ASSETS / 'model.R').read_bytes())
            or receipt.get('model_source_sha256') != lease['model_source_sha256']
            or receipt.get('fixture') is not False
            or lease.get('model_version') != MODEL_VERSION):
        raise Held('real operation/model/input binding mismatch')
    if manifest.get('purpose')=='FANTASY_POST_DELIVERY' and (manifest.get('game_price_policy')!='EXACT_OFFICIAL_FIS_CODE_ACTIVE_PRICE_V1' or receipt.get('game_price_policy')!=manifest.get('game_price_policy') or receipt.get('purpose')!='FANTASY_POST_DELIVERY' or receipt.get('raw_field_sha256')!=sha(canonical(manifest['current_field'])) or receipt.get('price_sha256')!=manifest['inputs']['prices']['sha256']):
        raise Held('delivery raw field/price purpose mismatch')
    # The typed consumer checks candidate, status, publication and lease lifetime.
    return {'receipt_bytes': receipt_raw, 'expected_sha256': admission['model_receipt']['sha256'], 'lease': lease}


def run(manifest_path, output_root, *, execute=False, admission_path=None):
    manifest_raw = Path(manifest_path).read_bytes(); manifest = json.loads(manifest_raw)
    query = inspect_manifest(manifest)
    if not execute:
        return {'status': 'PLAN_ONLY', 'publication': 'disabled', 'fixture': manifest['fixture'],
                'model_version': MODEL_VERSION, 'query_edition': manifest['plan']['query_edition'],
                'game_selection_id': manifest['game_selection_id'], 'opening': query['opening']}
    now = manifest['as_of'] if manifest['fixture'] else datetime.now(timezone.utc).isoformat()
    binding = external_binding(manifest, sha(manifest_raw), now, admission_path)
    root = Path(output_root).resolve(); data = Path(manifest['data_root']).resolve()
    if root.name != manifest['run_id']:
        raise Held('output directory must equal explicitly bound run ID')
    if root == data or root in data.parents or data in root.parents:
        raise Held('isolated output root must be separate from canonical data')
    identity = {'manifest_sha256': sha(manifest_raw), 'source': source_identity()}
    # Revalidate all explicitly bound local inputs even on a no-refit repeat.
    for descriptor in manifest['inputs'].values():
        authenticated(descriptor)
    for role, filename in [('men_base','men_chrono.csv'),('ladies_base','ladies_chrono.csv'),('elevation','elevation.csv')]:
        if Path(manifest['inputs'][role]['path']).resolve() != data / filename:
            raise Held('canonical history role/path mismatch')
    # Reauthenticate pinned working code before the completed-run fast path.
    api = registry_api(manifest)
    complete = root / 'COMPLETE.json'
    if root.exists():
        if not complete.is_file():
            raise Held('incomplete run preserved; use a new isolated run ID after diagnosis')
        receipt = json.loads(complete.read_bytes())
        if receipt['identity'] != identity:
            raise Held('run namespace already bound to different source/inputs')
        for name, descriptor in receipt['outputs'].items():
            authenticated({**descriptor, 'path': str(root / name)})
        return {'status': 'REUSED_IMMUTABLE_RESULT', 'receipt': receipt}
    plan = copy.deepcopy(manifest['plan'])
    relations = select_current_field(manifest, plan, api=api)
    # Identity/duplicate/price admission occurs before creating the run or fitting.
    from pipelines.cross_country_history import resolve_histories
    root.mkdir(parents=True, exist_ok=False)
    persist(root / 'REGISTRY-LOOKUP.json', canonical(plan.pop('registry_lookup_audit')))
    try:
        progress('history_resolution_start')
        resolution = resolve_histories(data, root / 'history', root / 'HISTORY-SOURCE.json',
            cutoff=date.fromisoformat(query['opening']), source_root=Path(manifest['data_source']['root']),
            source_ref=manifest['data_source']['ref'])
        roles = {sex: {'path': str(root / 'history' / (gender + '_chrono_elevation.csv')),
                        'bytes': (root / 'history' / (gender + '_chrono_elevation.csv')).stat().st_size,
                        'sha256': resolution['histories'][gender]['runtime_sha256']}
                 for sex, gender in [('M', 'men'), ('L', 'ladies')]}
        progress('history_resolution_complete')
        rows, eof = read_saved_roles(roles)
        progress('projection_start')
        projected = project(rows, plan); save_projection(projected, root / 'projection')
        progress('projection_complete', feature_rows=len(projected['features']))
        contract = input_contract(projected, plan); write_query_contract(contract, root / 'runtime')
        ledger = (root / 'projection/COVERAGE.json').read_bytes()
        binding['feature_contract'] = {'coverage_bytes': ledger, 'expected_sha256': sha(ledger),
            'edition': plan['query_edition'], 'cutoff': query['opening'],
            'source_by_sex': {s: {'field_source': query['field_source'], 'source_url': query['source_url'],
                'source_as_of': query['as_of'], 'source_sha256': query['field_sha256']} for s in ['M', 'L']}}
        validate_form_provenance({'model_version': MODEL_VERSION, 'coverage': contract['coverage']}, binding)
        if manifest.get('purpose')=='FANTASY_POST_DELIVERY' and not manifest['fixture']:
            receipt=json.loads(binding['receipt_bytes'])
            if receipt.get('input_manifest_sha256')!=sha(manifest_raw) or receipt.get('selection_contract')!='SELECT_ELIGIBLE_BEFORE_MATH_V1':
                raise Held('delivery input/selection method not externally bound')
            persist(root/'SELECTED-FIELD-RECEIPT.json',canonical({'raw_field_sha256':sha(canonical(manifest['current_field'])),'coverage_sha256':sha(canonical(contract['coverage'])),'coverage':contract['coverage'],'selected_before_fit':True,'selection_contract':receipt['selection_contract'],'game_price_policy':manifest['game_price_policy']}))
        model = root / 'model'; model.mkdir()
        config = root / 'RUN.csv'
        write_csv(config, [{'warmup': min(c['edition'] for c in plan['contexts']),
            'query_edition': plan['query_edition'], 'evaluation_editions': '',
            'simulations': manifest['diagnostics']['simulations'], 'seed': manifest['diagnostics']['seed'],
            'fit_ceiling': manifest['runtime']['fit_ceiling']}])
        env = {**os.environ, 'OMP_NUM_THREADS': '1', 'OPENBLAS_NUM_THREADS': '1',
               'VECLIB_MAXIMUM_THREADS': '1', 'MKL_NUM_THREADS': '1'}
        progress('model_fit_start')
        with (model / 'R.log').open('x') as log:
            result = subprocess.run([manifest['runtime']['rscript'], '--vanilla', str(ASSETS / 'model.R'),
                str(root / 'projection/FEATURES.csv'), str(root / 'projection/LABELS.csv'),
                str(model), str(ASSETS), str(config)], stdout=log, stderr=subprocess.STDOUT,
                timeout=manifest['runtime']['model_timeout_seconds'], env=env)
        if result.returncode:
            raise Held('actual model failure; evidence retained at ' + str(model / 'R.log'))
        progress('model_fit_complete')
        with (model / 'DIRECT-PREDICTIONS.csv').open(newline='') as handle:
            predictions = [r for r in csv.DictReader(handle) if int(r['edition']) == plan['query_edition']]
        if {(r['sex'], r['ID']) for r in predictions} != {(f['sex'], f['model_id']) for f in contract['field']}:
            raise Held('actual model/selected query actor mismatch')
        with (model / 'HISTORY-CALIBRATION.csv').open(newline='') as handle:
            calibrations = list(csv.DictReader(handle))
        qualification = {s: next(r for r in calibrations if r['sex'] == s and int(r['version']) == plan['query_edition']) for s in ['M', 'L']}
        request = {'schema': SCHEMA, 'mode': 'FICTIONAL' if manifest['fixture'] else DELIVERY_MODE if manifest.get('purpose')=='FANTASY_POST_DELIVERY' else 'UNPUBLISHED_DIRECT_TEST',
            'fixture': manifest['fixture'], 'publication': 'disabled', 'model_version': MODEL_VERSION,
            'input_provenance': {'price_capture_utc': manifest['price_capture_utc'], 'price_provider_as_of': manifest.get('price_provider_as_of'), 'price_sha256': manifest['inputs']['prices']['sha256'], 'game_selection_id': manifest['game_selection_id'], 'scoring_version': manifest['scoring_version'], 'raw_field_sha256':sha(canonical(manifest['current_field'])), 'input_manifest_sha256':sha(manifest_raw), 'selected_coverage_sha256':sha(canonical(contract['coverage'])), 'game_price_policy':manifest.get('game_price_policy')},
            'model_qualification': qualification, 'objective_kind': OBJECTIVE,
            'information_cutoff': manifest['information_cutoff'], 'lock': manifest['lock'],
            'rules': plan['rules'], 'target_rules_sha256': sha(canonical(plan['rules'])),
            'field': contract['field'], 'coverage': contract['coverage'],
            'predictions': [{'sex': r['sex'], 'model_id': r['ID'], 'objective_kind': OBJECTIVE,
                'mu_raw': r['mu_raw'], 'direct_expected_FIS50': r['direct_expected_FIS50']} for r in predictions]}
        progress('direct_product_start')
        product = root / 'PRODUCT.json'
        build_direct(request, product, now=now, binding=binding)
        consume_direct(request, product, now=now, binding=binding)
        write_direct_post(request, product, root / 'POST.md', now=now, binding=binding)
        persist(root / 'REQUEST.json', canonical(request))
        persist(root / 'BUILD-CONTEXT.json', canonical({'as_issued_utc':now,'publication':'disabled','purpose':manifest.get('purpose'),'input_manifest_sha256':sha(manifest_raw)}))
        persist(root / 'INPUT-RELATIONS.json', canonical(relations))
        persist(root / 'EOF-RECEIPTS.json', canonical(eof))
        persist(root / 'MANIFEST.json', manifest_raw)
        for descriptor in manifest['inputs'].values():
            authenticated(descriptor)
        outputs = {str(p.relative_to(root)): {'bytes': p.stat().st_size, 'sha256': sha(p.read_bytes())}
                   for p in sorted(root.rglob('*')) if p.is_file()}
        receipt = {'status': 'PASS_UNPUBLISHED_ONLY', 'fixture': manifest['fixture'],
                   'publication': 'disabled', 'identity': identity, 'outputs': outputs}
        persist(complete, canonical(receipt))
        progress('build_complete')
        return {'status': receipt['status'], 'receipt': receipt}
    except Exception as exc:
        persist(root / 'FAILURE.json', canonical({'status': 'STOP', 'type': type(exc).__name__, 'message': str(exc)}))
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--manifest', required=True, type=Path)
    parser.add_argument('--output-root', required=True, type=Path)
    parser.add_argument('--admission', type=Path, help='detached external real-operation admission; never self-generated')
    parser.add_argument('--execute', action='store_true', help='explicit bounded unpublished execution')
    args = parser.parse_args()
    print(json.dumps(run(args.manifest, args.output_root, execute=args.execute, admission_path=args.admission), sort_keys=True))


if __name__ == '__main__':
    main()
