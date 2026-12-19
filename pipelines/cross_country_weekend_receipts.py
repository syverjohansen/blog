"""Read normal XC validator/finalizer receipts; never acquire, fit or publish.

Only this existing caller is wired. These are generated-candidate facts, never
published/live proof, and cannot waive the independent staging deadline/seal.
"""
from __future__ import annotations
import hashlib
import json
from datetime import datetime, timezone
from pathlib import Path

SCHEMA = 'nordicnumbers.xc-weekend-output-receipts/v1'


def require(ok, reason):
    if not ok:
        raise ValueError(reason)


def digest(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def read(path):
    return json.loads(Path(path).read_bytes())


def stamp(value):
    require(isinstance(value, str), 'receipt timestamp required')
    dt = datetime.fromisoformat(value.replace('Z', '+00:00'))
    require(dt.tzinfo is not None, 'receipt timestamp needs timezone')
    return dt.astimezone(timezone.utc)


def snapshot(root, report):
    """Verify actual primary output, then independent daily completion entries.

    Per-event failures stay per-event. The controller has already independently
    admitted the source/identity/phase graph. No job-success or roster-presence
    inference supplies an output receipt here.
    """
    root = Path(root)
    result = {'schema_version': SCHEMA, 'weekly': {'state': 'pending'},
              'daily': {}, 'delivery': {'generated': False, 'published': False,
                                        'live_verified': False}}
    try:
        meta_path = root / 'run_metadata.json'
        require(digest(meta_path) == report['run_metadata_sha256'], 'run metadata receipt differs')
        meta = read(meta_path)
        require(meta['logical_date'] == report['logical_date'], 'output logical date differs')
        require(report['model']['state'] == 'completed', 'normal model did not complete')
        model_time = stamp(report['model']['completed_at'])
        validated_time = stamp(report['validation_completed_at'])
        require(model_time <= validated_time, 'validation predates normal output')
        path = root / 'delivery/weekly-validation.json'
        validation = read(path)
        require(validation['schema_version'] == 'nordicnumbers.cross-country-weekend-validation/v1'
                and validation['status'] == 'passed'
                and validation['validation_scope'] == 'weekly_points_only'
                and validation['logical_date'] == meta['logical_date']
                and validation['n_simulations'] == meta['n_simulations']
                and validation['random_seed'] == meta['random_seed'], 'normal primary validation differs')
        prediction = root / 'predictions' / meta['logical_date'].replace('-', '')
        for name in ('shadow_manifest.json', 'weekend_top_30_predicted_points.xlsx'):
            require(digest(prediction / name) == validation['outputs'][name]['sha256'],
                    'normal validated output changed')
        result['weekly'] = {'state': 'ready', 'artifact_sha256': validation['outputs']['weekend_top_30_predicted_points.xlsx']['sha256'],
                            'receipt_sha256': digest(path), 'generated_at': validated_time.isoformat()}
        result['delivery']['generated'] = True
    except (KeyError, ValueError, TypeError, OSError) as exc:
        result['weekly'] = {'state': 'failed', 'reason': str(exc)}
        return result
    completion_path = root / 'delivery/export/completion.json'
    if not completion_path.exists():
        return result  # Unsupported/pending daily phase does not erase weekly output.
    try:
        completion = read(completion_path)
        require(completion['schema_version'] == 'nordicnumbers.weekly-existing-race-export/v1'
                and completion['status'] == 'validated_publication_candidate'
                and completion['logical_date'] == meta['logical_date']
                and completion['n_simulations'] == meta['n_simulations']
                and completion['random_seed'] == meta['random_seed'], 'daily completion context differs')
        preparation = read(root / 'delivery/export/preparation.json')
        require(preparation['status'] == 'prepared', 'daily preparation receipt absent')
        for key in ('schema_version', 'logical_date', 'n_simulations', 'random_seed',
                    'inputs', 'events', 'plan_sha256'):
            require(completion[key] == preparation[key], 'daily completion differs from preparation')
        for path, expected in completion['inputs'].items():
            require(digest(path) == expected, 'daily prepared source changed')
        require(digest(root / 'delivery/export/plan.csv') == completion['plan_sha256'], 'daily phase plan changed')
        require([entry['event'] for entry in completion['outputs']] == completion['events'], 'daily event entries differ from admitted plan')
        generated = max(validated_time, stamp(completion['completed_at']))
        seen = set()
        for entry in completion['outputs']:
            event = entry['event']
            key = (event['sex'], event['race_date'], event['final_native_id'])
            require(key not in seen, 'duplicate daily event receipt')
            seen.add(key)
            try:
                name = entry['json_file']
                require(isinstance(name, str) and Path(name).name == name and name.endswith('.json'), 'unsafe daily artifact path')
                require(digest(root / 'delivery/export/publication' / name) == entry['json_sha256'], 'daily validated JSON changed')
                result['daily']['|'.join(key)] = {'state': 'ready', 'event': event,
                    'artifact_sha256': entry['json_sha256'], 'receipt_sha256': digest(completion_path),
                    'generated_at': generated.isoformat()}
            except (KeyError, ValueError, TypeError, OSError) as exc:
                result['daily']['|'.join(key)] = {'state': 'failed', 'reason': str(exc)}
    except (KeyError, ValueError, TypeError, OSError) as exc:
        result['daily_error'] = str(exc)
        result['daily'] = {}
    return result


def model_receipt(receipts, *, event_key, source_sha256, event, race_picks):
    weekly = receipts['weekly']
    if weekly['state'] != 'ready':
        return {'state': 'failed', 'reason': weekly.get('reason', 'primary output not validated')}
    output = receipts['daily'].get('|'.join((event['sex'], event['race_date'], str(event['final_native_id'])))) if race_picks else weekly
    if output is None or output['state'] != 'ready':
        # Keep the independently validated weekly artifact available to optional
        # siblings while the missing/failed daily product is explicitly failed.
        return {**weekly, 'event_key': event_key, 'source_sha256': source_sha256,
                'race_picks_state': 'failed'}
    if race_picks:
        actual = output['event']
        require(actual['source_race_id'] == event['source_native_id'], 'daily receipt native phase differs')
        for name in ('sex', 'race_date', 'final_native_id'):
            require(actual[name] == event[name], 'daily receipt event differs')
    return {**{k: v for k, v in output.items() if k != 'event'},
            'event_key': event_key, 'source_sha256': source_sha256, 'race_picks_state': 'ready'}
