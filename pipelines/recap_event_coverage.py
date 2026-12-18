"""Read-only recap coverage over already-admitted event/results/delivery facts.

Not an admission validator or dispatcher. Existing source, identity, history,
model and publication seals remain the authority. No format becomes supported
because its name appears here; callers supply their actual adapter support.
"""
from datetime import date, datetime, timedelta, timezone
import hashlib
import json
import re

NC_DISCLOSURE = 'Nordic combined weekly recap is not supported yet and is not included.'
SPORTS = ('alpine', 'biathlon', 'cross-country', 'skijump', 'nordic-combined')
ROSTERS = ('present', 'partial', 'missing', 'late')


def require(ok, reason):
    if not ok:
        raise ValueError(reason)


def sha(value, length=64):
    require(isinstance(value, str) and re.fullmatch('[0-9a-f]{'+str(length)+'}', value), 'invalid proof hash')
    return value


def stamp(value):
    require(isinstance(value, str), 'UTC timestamp required')
    parsed = datetime.fromisoformat(value.replace('Z', '+00:00'))
    require(parsed.tzinfo is not None, 'timestamp timezone required')
    return parsed.astimezone(timezone.utc)


def weekly_contract(week):
    require(type(week) is date and week.weekday() == 0, 'Monday logical week required')
    return {
        'schema_version': 'nordicnumbers.recap-product-coverage/v1',
        'logical_date': week.isoformat(), 'cutoff': (week-timedelta(days=1)).isoformat(),
        'initial_deadline_utc': week.isoformat()+'T03:30:00Z',
        'startlist_requirement': 'not_required', 'forecast_requirement': 'not_required',
        'results_requirement': 'accepted_cutoff_receipt_and_usable_history',
        'sport_receipt_scope': 'aggregate_sport; not proof of every event or phase',
        'unimplemented_sports': {'nordic-combined': 'weekly recap adapter not implemented'},
        'retry_owner': 'normal weekly dependency callback and scheduled readiness',
        'retry_policy': 'pending results wait; compatible sealed publication resumes; unsealed failed calculation stays blocked',
        'late_update_policy': 'changed accepted cutoff results may refresh once; list-only changes never trigger recap calculation',
        'lifecycle': ['no_event', 'not_generated', 'generated', 'published', 'live_verified'],
        'no_event_authority': 'successfully read accepted calendars with no event in the recap week; never missing results or zero history rows',
        'product_isolation': 'Race Picks, FantasyXC and optional market availability do not gate accepted-result recap eligibility',
    }


def event_coverage(event, *, logical_date, support=None, roster='missing', results=None,
                   delivery=None, clock):
    """Project independently admitted facts; never grant execution authority.

    `results` is the caller's normal, event-bound complete-context projection,
    not a workflow success flag. `delivery` is supplied only after normal seals
    have passed. Published/live states need their own bound proof, not job green.
    """
    policy = weekly_contract(date.fromisoformat(logical_date))
    now = stamp(clock)
    sport, sex = event.get('sport'), event.get('sex')
    require(sport in SPORTS and sex in ('M', 'L', 'Mixed'), 'invalid event namespace')
    kind = event.get('entity_kind', 'individual')
    require(kind in ('individual', 'team'), 'invalid event entity kind')
    day = date.fromisoformat(event['race_date'])
    week = date.fromisoformat(logical_date)
    require(week-timedelta(days=7) <= day < week, 'event outside recap week')
    native, final = event.get('source_native_id'), event.get('final_native_id')
    require(isinstance(native, str) and re.fullmatch('[A-Za-z0-9_-]+', native), 'source event identity required')
    require(final is None or (isinstance(final, str) and re.fullmatch('[A-Za-z0-9_-]+', final)), 'invalid final event identity')
    expected = f'{sport}:{sex}:{day}:{final if final is not None else "source-"+native}'
    require(event.get('event_key') == expected, 'event key differs')
    sha(event.get('schedule_sha256'))
    phase = event.get('phase_sha256')
    if phase is not None:
        sha(phase)
    require(roster in ROSTERS, 'unknown startlist observation')
    out = {'event_key': expected, 'product': 'weekly_recap',
           'roster_observation': roster, 'startlist_requirement': 'not_required',
           'state': 'pending', 'lifecycle': 'not_generated', 'action': 'await_results',
           'reason': 'accepted complete event results not established',
           'initial_deadline_utc': policy['initial_deadline_utc'],
           'deadline_passed': now > stamp(policy['initial_deadline_utc']), 'execution_authority': False}
    if sex == 'Mixed' or kind == 'team':
        out.update(state='unsupported', action='none',
                   reason='shared mixed/team receipt adapter not yet certified')
        return out
    if sport != 'nordic-combined' and phase is None:
        out['reason'] = 'accepted per-event phase/context proof unavailable'
        return out
    if sport == 'nordic-combined' or support is None:
        out.update(state='unsupported', action='none', reason=NC_DISCLOSURE if sport == 'nordic-combined' else 'event-format recap support not established')
        return out
    require(type(support.get('supported')) is bool, 'explicit event-format support required')
    sha(support.get('source_sha256'))
    if not support['supported']:
        out.update(state='unsupported', action='none', reason='normal recap adapter does not support this event format')
        return out
    if results is None:
        return out
    require(results.get('state') in ('pending', 'complete', 'blocked'), 'unknown result state')
    require(results.get('event_key') == expected, 'results event differs')
    sha(results.get('receipt_sha256'))
    if results['state'] != 'complete':
        out.update(state='failed' if results['state']=='blocked' else 'pending',
                   action='repair_results' if results['state']=='blocked' else 'await_results',
                   reason='accepted results blocked' if results['state']=='blocked' else 'accepted results pending')
        return out
    require(final is not None, 'complete results need physical final identity')
    require(results.get('complete_context') is True, 'classified-only or incomplete phase context is not complete results')
    require(type(results.get('observations')) is int and results['observations'] > 0, 'empty results are not no-event proof')
    sha(results.get('accepted_ski_sha'), 40)
    sha(results.get('projection_sha256'))
    require(stamp(results['accepted_at']) <= now, 'future accepted results')
    # Whole-source commits, run IDs, timestamps, receipt reissuance and rosters
    # remain provenance, not content changes that could force another model run.
    key = hashlib.sha256(json.dumps({
        'event_key': expected, 'schedule': event['schedule_sha256'], 'phase': event['phase_sha256'],
        'projection': results['projection_sha256'], 'complete_context': True,
        'observations': results['observations'],
    }, sort_keys=True, separators=(',', ':')).encode()).hexdigest()
    out.update(state='ready', action='normal_weekly_gate', reason='accepted event results complete', result_key=key,
               result_arrived_after_deadline=stamp(results['accepted_at']) > stamp(policy['initial_deadline_utc']))
    if delivery is None:
        return out
    require(delivery.get('event_key') == expected, 'delivery event differs')
    require(delivery.get('lifecycle') in ('generated', 'published', 'live_verified'), 'invalid delivery lifecycle')
    for name in ('result_key', 'artifact_sha256', 'proof_sha256'):
        sha(delivery.get(name))
    require(stamp(delivery['generated_at']) <= now, 'future generated output')
    if delivery['lifecycle'] in ('published', 'live_verified'):
        sha(delivery.get('commit_sha'), 40)
    if delivery['lifecycle'] == 'live_verified':
        sha(delivery.get('live_body_sha256'))
        require(stamp(delivery['verified_at']) <= now, 'future live proof')
    if delivery['result_key'] != key:
        out.update(action='normal_weekly_refresh_gate', reason='accepted event results changed; prior output is an older version')
        return out
    out.update(lifecycle=delivery['lifecycle'],
               action='resume_sealed_publication' if delivery['lifecycle']=='generated' else 'none',
               reason='matching normal delivery proof retained', artifact_sha256=delivery['artifact_sha256'])
    return out
