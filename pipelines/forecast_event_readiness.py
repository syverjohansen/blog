"""Pure downstream delivery planning over independently admitted event facts.

This does not acquire, validate a roster/identity authority, fit, publish, or
certify model support by a format name. Callers must first run their normal
source/phase/identity gates. Receipts here are immutable bindings to that work,
not substitutes for it. No sport's fallback admission is widened by this module.
"""
from __future__ import annotations

from datetime import date, datetime, timezone
import re

SCHEMA = 'nordicnumbers.forecast-event-readiness/v1'
PRODUCTS = ('race_picks', 'fantasy', 'market')
SPORTS = ('cross-country', 'alpine', 'biathlon', 'nordic-combined', 'skijump')
STATES = ('ready', 'pending', 'unsupported', 'failed')


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def stamp(value):
    parsed = datetime.fromisoformat(value.replace('Z', '+00:00'))
    require(parsed.tzinfo is not None, 'timezone required')
    return parsed.astimezone(timezone.utc)


def sha(value):
    require(isinstance(value, str) and re.fullmatch('[0-9a-f]{64}', value), 'receipt hash required')
    return value


def state(status, reason, **facts):
    require(status in STATES, 'invalid product state')
    return {'state': status, 'reason': reason, **facts}


def source_choice(official, fallback, allow_fallback):
    """Unavailable official source alone is not a qualified fallback receipt."""
    require(official.get('state') in STATES, 'invalid source state')
    if official['state'] == 'ready':
        sha(official.get('receipt_sha256'))
        return state('ready', 'official source admitted', basis='official',
                     receipt_sha256=official['receipt_sha256'])
    if official['state'] == 'failed':
        return state('failed', 'official admission failed; fallback cannot hide a conflict')
    if allow_fallback and fallback is not None:
        require(fallback.get('state') in STATES, 'invalid source state')
        if fallback['state'] == 'ready':
            sha(fallback.get('receipt_sha256'))
            require(fallback.get('basis') in ('qualified_announced', 'qualified_announced_projected'),
                    'fallback source basis must be explicit')
            return state('ready', 'normal fallback admission passed; conditional field',
                         basis=fallback['basis'], receipt_sha256=fallback['receipt_sha256'])
        if fallback['state'] == 'failed':
            return state('failed', 'normal fallback admission failed')
    return state('pending', 'no admitted field; missing roster is not an empty field')


def optional_products(result, *, capabilities, fantasy, market, artifact, current):
    """Optional delivery failures cannot discard a valid Race Picks receipt."""
    if not capabilities['fantasy']:
        result['products']['fantasy']=state('unsupported','no normal game adapter for event')
    elif fantasy is not None:
        require(fantasy.get('state') in STATES,'invalid Fantasy state')
        if fantasy['state']=='ready':
            require(artifact is not None, 'Fantasy lacks timely model/game deadline')
            sha(fantasy['receipt_sha256'])
            if current >= stamp(fantasy['deadline_utc']):
                result['products']['fantasy']=state('failed','Fantasy delivery deadline passed')
            else:
                result['products']['fantasy']=dict(fantasy)
        else:
            result['products']['fantasy']=dict(fantasy)
    if market is not None:
        require(market.get('state') in STATES,'invalid market state')
        if market['state']=='ready':
            require(result['products']['race_picks']['state']=='ready','market needs validated forecast')
            require(market['model_sha256']==artifact,'market model binding differs')
            sha(market['receipt_sha256'])
        result['products']['market']=dict(market)


def plan_event(event, *, capabilities, official, fallback=None, model=None,
               fantasy=None, market=None, first_forecast=None, clock):
    """Return independent input/generation/product states, without side effects.

    `ready` in generation means inputs may be used; a product is only ready with
    its passed output receipt (and deadline). First forecasts are never replaced.
    """
    require(event.get('sport') in SPORTS and event.get('sex') in ('M', 'L'), 'event namespace')
    require(date.fromisoformat(event['race_date']).isoformat() == event['race_date'], 'event date')
    native=event.get('source_native_id')
    final=event.get('final_native_id')
    require(isinstance(native,str) and re.fullmatch('[A-Za-z0-9_-]+',native),'source native identity required')
    require(final is None or (isinstance(final,str) and re.fullmatch('[A-Za-z0-9_-]+',final)),
            'invalid physical final identity')
    identity=final if final is not None else 'source-'+native
    expected=f"{event['sport']}:{event['sex']}:{event['race_date']}:{identity}"
    require(event.get('event_key')==expected,'event key namespace/date/native mismatch')
    sha(event.get('schedule_sha256')); sha(event.get('phase_sha256'))
    current=stamp(clock); deadline=stamp(event['forecast_deadline_utc'])
    earliest=stamp(event['earliest_phase_utc'])
    require(deadline <= earliest, 'deadline follows earliest modeled phase')
    require(deadline.date() <= date.fromisoformat(event['race_date']), 'deadline follows event date')
    for key in ('model', 'race_picks', 'fallback', 'fantasy'):
        require(type(capabilities.get(key)) is bool, 'explicit caller capability required')
    source=source_choice(official, fallback, capabilities['fallback'])
    result={'schema_version':SCHEMA, 'event':dict(event), 'source':source,
            'capabilities':dict(capabilities),
            'generation':state('pending','not evaluated'),
            'products':{p:state('pending','output not generated') for p in PRODUCTS}}
    if first_forecast is not None:
        require(final is not None, 'retained daily forecast needs physical phase identity')
        require(first_forecast['event_key'] == event['event_key'], 'first forecast event mismatch')
        sha(first_forecast['artifact_sha256']); sha(first_forecast['source_sha256'])
        require(stamp(first_forecast['generated_at']) <= current and
                stamp(first_forecast['generated_at']) < stamp(first_forecast['cutoff_utc']) <= deadline,
                'first forecast was not accepted before cutoff')
        result['generation']=state('ready','immutable first forecast retained', action='reuse_accepted',
                                   artifact_sha256=first_forecast['artifact_sha256'])
        result['products']['race_picks']=state('ready','reuse accepted first forecast',
                                             artifact_sha256=first_forecast['artifact_sha256'])
        # A newer official receipt may inform a future event, never rewrite this artifact.
        result['retained_first_forecast']=dict(first_forecast)
        optional_products(result, capabilities=capabilities, fantasy=fantasy, market=market,
                          artifact=first_forecast['artifact_sha256'], current=current)
        return result
    if current >= deadline:
        result['generation']=state('failed','pre-event deadline passed',action='no_generation')
    elif not capabilities['model']:
        result['generation']=state('unsupported','normal model/phase compatibility not certified',action='no_generation')
    elif source['state'] != 'ready':
        result['generation']=state(source['state'],source['reason'],action='no_generation')
    else:
        result['generation']=state('ready','admitted inputs before cutoff',action='generate_once')
    generated=model is not None and model.get('state') == 'ready'
    if model is not None:
        require(model.get('state') in STATES,'invalid model receipt state')
        if generated:
            require(capabilities['model'], 'saved model/phase compatibility not certified')
            require(model['event_key']==event['event_key'],'model event mismatch')
            require(source['state']=='ready' and model['source_sha256']==source['receipt_sha256'],
                    'model source differs from admitted field')
            sha(model['artifact_sha256'])
            require(stamp(model['generated_at']) <= current and stamp(model['generated_at']) < deadline,
                    'late or future-dated model output cannot become prematch')
    if not capabilities['race_picks']:
        result['products']['race_picks']=state('unsupported','daily phase transport not certified')
    elif model is not None and (model['state']=='failed' or model.get('race_picks_state')=='failed'):
        result['products']['race_picks']=state('failed','normal model failed')
    elif generated:
        result['products']['race_picks']=state('ready','validated immutable pre-event output',
                                             artifact_sha256=model['artifact_sha256'])
    elif result['generation']['state']!='ready':
        result['products']['race_picks']=state(result['generation']['state'],result['generation']['reason'])
    optional_products(result, capabilities=capabilities, fantasy=fantasy, market=market,
                      artifact=model['artifact_sha256'] if generated else None,
                      current=current)
    return result
