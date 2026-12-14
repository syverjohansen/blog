"""Describe original, publicly retained model/market favourites after settlement.

This is not the strict full-field probability-scoring report. Quoted subsets,
bookmaker margins and conditional model pools remain explicit.
"""
from datetime import date, datetime, timedelta
import base64
from pathlib import Path
import hashlib
import json
import math
import re
from fractions import Fraction
from statistics import median

SCHEMA = 'nordicnumbers.weekly-market-favorites/v1'


def instant(value):
    value = datetime.fromisoformat(value.replace('Z', '+00:00'))
    if value.tzinfo is None:
        raise ValueError('timestamp requires timezone')
    return value


def validate(record, repository):
    if record['schema'] != SCHEMA or record['target'] != 'win':
        raise ValueError('unsupported comparison record')
    day = date.fromisoformat(record['event_date'])
    sport, sex = record['sport'], record['sex']
    if sport not in ('cross-country', 'biathlon') or sex not in ('M', 'L'):
        raise ValueError('unsupported event scope')
    namespace = 'FIS:CC:' if sport == 'cross-country' else 'IBU:'
    if not record['event_key'].startswith(namespace):
        raise ValueError('event namespace differs from sport')
    if record['forecast_status'] != 'original_pre_race':
        raise ValueError('late or reconstructed predictions are excluded')
    start = instant(record['event_start_at'])
    if (record['timestamp_authority'] != 'public_git_publication'
            or instant(record['forecast_available_at']) >= start
            or instant(record['market_available_at']) >= start):
        raise ValueError('not retained before the modeled phase')
    if not re.fullmatch(r'[0-9a-f]{40}', record['public_comparison_commit']):
        raise ValueError('missing publication revision')
    source = Path(record['public_comparison_path'])
    prefix = f'data/{sport}/drafts/race-picks/{day:%Y%m%d}/'
    if (source.is_absolute() or '..' in source.parts or not str(source).startswith(prefix)
            or not source.name.startswith('odds-') or source.suffix != '.json'):
        raise ValueError('unsafe or cross-event comparison path')
    if set(record['source_sha256']) != {'comparison_table', 'official_results'}:
        raise ValueError('missing comparison or official result authority')
    for value in record['source_sha256'].values():
        if not isinstance(value, str) or not re.fullmatch(r'[0-9a-f]{64}', value):
            raise ValueError('missing source hash')
    raw = (repository / source).read_bytes()
    if hashlib.sha256(raw).hexdigest() != record['source_sha256']['comparison_table']:
        raise ValueError('published comparison changed')
    table = json.loads(raw)
    headers = table['headers']
    if len(headers) != len(set(headers)):
        raise ValueError('duplicate comparison columns')
    original = {}
    for values in table['rows']:
        if len(values) != len(headers):
            raise ValueError('ragged comparison row')
        row = dict(zip(headers, values))
        key = str(row['ID'])
        if key in original or row['Sex'] != sex:
            raise ValueError('duplicate or wrong-sex comparison identity')
        original[key] = row
    seen = set()
    for row in record['rows']:
        key = row['athlete_id']
        if not isinstance(key, str) or not key or key in seen:
            raise ValueError('duplicate outcome identity')
        seen.add(key)
        prior = original[key]
        if (row['name'] != prior['Skier'] or row['model_percent'] != prior['Model probability (%)']
                or row['market_percent'] != prior['Market implied (%)']):
            raise ValueError('probability or name differs from original publication')
        for name in ('model_percent', 'market_percent'):
            value = row[name]
            if type(value) not in (int, float) or not math.isfinite(value) or not 0 <= value <= 100:
                raise ValueError('invalid percentage')
        rank = row['finish_rank']
        if row['outcome_status'] not in ('classified', 'unavailable'):
            raise ValueError('unsupported result status')
        if ((row['outcome_status'] == 'classified' and (type(rank) is not int or rank < 1))
                or (row['outcome_status'] == 'unavailable' and rank is not None)):
            raise ValueError('unknown outcomes cannot be ranked or zero-filled')
    if not seen or seen != set(original):
        raise ValueError('comparison participant set changed')
    return record


def cell(text):
    return str(text).replace('|', r'\|').replace('\n', ' ').replace('\r', ' ')


def favourite(rows, key):
    maximum = max(row[key] for row in rows)
    tied = [row for row in rows if row[key] == maximum]
    names = '; '.join(f"{cell(row['name'])} ({row[key]:g}%)" for row in tied)
    ranks = '; '.join(str(row['finish_rank']) if row['finish_rank'] is not None else 'unavailable' for row in tied)
    return names, ranks


def favourite_rows(rows, key):
    maximum = max(row[key] for row in rows)
    return [dict(name=row['name'], percent=row[key], finish_rank=row['finish_rank'])
            for row in rows if row[key] == maximum]


def brier_comparison(rows):
    """Paired binary-win loss on known results; unknown labels stay unassigned."""
    totals = {'model': Fraction(0), 'market': Fraction(0)}
    lower = dict(totals); upper = dict(totals)
    delta_lower = delta_upper = Fraction(0)
    known = 0
    for row in rows:
        p, q = (Fraction(str(row[key])) / 100 for key in ('model_percent', 'market_percent'))
        if not 0 <= p <= 1 or not 0 <= q <= 1:
            raise ValueError('Brier requires finite percentages in [0, 100]')
        if row['outcome_status'] == 'classified':
            if type(row['finish_rank']) is not int or row['finish_rank'] < 1:
                raise ValueError('classified outcome needs a positive rank')
            labels = [int(row['finish_rank'] == 1)]
            known += 1
        elif row['outcome_status'] == 'unavailable' and row['finish_rank'] is None:
            labels = [0, 1]
        else:
            raise ValueError('unknown outcome must not be zero-filled')
        m = [(p-y)**2 for y in labels]; k = [(q-y)**2 for y in labels]
        for key, losses in [('model', m), ('market', k)]:
            lower[key] += min(losses); upper[key] += max(losses)
            if len(labels) == 1: totals[key] += losses[0]
        differences = [a-b for a, b in zip(m, k)]
        delta_lower += min(differences); delta_upper += max(differences)
    n = len(rows)
    return dict(matched=n, known=known, unknown=n-known, complete=known == n and n > 0,
                model=float(totals['model']/known) if known else None,
                market=float(totals['market']/known) if known else None,
                delta=float((totals['model']-totals['market'])/known) if known else None,
                model_bounds=[float(lower['model']/n), float(upper['model']/n)] if n else None,
                market_bounds=[float(lower['market']/n), float(upper['market']/n)] if n else None,
                delta_bounds=[float(delta_lower/n), float(delta_upper/n)] if n else None)


def brier_summary(comparisons):
    all_scores = [c['brier'] for c in comparisons]
    scored = [s for s in all_scores if s['known']]
    bounds = [s for s in all_scores if s['matched']]
    average = lambda values: float(sum(Fraction(str(v)) for v in values)/len(values)) if values else None
    result = dict(events=len(all_scores), scored_events=len(scored),
                  complete_events=sum(s['complete'] for s in all_scores),
                  known=sum(s['known'] for s in all_scores), matched=sum(s['matched'] for s in all_scores),
                  unknown=sum(s['unknown'] for s in all_scores),
                  model=average([s['model'] for s in scored]), market=average([s['market'] for s in scored]),
                  delta=average([s['delta'] for s in scored]),
                  model_median=median([s['model'] for s in scored]) if scored else None,
                  market_median=median([s['market'] for s in scored]) if scored else None,
                  model_lower_events=sum(s['delta'] < 0 for s in scored),
                  market_lower_events=sum(s['delta'] > 0 for s in scored),
                  delta_bounds=[average([s['delta_bounds'][i] for s in bounds]) for i in (0, 1)] if bounds else None)
    maximum=max([s[k] for s in scored for k in ('model', 'market')],default=0)
    result['chart_max']=max(.01,math.ceil(maximum*100)/100)
    for s in all_scores:
        s['model_bar']=100*s['model']/result['chart_max'] if s['known'] else 0
        s['market_bar']=100*s['market']/result['chart_max'] if s['known'] else 0
    return result


def market_component(accepted, invalid=0, archive_exceeded=False):
    comparisons = [dict(date=record['event_date'], event=record['label'],
                        model=favourite_rows(record['rows'], 'model_percent'),
                        market=favourite_rows(record['rows'], 'market_percent'),
                        brier=brier_comparison(record['rows']))
                   for record in sorted(accepted, key=lambda r: (r['event_date'], r['event_key']))]
    payload = dict(comparisons=comparisons, invalid_count=invalid,
                   archive_exceeded=archive_exceeded, brier=brier_summary(comparisons))
    # Encoding keeps provider names literal, never executable Hugo shortcode syntax.
    encoded = base64.b64encode(json.dumps(payload, ensure_ascii=False,
                              allow_nan=False, separators=(',', ':')).encode()).decode()
    credit = '[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)'
    return ['## Model picks versus market odds', '',
            '{{< weekly-market-recap credit="' + credit + '" data="' + encoded + '" >}}', '']


def render_market_section(logical_date, repository):
    """Optional evidence failures stay visible and never block the core recap."""
    repository = Path(repository)
    if logical_date.weekday() != 0:
        raise ValueError('weekly comparison date must be Monday')
    start, end = logical_date - timedelta(days=7), logical_date - timedelta(days=1)
    accepted, invalid, seen = [], 0, set()
    files = sorted((repository / 'race-picks/market-evaluations').glob('*.json'))
    if len(files) > 2000:
        return market_component([], archive_exceeded=True)
    for path in files:
        try:
            if path.stat().st_size > 1024 * 1024:
                raise ValueError('oversized event record')
            record = json.loads(path.read_bytes())
            day = date.fromisoformat(record['event_date'])
            if not start <= day <= end:
                continue
            key = record['event_key'], record['target']
            if key in seen:
                raise ValueError('duplicate event comparison')
            seen.add(key)
            accepted.append(validate(record, repository))
        except (OSError, ValueError, KeyError, TypeError):
            invalid += 1
    return market_component(accepted, invalid)
