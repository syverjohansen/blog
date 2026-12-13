"""Describe original, publicly retained model/market favourites after settlement.

This is not the strict full-field probability-scoring report. Quoted subsets,
bookmaker margins and conditional model pools remain explicit.
"""
from datetime import date, datetime, timedelta
from pathlib import Path
import hashlib
import json
import math
import re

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


def render_market_section(logical_date, repository):
    """Optional evidence failures stay visible and never block the core recap."""
    repository = Path(repository)
    if logical_date.weekday() != 0:
        raise ValueError('weekly comparison date must be Monday')
    start, end = logical_date - timedelta(days=7), logical_date - timedelta(days=1)
    accepted, invalid, seen = [], 0, set()
    files = sorted((repository / 'race-picks/market-evaluations').glob('*.json'))
    if len(files) > 2000:
        return ['## Model picks versus market odds', '', 'Comparison archive exceeds its safety bound; market recap unavailable.', '']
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
    lines = ['## Model picks versus market odds', '',
             'Winner favourites among the same matched quoted athletes, compared with official finishes. Market percentages are raw implied prices, not margin-free probabilities.', '']
    if accepted:
        lines += ['| Event | Model top quoted athlete | Finish | Market favourite | Finish |',
                  '| --- | --- | ---: | --- | ---: |']
        for record in sorted(accepted, key=lambda r: (r['event_date'], r['event_key'])):
            model, mrank = favourite(record['rows'], 'model_percent')
            market, qrank = favourite(record['rows'], 'market_percent')
            lines.append(f"| {record['event_date']} — {cell(record['label'])} | {model} | {mrank} | {market} | {qrank} |")
        lines += ['', f"Comparisons: **{len(accepted)}**. The model and market tables were published before their races. Tied favourites are all shown; unknown outcomes remain unavailable.", '']
    else:
        lines += ['No authenticated pre-race market comparisons are available for this week. Missing odds or results are not counted as failures or zero probabilities.', '']
    if invalid:
        lines += [f'{invalid} comparison record(s) were unavailable after validation and are excluded.', '']
    lines += ['Coverage is limited to matched quoted athletes. Conditional model pools can differ from actual starters; bookmaker margins and the existing median-across-books summaries are retained. This descriptive table does not establish a full-field probability score, betting return or model improvement.', '',
              'Late and retrospective reconstructions are excluded from the genuine pre-race record. Race Picks retain their existing model-versus-market tables.', '',
              '[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)', '']
    return lines
