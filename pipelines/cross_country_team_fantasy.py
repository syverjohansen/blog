"""Friday team FantasyXC: saved production points, exact game IDs, fresh prices.

No model execution, acquisition, fuzzy identity match, or publication side effects.
"""
from __future__ import annotations

import argparse
import bisect
import csv
import hashlib
import json
from datetime import date, datetime, timezone
from decimal import Decimal, InvalidOperation
from pathlib import Path

from pipelines.cross_country_fantasy_optimizer import _sex_frontier

BUDGET = 100_000  # FantasyXC public /info/rules; validated against retained text.


def positive_int(value):
    if isinstance(value, bool):
        raise ValueError('boolean integer')
    # pandas may serialize an optional integer Team_API_ID as "123.0".
    try:
        literal = Decimal(str(value))
    except InvalidOperation:
        raise ValueError('expected positive integral game ID/price') from None
    if not literal.is_finite() or literal <= 0 or literal != literal.to_integral_value():
        raise ValueError('expected positive integral game ID/price')
    return int(literal)



def recommend(*, selection, catalog, pools, logical_date, now):
    """Maximize production expected points, at most six national teams per sex."""
    day = date.fromisoformat(logical_date)
    if (selection.get('takes_team_picks') is not True
        or selection.get('is_budget_enforced') is not True
        or selection.get('trading_open') is not True
        or any(selection.get(k) is not False for k in
               ('is_coed', 'is_mixed', 'team_captains_enabled',
                'takes_ranked_picks', 'takes_precision_picks'))):
        raise ValueError('unsupported or closed game selection')
    if selection.get('max_picks_per_gender') != 6:
        raise ValueError('expected published team-selection maximum six per sex')
    close = datetime.fromisoformat(selection['trading_close'].replace('Z', '+00:00'))
    if now.tzinfo is None or now >= close:
        raise ValueError('selection deadline passed or clock lacks timezone')
    races = selection['races']
    if len(races) != 2 or {r['gender'] for r in races} != {'m', 'f'} or any(
        r['date'] != day.isoformat() or r['name'] != 'Team Sprint'
        or r['selection_id'] != selection['selection_id'] for r in races
    ):
        raise ValueError('event/date/sex/selection mismatch')
    prices = {}
    ignored_catalog_rows = []
    for index, row in enumerate(catalog):
        reason = None
        if row.get('active') is not True:
            reason = 'not active'
        elif row.get('is_team') is not True:
            reason = 'not a team'
        elif row.get('gender') == 'mixed':
            reason = 'mixed teams outside this male/female selection'
        elif row.get('gender') not in ('m', 'f'):
            raise ValueError('active team has unsupported gender code')
        if reason is not None:
            ignored_catalog_rows.append({'source_index': index, 'athlete_id': row.get('athlete_id'),
                'name': row.get('name'), 'gender': row.get('gender'), 'reason': reason})
            continue
        key = positive_int(row['athlete_id'])
        if key in prices:
            raise ValueError('duplicate game identity')
        prices[key] = row
    eligible, omissions = {'M': [], 'L': []}, []
    for sex, gender in [('M', 'm'), ('L', 'f')]:
        points, roster = pools[sex]
        names = [str(r['Team_Name']) for r in roster]
        if len(set(names)) != len(names) or len({r['Team'] for r in points}) != len(points):
            raise ValueError('duplicate team')
        if set(names) != {r['Team'] for r in points}:
            raise ValueError('production field and official roster differ')
        by_name = {r['Team']: r for r in points}
        seen = set()
        for row in roster:
            if str(row['Is_Present']).lower() != 'true':
                raise ValueError('unconfirmed team cannot become Fantasy entry')
            raw_date = str(row['Race_Date'])
            try:
                roster_day = date.fromisoformat(raw_date)
            except ValueError:
                roster_day = datetime.strptime(raw_date, '%m/%d/%Y').date()
            if roster_day != day:
                raise ValueError('roster date mismatch')
            point = by_name[row['Team_Name']]
            if any(point[f'Leg {i}'] != row[f'Member_{i}'] for i in (1, 2)):
                raise ValueError('production members and official members differ')
            score = Decimal(str(point['Expected Points']))
            if not score.is_finite() or score < 0:
                raise ValueError('invalid production expected points')
            raw_id = row.get('Team_API_ID', '')
            if not raw_id:
                omissions.append({'sex': sex, 'team': row['Team_Name'], 'reason': 'no game team ID'})
                continue
            key = positive_int(raw_id)
            if key in seen:
                raise ValueError('duplicate game team in field')
            seen.add(key)
            price = prices.get(key)
            if price is None or price.get('active') is not True or price.get('is_team') is not True:
                omissions.append({'sex': sex, 'team': row['Team_Name'], 'reason': 'game team unavailable/inactive'})
                continue
            if price['gender'] != gender or price['name'].casefold() != row['Team_Name'].casefold():
                raise ValueError('game ID name/sex conflict')
            eligible[sex].append({'game_team_id': key, 'team': row['Team_Name'],
                'sex': sex, 'price': positive_int(price['price']), 'expected_points': score,
                'members': [row['Member_1'], row['Member_2']]})
        eligible[sex].sort(key=lambda r: r['game_team_id'])
    if any(not eligible[s] for s in eligible):
        raise ValueError('no eligible priced teams for one sex')
    frontiers = {s: _sex_frontier(rows, objective_field='expected_points',
        athletes_per_sex=6, budget=BUDGET, at_most=True) for s, rows in eligible.items()}
    best = None
    ladies_costs = sorted(frontiers['L'])
    for mc, ms in frontiers['M'].items():
        index = bisect.bisect_right(ladies_costs, BUDGET - mc) - 1
        if index < 0:
            continue
        lc = ladies_costs[index]
        ls = frontiers['L'][lc]
        chosen = [eligible['M'][i] for i in ms.selected] + [eligible['L'][i] for i in ls.selected]
        key = (-(ms.value + ls.value), mc + lc, tuple(r['game_team_id'] for r in chosen))
        if best is None or key < best[0]:
            best = key, chosen
    if best is None or not best[1]:
        raise ValueError('no eligible selection within budget')
    rows = [{**r, 'expected_points': float(r['expected_points'])} for r in best[1]]
    return {'schema_version': 'nordicnumbers.team-fantasy-selection/v1',
        'logical_date': day.isoformat(), 'selection_id': selection['selection_id'],
        'trading_close': selection['trading_close'], 'budget': BUDGET,
        'max_per_sex': 6, 'objective': 'sum saved production expected-points estimates',
        'total_price': best[0][1], 'expected_points': float(-best[0][0]),
        'counts': {s: sum(r['sex'] == s for r in rows) for s in eligible},
        'eligible_counts': {s: len(eligible[s]) for s in eligible}, 'rows': rows,
        'omissions': omissions,
        'catalog_scope': {'source_rows': len(catalog), 'active_single_sex_teams': len(prices),
                          'ignored_rows': ignored_catalog_rows},
        'publication': {'status': 'disabled'}}


def workbook_rows(path):
    from openpyxl import load_workbook
    book = load_workbook(path, read_only=True, data_only=True)
    try:
        if len(book.worksheets) != 1:
            raise ValueError('expected one production points sheet')
        sheet = book.worksheets[0]
        sheet.reset_dimensions()
        rows = iter(sheet.iter_rows(values_only=True))
        headers = next(rows)
        result = [dict(zip(headers, r)) for r in rows if any(v is not None for v in r)]
        if not result:
            raise ValueError('empty production points workbook')
        return result
    finally:
        book.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ('selection', 'catalog', 'rules', 'men_points', 'ladies_points', 'men_roster', 'ladies_roster', 'output_dir'):
        parser.add_argument('--'+key.replace('_','-'), type=Path, required=True)
    parser.add_argument('--logical-date', required=True)
    args = parser.parse_args()
    if args.output_dir.exists():
        raise ValueError('fresh output directory required')
    if '100 000 fantasy dollars' not in args.rules.read_text():
        raise ValueError('retained public budget rule missing')
    pools = {}
    for sex, prefix in [('M', 'men'), ('L', 'ladies')]:
        with getattr(args, prefix+'_roster').open(newline='') as f:
            roster = list(csv.DictReader(f))
        pools[sex] = workbook_rows(getattr(args, prefix+'_points')), roster
    now = datetime.now(timezone.utc)
    result = recommend(selection=json.loads(args.selection.read_bytes()),
        catalog=json.loads(args.catalog.read_bytes()), pools=pools,
        logical_date=args.logical_date, now=now)
    result['generated_at'] = now.isoformat()
    result['inputs'] = {k: {'path': str(v.resolve()), 'sha256': hashlib.sha256(v.read_bytes()).hexdigest(),
        'bytes': v.stat().st_size} for k,v in vars(args).items() if isinstance(v,Path) and k != 'output_dir'}
    lines = ['### FantasyXC — Friday Team Sprint', '',
        'Production-model expected points with fresh FantasyXC team prices. '+
        f'Budget: {BUDGET:,}; up to six national teams per sex. No account selections submitted.', '',
        '| Sex | Team | Members | Price | Expected points |','|---|---|---|---:|---:|']
    for row in result['rows']:
        cells = [row['sex'],row['team'],' / '.join(row['members']),str(row['price']),f"{row['expected_points']:.2f}"]
        if any('|' in c or '\n' in c or '<' in c for c in cells):
            raise ValueError('unsafe display text')
        lines.append('| '+' | '.join(cells)+' |')
    lines += ['',f"Total price: {result['total_price']:,}. Expected points: {result['expected_points']:.2f}.",
        '',f"Game selection {result['selection_id']}; closes {result['trading_close']}. "+
        'Conditional on the modeled official team field. Uses the existing model’s grouped-position expected-points estimate; forecasts are uncertain.',
        '',f"Eligible priced teams: M {result['eligible_counts']['M']}, L {result['eligible_counts']['L']}; "+
        f"unavailable/unmatched game entries: {len(result['omissions'])}.",
        '', '[FantasyXC game and rules](https://www.fantasyxc.se/info/rules).']
    args.output_dir.mkdir(parents=True)
    (args.output_dir/'team-fantasy.json').write_text(json.dumps(result,indent=2,allow_nan=False)+'\n')
    (args.output_dir/'team-fantasy.md').write_text('\n'.join(lines)+'\n')

if __name__ == '__main__':
    main()
