"""Derived-only, draft-only paired forecast evaluation. Never fetches odds or runs models."""
import argparse
from collections import defaultdict
from datetime import datetime
import hashlib
import json
import math
import re
from pathlib import Path

SCHEMA = 'nordicnumbers.race-picks-market-pairs/v1'
CREDIT = '[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)'
TARGETS = {'win', 'top3', 'top10'}
SPORTS = {'cross-country', 'biathlon'}


def require(test, message):
    if not test:
        raise ValueError(message)


def keys(value, expected):
    require(isinstance(value, dict) and set(value) == set(expected.split()), 'Unexpected/missing input fields')


def timestamp(value):
    if value is None:
        return None
    result = datetime.fromisoformat(value.replace('Z', '+00:00'))
    require(result.tzinfo is not None, 'Timestamp needs an explicit timezone')
    return result


def digest(value, optional=False):
    require((optional and value is None) or (isinstance(value, str) and len(value) == 64 and all(c in '0123456789abcdef' for c in value)), 'Invalid source digest')


def archived_probability(header, value):
    """Only archived position probabilities; never convert expected points/means."""
    require(header in ('Win', 'Podium', 'Top-10'), 'Not an archived probability column')
    if value is None:
        return None
    require(type(value) in (int, float) and math.isfinite(value) and 0 <= value <= 100, 'Archived percentage outside 0..100')
    return value / 100


def recorded_range(rows, key):
    values = [row[key] for row in rows if row[key] is not None]
    return {'start':min(values,key=timestamp) if values else None,
            'end':max(values,key=timestamp) if values else None,
            'unknown_count':len(rows)-len(values)}


def probabilities(rows):
    result = {}
    for row in rows:
        keys(row, 'athlete_key probability')
        key, value = row['athlete_key'], row['probability']
        require(isinstance(key, str) and key and key not in result, 'Missing/duplicate participant identity')
        require(value is None or (type(value) in (float, int) and math.isfinite(value) and 0 <= value <= 1), 'Probability must be finite 0..1 or null')
        result[key] = value
    return result


def inspect_event(event):
    keys(event, 'event_key sport sex date target stage entity_kind binding timing model market outcome')
    require(event['entity_kind'] in ('athlete', 'team', 'unknown'), 'Invalid forecast entity kind')
    require(event['stage'] in ('race_final', 'qualification', 'unknown'), 'Invalid event stage')
    require(event['sport'] in SPORTS and event['sex'] in ('M', 'L') and event['target'] in TARGETS, 'Unsupported event scope')
    require(isinstance(event['event_key'], str) and ':' in event['event_key'], 'Namespaced native event key required')
    datetime.strptime(event['date'], '%Y-%m-%d')
    binding, timing, model, market, outcome = (event[k] for k in ('binding', 'timing', 'model', 'market', 'outcome'))
    keys(binding, 'status receipt_sha256')
    require(binding['status'] in ('verified', 'unknown', 'conflict'), 'Invalid binding status')
    digest(binding['receipt_sha256'], optional=True)
    require(binding['status'] != 'verified' or binding['receipt_sha256'] is not None, 'Verified binding needs receipt')
    keys(timing, 'start_at start_verified cutoff_at')
    require(type(timing['start_verified']) is bool, 'Invalid start verification')
    start, cutoff = timestamp(timing['start_at']), timestamp(timing['cutoff_at'])
    require(not timing['start_verified'] or start is not None, 'Verified start missing')
    for data in (model, market):
        require(data['event_key'] == event['event_key'], 'Cross-event attribution mismatch')
        digest(data['snapshot_sha256'], optional=True)
        probabilities(data['rows'])
    keys(model, 'event_key status availability availability_authority original_revision generation_at published_at snapshot_sha256 probability_unit field_count rows')
    require(model['availability_authority'] in ('retained_snapshot', 'publication_proxy', 'reconstruction', 'unknown'), 'Invalid forecast timing authority')
    require(model['original_revision'] is None or isinstance(model['original_revision'], str) and re.fullmatch('[0-9a-f]{40}', model['original_revision']), 'Invalid forecast archive revision')
    generated = timestamp(model['generation_at'])
    require(model['status'] in ('original_archive', 'reconstructed', 'missing'), 'Invalid forecast vintage')
    require(model['availability'] in ('verified_pre_race', 'unknown', 'late'), 'Invalid forecast availability')
    require(model['probability_unit'] == 'probability_0_1', 'Convert archived percent explicitly; no score-to-probability conversion')
    require(type(model['field_count']) is int and model['field_count'] == len(model['rows']), 'Original forecast row set/count mismatch')
    published = timestamp(model['published_at'])
    require(generated is None or published is None or generated <= published, 'Forecast generation follows publication')
    require(generated is None or cutoff is None or generated <= cutoff, 'Forecast generation follows information cutoff')
    keys(market, 'event_key status availability availability_authority quoted_at captured_at confirmation_at source_cutoff_at snapshot_sha256 provider_event_id provider_market_id bookmaker normalization settlement field_complete rows')
    require(market['availability_authority'] in ('retained_snapshot', 'provider_historical_snapshot', 'unknown'), 'Invalid market timing authority')
    captured = timestamp(market['captured_at'])
    timestamp(market['confirmation_at'])
    require(market['status'] in ('available', 'missing', 'unknown'), 'Invalid market availability')
    require(market['availability'] in ('verified_pre_race', 'unknown', 'late'), 'Invalid market timing')
    require(market['normalization'] in ('proportional_implied_winner', 'unavailable'), 'Unsupported de-vig method')
    require(market['settlement'] in ('standard_no_dead_heat', 'unsupported', 'unknown'), 'Invalid settlement status')
    require(market['field_complete'] is None or type(market['field_complete']) is bool, 'Invalid market field coverage')
    require(market['bookmaker'] is None or isinstance(market['bookmaker'], str) and re.fullmatch(r'[A-Za-z0-9 ._-]{1,80}', market['bookmaker']), 'Invalid selected-book label')
    quote, source_cutoff = timestamp(market['quoted_at']), timestamp(market['source_cutoff_at'])
    require(quote is None or captured is None or quote <= captured, 'Quote update follows snapshot capture')
    keys(outcome, 'event_key status source_sha256 settlement rows')
    require(outcome['event_key'] == event['event_key'], 'Outcome event mismatch')
    require(outcome['status'] in ('complete', 'incomplete', 'unknown'), 'Invalid outcome coverage')
    require(outcome['settlement'] in ('standard_no_dead_heat', 'unsupported', 'unknown'), 'Invalid outcome settlement')
    digest(outcome['source_sha256'], optional=True)
    truth = {}
    for row in outcome['rows']:
        keys(row, 'athlete_key hit status')
        key = row['athlete_key']
        require(isinstance(key, str) and key and key not in truth, 'Duplicate/missing outcome identity')
        require(row['hit'] is None or type(row['hit']) is int and row['hit'] in (0, 1), 'Unknown outcomes are null, not zero')
        require(row['status'] in ('finished', 'dnf', 'dns', 'dsq', 'unknown'), 'Invalid official result status')
        require(row['status'] != 'unknown' or row['hit'] is None, 'Unknown status cannot provide a scored outcome')
        truth[key] = row['hit']
    reasons = []
    if event['entity_kind'] != 'athlete': reasons.append('individual_athlete_market_only')
    if event['stage'] != 'race_final': reasons.append('not_verified_race_final')
    if binding['status'] != 'verified': reasons.append('identity_or_event_binding_' + binding['status'])
    if event['target'] != 'win': reasons.append('top_n_market_not_established')
    if outcome['status'] != 'complete' or outcome['source_sha256'] is None: reasons.append('incomplete_official_outcomes')
    if outcome['settlement'] != 'standard_no_dead_heat' or market['settlement'] != 'standard_no_dead_heat': reasons.append('settlement_unsupported_or_unknown')
    if any(value is None for value in truth.values()): reasons.append('unknown_official_outcomes')
    if event['target'] == 'win' and outcome['status'] == 'complete' and sum(value or 0 for value in truth.values()) != 1: reasons.append('official_winner_not_unique')
    if market['status'] != 'available': reasons.append('market_' + market['status'])
    if market['field_complete'] is not True: reasons.append('market_field_incomplete_or_unknown')
    if market['normalization'] != 'proportional_implied_winner': reasons.append('normalization_unavailable')
    if not all(market[k] for k in ('provider_event_id', 'provider_market_id', 'bookmaker', 'snapshot_sha256')): reasons.append('missing_market_receipt')
    if model['status'] == 'missing' or model['snapshot_sha256'] is None: reasons.append('forecast_missing')
    mod, mar = probabilities(model['rows']), probabilities(market['rows'])
    if set(mod) != set(truth) or any(p is None for p in mod.values()): reasons.append('forecast_field_incomplete_or_mismatched')
    if set(mar) != set(truth) or any(p is None for p in mar.values()): reasons.append('market_field_incomplete_or_mismatched')
    if market['field_complete'] is True and market['normalization'] == 'proportional_implied_winner' and event['target'] == 'win':
        require(mar and all(p is not None for p in mar.values()) and abs(sum(mar.values()) - 1) <= 1e-8, 'Complete winner market must sum to one; never renormalize joined rows')
    matched = sorted(k for k in truth if truth[k] is not None and mod.get(k) is not None and mar.get(k) is not None)
    if not matched: reasons.append('no_paired_known_outcomes')
    if event['target'] == 'win' and sum(truth[k] for k in matched) != 1: reasons.append('winner_not_covered_exactly_once')
    timing_reasons = []
    if not timing['start_verified'] or start is None or cutoff is None or cutoff > start: timing_reasons.append('unverified_start_or_cutoff')
    if model['availability_authority'] != 'retained_snapshot' or model['original_revision'] is None: timing_reasons.append('forecast_availability_not_source_qualified')
    if market['availability_authority'] == 'unknown' or captured is None: timing_reasons.append('market_availability_not_source_qualified')
    if market['availability_authority'] == 'retained_snapshot' and (captured is None or cutoff is None or captured > cutoff): timing_reasons.append('market_retention_after_cutoff')
    if model['status'] != 'original_archive': timing_reasons.append('forecast_not_original_archive')
    if model['availability'] != 'verified_pre_race' or published is None or cutoff is None or published > cutoff: timing_reasons.append('forecast_timing_unknown_or_late')
    if market['availability'] != 'verified_pre_race' or quote is None or source_cutoff is None or cutoff is None or quote > source_cutoff or source_cutoff > cutoff: timing_reasons.append('market_timing_unknown_or_late')
    return reasons, timing_reasons, mod, mar, truth, matched


def evaluate(document):
    keys(document, 'schema_id data_status season period approval_receipt_sha256 book_policy events')
    require(isinstance(document['season'], str) and re.fullmatch(r'[0-9]{4}/[0-9]{2}', document['season']) is not None, 'Season must be a YYYY/YY label')
    keys(document['book_policy'], 'method bookmaker receipt_sha256')
    require(document['book_policy']['method'] in ('predeclared_single_book', 'unknown'), 'Unsupported book selection policy')
    digest(document['book_policy']['receipt_sha256'], optional=True)
    require(document['schema_id'] == SCHEMA, 'Unknown paired-input version')
    require(document['data_status'] in ('synthetic_fixture', 'unapproved', 'approved_paired_data'), 'Invalid data approval status')
    digest(document['approval_receipt_sha256'], optional=True)
    require(document['data_status'] != 'approved_paired_data' or document['approval_receipt_sha256'] is not None, 'Real headline data needs reviewed approval receipt')
    keys(document['period'], 'start end')
    first, last = document['period']['start'], document['period']['end']
    require(datetime.strptime(first, '%Y-%m-%d') <= datetime.strptime(last, '%Y-%m-%d'), 'Invalid comparison period')
    seen, cohorts, reasons_count = set(), defaultdict(list), defaultdict(int)
    policies = defaultdict(list)
    diagnostics = []
    coverage = defaultdict(lambda: defaultdict(int))
    for event in document['events']:
        require(first <= event['date'] <= last, 'Event outside declared comparison period')
        key = (event['event_key'], event['target'])
        require(key not in seen, 'Duplicate event/target would overweight race')
        seen.add(key)
        reasons, timing, mod, mar, truth, paired = inspect_event(event)
        book_policy = document['book_policy']
        if book_policy['method'] != 'predeclared_single_book' or book_policy['receipt_sha256'] is None: reasons.append('book_selection_policy_unverified')
        elif event['market']['bookmaker'] != book_policy['bookmaker']: reasons.append('bookmaker_differs_from_predeclared_selection')
        group = event['sport'] + '/' + event['sex'] + '/' + event['target']
        counts = coverage[group]
        counts['attempted_events'] += 1
        counts['official_entries'] += len(truth)
        counts['forecast_entries'] += len(mod)
        counts['market_entries'] += len(mar)
        counts['paired_known_entries'] += len(paired)
        counts['forecast_entries_not_paired'] += len(mod)-len(paired)
        counts['market_entries_not_paired'] += len(mar)-len(paired)
        counts['unpaired_or_unknown_official_entries'] += len(truth) - len(paired)
        if document['data_status'] == 'unapproved': timing.append('paired_inputs_not_approved')
        for reason in reasons + timing: reasons_count[reason] += 1
        track = 'unavailable' if reasons else 'development' if timing else 'paired_pre_race'
        diagnostics.append({'event_key':event['event_key'], 'sport':event['sport'], 'sex':event['sex'], 'target':event['target'], 'date':event['date'],
                            'track':track, 'unavailable_reasons':reasons, 'development_reasons':timing,
                            'official_entries':len(truth), 'forecast_entries':len(mod), 'market_entries':len(mar), 'paired_known_entries':len(paired),
                            'forecast_snapshot_sha256':event['model']['snapshot_sha256'], 'market_snapshot_sha256':event['market']['snapshot_sha256'],
                            'binding_receipt_sha256':event['binding']['receipt_sha256'],
                            'quote_at':event['market']['quoted_at'], 'cutoff_at':event['timing']['cutoff_at']})
        if reasons:
            counts['unavailable_events'] += 1
            continue
        track = 'development' if timing or document['data_status'] == 'unapproved' else 'paired_pre_race'
        counts[track + '_events'] += 1
        n = len(paired)
        policies[(group, track)].append({'bookmaker':event['market']['bookmaker'], 'quoted_at':event['market']['quoted_at'], 'cutoff_at':event['timing']['cutoff_at'], 'event_date':event['date']})
        cohorts[(group, track)].append([(mod[k], mar[k], truth[k], 1 / n) for k in paired])
    summaries = []
    for (group, track), races in sorted(cohorts.items()):
        model_brier = sum(sum((p-y)**2*w for p,q,y,w in race) for race in races) / len(races)
        market_brier = sum(sum((q-y)**2*w for p,q,y,w in race) for race in races) / len(races)
        calibration = {}
        for label, index in (('model', 0), ('market', 1)):
            bins = []
            for i in range(10):
                rows = [(row, r) for r,race in enumerate(races) for row in race if min(int(row[index]*10),9) == i]
                mass = sum(row[3] for row,r in rows)
                bins.append({'lower':i/10,'upper':(i+1)/10,'entries':len(rows),'events':len({r for row,r in rows}),
                             'race_weight':mass/len(races),
                             'mean_probability':sum(row[index]*row[3] for row,r in rows)/mass if mass else None,
                             'observed_frequency':sum(row[2]*row[3] for row,r in rows)/mass if mass else None})
            calibration[label] = bins
        policy = policies[(group, track)]
        books = sorted({p['bookmaker'] for p in policy})
        book_counts = [{'bookmaker':book, 'n_events':sum(p['bookmaker']==book for p in policy)} for book in books]
        provenance = {'selected_books':book_counts, 'normalization':'proportional_implied_winner',
                      'quote_range':recorded_range(policy, 'quoted_at'),
                      'cutoff_range':recorded_range(policy, 'cutoff_at'),
                      'event_dates':{'start':min(p['event_date'] for p in policy), 'end':max(p['event_date'] for p in policy)},
                      'binding':'source-qualified native event and participant keys, not sport/date joins'}
        sport,sex,target = group.split('/')
        summaries.append({'sport':sport,'sex':sex,'target':target,'track':track,'n_events':len(races),'n_paired_entries':sum(map(len,races)),
                          'model_brier':model_brier,'market_brier':market_brier,'model_minus_market_brier':model_brier-market_brier,'calibration':calibration,'market_policy':provenance})
    return {'schema_id':'nordicnumbers.race-picks-market-report/v1','data_status':document['data_status'],
            'publication_status':'draft','season':document['season'],'period':document['period'],
            'approval_receipt_sha256':document['approval_receipt_sha256'],
            'metric':{'name':'Binary Brier, equal race weighting','formula':'mean_race(mean_paired_athlete((probability - outcome)^2))','lower_is_better':True,'accuracy_percentage':False},
            'coverage':dict(coverage),'exclusions':dict(reasons_count),'cohorts':summaries,'event_diagnostics':diagnostics,
            'limitations':['Winner markets only; Top3/Top10 unavailable until separate market/settlement evidence exists.',
                           'Scored races require matching complete official, forecast and market fields; missing probabilities are never zero-filled or renormalized.',
                           'Development records are separate from the paired pre-race cohort. No uncertainty or improvement claim is established.'],
            'source_credit':CREDIT}


def chart(cohort):
    """Aggregate reliability only; no prices, names, event or participant records."""
    lines=['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 480 390" role="img" aria-labelledby="title desc">',
           '<title id="title">Paired forecast calibration</title><desc id="desc">Mean forecast probability versus observed frequency, weighted equally per race. Empty bins omitted.</desc>',
           '<rect width="480" height="390" fill="white"/>','<g font-family="serif" font-size="22" fill="#222">',
           '<path d="M65 30V320H440" fill="none" stroke="#222"/><path d="M65 320L440 30" stroke="#777" stroke-dasharray="4 4"/>']
    for i in range(6):
        v=i/5;x=65+375*v;y=320-290*v
        lines.extend([f'<text x="{x}" y="342" text-anchor="middle">{v:.1f}</text>',f'<text x="53" y="{y+5}" text-anchor="end">{v:.1f}</text>'])
    for label,color in (('model','#1f5e91'),('market','#9c421b')):
        for b in cohort['calibration'][label]:
            if b['mean_probability'] is not None:
                x=65+375*b['mean_probability'];y=320-290*b['observed_frequency']
                lines.append(f'<circle cx="{x}" cy="{y}" r="5" fill="{color}"/>' if label=='model' else f'<rect x="{x-5}" y="{y-5}" width="10" height="10" fill="{color}"/>')
    lines.extend(['<text x="252" y="372" text-anchor="middle">Mean forecast probability</text>', '<text transform="translate(17 175) rotate(-90)" text-anchor="middle">Observed frequency</text>', '<text x="75" y="20" fill="#1f5e91">● Model</text><text x="205" y="20" fill="#9c421b">■ Market</text>', '</g></svg>'])
    return '\n'.join(lines)+'\n'


def render(report):
    lines=['---','title: "Race Picks and the market: season-to-date comparison"','draft: true','tags: ["race-picks", "methodology"]','---','',
           'This draft is a comparison scaffold. Real performance claims require reviewed paired inputs.','',
           'Winner probabilities are compared only for cross-country and biathlon. Top-three and top-ten market comparisons are unavailable.','',
           f"Comparison window: {report['period']['start']} to {report['period']['end']}. Input status: {report['data_status']}.",'',
           'The Brier score is the squared difference between a probability and a binary outcome (1 for the winner, 0 otherwise). Lower is better. We average over paired athletes within each race, then give every race equal weight. This is not an accuracy percentage.','',
           'Market probabilities use proportional removal of the winner-book margin, from a complete same-book, same-time field. Forecast and market snapshots must both precede the same information cutoff and verified race start.','']
    figures={}
    for i,c in enumerate(report['cohorts']):
        lines += [f"## {c['sport']} · {'Women' if c['sex']=='L' else 'Men'} · {c['target']} · {c['track']}",'',f"{c['n_events']} races; {c['n_paired_entries']} paired athlete entries.",'',
                  '| Forecast | Mean Brier score |','| --- | ---: |',f"| Model | {c['model_brier']:.6f} |",f"| Market | {c['market_brier']:.6f} |",'',
                  'These descriptive scores do not establish superiority or statistical significance.','']
        policy=c['market_policy']
        lines += ['Selected books: '+', '.join(f"{b['bookmaker']} ({b['n_events']} races)" for b in policy['selected_books'])+'.', '',
                  f"Quote timestamps: {policy['quote_range']['start'] or 'Not recorded'} to {policy['quote_range']['end'] or 'Not recorded'} ({policy['quote_range']['unknown_count']} unknown). Information cutoffs: {policy['cutoff_range']['start'] or 'Not recorded'} to {policy['cutoff_range']['end'] or 'Not recorded'} ({policy['cutoff_range']['unknown_count']} unknown).", '',
                  'Native event and athlete bindings are required; sport and date alone do not establish a pair.', '']
        name=f'calibration-{i}.svg';figures[name]=chart(c)
        lines += [f'![Race-weighted calibration: circles represent model, squares market; both axes run from 0 to 1.]({name})','',
                  '| Forecast | Probability bin | Entries | Races | Mean probability | Observed frequency |',
                  '| --- | --- | ---: | ---: | ---: | ---: |']
        for label,bins in c['calibration'].items():
            for b in bins:
                if b['entries']:
                    lines.append(f"| {label} | {b['lower']:.1f}–{b['upper']:.1f} | {b['entries']} | {b['events']} | {b['mean_probability']:.4f} | {b['observed_frequency']:.4f} |")
        lines += ['']
    lines += ['## Coverage and exclusions','','Scored races require matching complete official, forecast and market fields. Incomplete fields are unavailable; no missing or unmatched athlete is assigned zero probability. Late, reconstructed and timing-unknown records stay in the development section.','',
              '| Scope | Attempted races | Pre-race paired | Development | Unavailable | Paired known entries | Unpaired/unknown official entries |',
              '| --- | ---: | ---: | ---: | ---: | ---: | ---: |']
    for group,c in sorted(report['coverage'].items()):
        lines.append(f"| {group} | {c.get('attempted_events',0)} | {c.get('paired_pre_race_events',0)} | {c.get('development_events',0)} | {c.get('unavailable_events',0)} | {c.get('paired_known_entries',0)} | {c.get('unpaired_or_unknown_official_entries',0)} |")
    lines += ['', '| Reason (events may have several) | Count |','| --- | ---: |']
    lines += [f'| {k} | {v} |' for k,v in sorted(report['exclusions'].items())]
    lines += ['',*report['limitations'],'',CREDIT,'']
    return '\n'.join(lines),figures


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--private-input',required=True,type=Path)
    parser.add_argument('--output-dir',required=True,type=Path)
    args=parser.parse_args()
    raw=args.private_input.read_bytes()
    document=json.loads(raw,parse_constant=lambda _:require(False,'Nonfinite JSON'))
    report=evaluate(document)
    report['paired_input_sha256']=hashlib.sha256(raw).hexdigest()
    post,figures=render(report)
    args.output_dir.mkdir(parents=True,exist_ok=False)
    (args.output_dir/'report.json').write_text(json.dumps(report,indent=2,allow_nan=False)+'\n')
    (args.output_dir/'index.md').write_text(post)
    for name,svg in figures.items():(args.output_dir/name).write_text(svg)

if __name__=='__main__':main()
