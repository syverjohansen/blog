"""Independent, opt-in provider-ledger validation for prediction-only runtime inputs.

No acquisition, qualification issuance, producer execution or history writes. Pins
must come from the calling review authority, particularly the qualification pin.
"""
from __future__ import annotations

import csv
import hashlib
import io
import json
import math
import re
from copy import deepcopy
from datetime import date
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import parse_qs, urlparse

STREAMS = ('Elo', 'Distance_Elo', 'Distance_C_Elo', 'Distance_F_Elo',
           'Sprint_Elo', 'Sprint_C_Elo', 'Sprint_F_Elo', 'Classic_Elo', 'Freestyle_Elo')
A_CATEGORIES = {'OWG', 'SWC', 'WC', 'WSC'}
MERGED_SKI_REVISION = 'e46ece23f839a3308c8894bd595496779d830cc7'
PRODUCER_SHA256 = '317f4b0f9f4161b066199c7947105212cc8a8c6aab0e08429fe0d15a63d1c4d1'
V2_PRODUCER_REVISION = 'df5dd6c3f74c691044e107381ec02e84ef8090de'
V2_PRODUCER_SHA256 = 'e22d28a246c29e829eaa5410e2cdfdb69c4351384b58e30dcdded697e23f1979'
POLICY_SHA256 = 'b1e79f719b5c65fd3fb0926756c69bfae11a45efaccd35d55119df009a50a5d7'
PREFIX = 'nordicnumbers.xc-provider-'


class ProviderLedgerError(ValueError):
    """Static, path-free evidence rejection."""


def require(ok, message):
    if not ok:
        raise ProviderLedgerError(message)


def closed(obj, keys):
    require(type(obj) is dict and set(obj) == set(keys), 'closed fields differ')


def iso(value):
    require(type(value) is str and re.fullmatch(r'\d{4}-\d{2}-\d{2}', value), 'ISO date required')
    try:
        return date.fromisoformat(value)
    except ValueError:
        raise ProviderLedgerError('invalid calendar date') from None


def pin(value):
    require(type(value) is str and re.fullmatch('[0-9a-f]{64}', value), 'SHA256 required')
    return value


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def snapshot(path, expected, cap=16_000_000):
    pin(expected)
    path = Path(path)
    require(not any(p.is_symlink() for p in (path, *path.parents)) and path.is_file(),
            'regular nonsymlink input required')
    try:
        with path.open('rb') as handle:
            raw = handle.read(cap + 1)
    except OSError:
        raise ProviderLedgerError('cannot read evidence') from None
    require(len(raw) <= cap and digest(raw) == expected, 'evidence hash or size differs')
    return raw


def parse(raw):
    def pairs(items):
        out = {}
        for k, v in items:
            require(k not in out, 'duplicate JSON key')
            out[k] = v
        return out
    def floating(v):
        value = float(v)
        require(math.isfinite(value), 'nonfinite JSON')
        return value
    try:
        return json.loads(raw, object_pairs_hook=pairs, parse_float=floating,
                          parse_constant=lambda _: require(False, 'nonfinite JSON'))
    except (ValueError, UnicodeError, RecursionError):
        raise ProviderLedgerError('invalid evidence JSON') from None


def identity(obj):
    closed(obj, ('provider', 'sex', 'source_athlete_id'))
    p, s, n = (obj[k] for k in ('provider', 'sex', 'source_athlete_id'))
    prefix = {'fis': 'fis:cc:competitor:', 'flgr': 'flgr:'}.get(p)
    require(s in ('M', 'L') and prefix is not None and type(n) is str and
            re.fullmatch(re.escape(prefix) + '[0-9]+', n), 'provider identity differs')
    return p, s, n


def streams(obj):
    closed(obj, STREAMS)
    require(all(type(v) in (int, float) and math.isfinite(v) for v in obj.values()),
            'finite nine-stream ratings required')
    return obj


def anchor_streams(obj, allow_missing):
    if not allow_missing:
        return streams(obj)
    closed(obj, STREAMS)
    require(all(v is None or (type(v) in (int, float) and math.isfinite(v)) for v in obj.values()),
            'anchor stream must be finite or explicit null')
    return obj


def applicable_anchor_values(anchor, required):
    base = anchor['previous'] if anchor['event'] == 'Offseason' else anchor['ratings']
    require(all(type(base[s]) in (int, float) and math.isfinite(base[s]) for s in required),
            'missing finite event-applicable anchor stream')
    return {s: base[s] for s in required}


def bounded(items, limit=100_000):
    require(type(items) is list and len(items) <= limit, 'bounded list required')
    return items


def season(day):
    return day.year + int(day.month >= 7)


def regress(value, n):
    require(n >= 0, 'rating season moves backwards')
    for _ in range(n):
        value = value * .85 + 1300 * .15
    return value


def active(stream, distance, technique):
    return {'Elo': True, 'Distance_Elo': distance == 'Distance',
            'Sprint_Elo': distance == 'Sprint', 'Classic_Elo': technique == 'C',
            'Freestyle_Elo': technique == 'F',
            'Distance_C_Elo': distance == 'Distance' and technique == 'C',
            'Distance_F_Elo': distance == 'Distance' and technique == 'F',
            'Sprint_C_Elo': distance == 'Sprint' and technique == 'C',
            'Sprint_F_Elo': distance == 'Sprint' and technique == 'F'}[stream]


def equal(actual, expected):
    """Closed recursive comparison; booleans never masquerade as numeric fields."""
    if type(expected) in (int, float):
        require((type(expected) is not int or type(actual) is int) and type(actual) in (int, float) and math.isfinite(actual) and
                math.isclose(actual, expected, rel_tol=0, abs_tol=1e-10), 'returned arithmetic or count differs')
    elif type(expected) is dict:
        closed(actual, expected)
        for key in expected:
            equal(actual[key], expected[key])
    elif type(expected) is list:
        require(type(actual) is list and len(actual) == len(expected), 'returned list differs')
        for a, b in zip(actual, expected, strict=True):
            equal(a, b)
    else:
        require(type(actual) is type(expected) and actual == expected, 'returned evidence differs')


class _Catalog(HTMLParser):
    def __init__(self):
        super().__init__(); self.category = False; self.values = set()
    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == 'select':
            self.category = attrs.get('name') == 'categorycode' or attrs.get('id') == 'categorycode'
        if tag == 'option' and self.category and attrs.get('value'):
            self.values.add(attrs['value'])
    def handle_endtag(self, tag):
        if tag == 'select':
            self.category = False


def event_id(provider, url):
    u = urlparse(url)
    require(not u.username and not u.password and not u.fragment and u.scheme == 'https', 'source URL scope')
    if provider == 'fis':
        q = parse_qs(u.query)
        require(u.netloc == 'www.fis-ski.com' and u.path == '/DB/general/results.html' and
                q.get('sectorcode') == ['CC'] and len(q.get('raceid', [])) == 1 and
                re.fullmatch('[0-9]+', q['raceid'][0]), 'FIS event URL scope')
        return 'fis:cc:' + q['raceid'][0]
    require(provider == 'flgr' and u.netloc == 'flgr-results.ru' and not u.query and
            re.fullmatch('/results/[0-9]+/[0-9]+/?', u.path), 'FLGR event URL scope')
    return 'flgr:' + ':'.join(u.path.strip('/').split('/')[1:])


def _validate_provider_ledger(*, capture, observations, qualification, policy, ledger, report, pins):
    """Read each pinned input once, then independently reconstruct expected output.

    The caller supplies six externally authenticated SHA256s. No pin is inferred
    from a body's issuer/status and no producer module is imported or executed.
    """
    closed(pins, ('capture', 'observations', 'qualification', 'policy', 'ledger', 'report'))
    paths = dict(capture=capture, observations=observations, qualification=qualification,
                 policy=policy, ledger=ledger, report=report)
    raw = {k: snapshot(v, pins[k]) for k, v in paths.items()}
    c, q, p, got, receipt = (parse(raw[k]) for k in ('capture', 'qualification', 'policy', 'ledger', 'report'))
    require(pins['policy'] == POLICY_SHA256, 'reviewed policy pin differs')
    closed(q, ('schema_version', 'issuer', 'status', 'capture_report_sha256', 'policy_sha256',
               'as_of', 'events', 'identities', 'anchors'))
    partial = q['schema_version'] == PREFIX + 'prediction-qualification/v2'
    version = 'v2' if partial else 'v1'
    require(q['schema_version'] in (PREFIX + 'prediction-qualification/v1', PREFIX + 'prediction-qualification/v2') and q['issuer'] == 'root' and
            q['status'] == 'reviewed_prediction_inputs_only' and q['capture_report_sha256'] == pins['capture'] and
            q['policy_sha256'] == pins['policy'], 'qualification/source binding differs')
    cutoff = iso(q['as_of'])
    require(p['prediction_elo']['selected_k_factor'] == 4 and p['prediction_elo']['initial_prior'] == 1300,
            'K4/prior policy differs')
    require(c.get('schema_version') == 'nordicnumbers.xc-prediction-source-capture/v1' and
            c.get('status') == 'captured_evidence_not_numeric_ledger' and c.get('as_of') == q['as_of'] and
            c.get('numeric_prediction_ledger') is None and
            all(c.get(k) is False for k in ('canonical_mapping_applied', 'accepted_history_modified', 'publication_eligible')),
            'capture effects/status differ')
    require(c['source_observations_sha256'] == pins['observations'], 'observation pin differs')
    pages = {}; categories = set(); consumed = 0
    for page in bounded(c['pages'], 16):
        name = page['file']
        require(type(name) is str and re.fullmatch(r'raw-[0-9a-f]{64}\.html', name), 'raw member path differs')
        body = snapshot(Path(capture).parent / name, page['sha256'], 2_000_000)
        require(type(page['bytes']) is int and page['bytes'] == len(body) and page['url'] not in pages,
                'raw descriptor differs')
        require(page['provider'] in ('fis', 'flgr') and page['response']['status'] == 200 and
                page['response']['url'] == page['url'], 'raw transport differs')
        consumed += len(body); pages[page['url']] = page
        if page['provider'] == 'fis' and '/calendar-results.html?' in page['url']:
            parser = _Catalog(); parser.feed(body.decode('utf-8')); categories |= parser.values - A_CATEGORIES
    require(consumed <= 16_000_000 and type(c['bytes_consumed']) is int and c['bytes_consumed'] == consumed,
            'capture bytes differ')
    events = {}
    for e in bounded(q['events'], 16):
        closed(e, ('provider', 'source_event_id', 'date', 'sex', 'category', 'distance', 'technique',
                   'source_sha256', 'format', 'evidence_sha256'))
        ek = e['provider'], e['source_event_id'], e['date'], e['sex']
        require(ek not in events and iso(e['date']) < cutoff and e['sex'] in ('M', 'L') and
                e['format'] == 'individual_snow_classified' and e['distance'] in ('Sprint', 'Distance') and
                e['technique'] in ('C', 'F'), 'qualified event scope differs')
        pin(e['source_sha256']); pin(e['evidence_sha256'])
        require(e['category'] in categories if e['provider'] == 'fis' else e['provider'] == 'flgr' and e['category'] == 'FLGR',
                'non-A provider category differs')
        matches = [r for r in bounded(c['races'], 16) if
                   (r['provider'], event_id(r['provider'], r['source_url']), r['date'], r['sex']) == ek]
        require(len(matches) == 1, 'capture event join differs')
        r = matches[0]
        require(r['status'] == 'captured_source_candidate_only' and r['source_sha256'] == e['source_sha256'] and
                r['category'] == e['category'] and r['source_url'] in pages and
                pages[r['source_url']]['sha256'] == e['source_sha256'] and
                all(r.get(k) is False for k in ('roller', 'team_label', 'qualification_label')), 'captured format/source differs')
        events[ek] = e
    identities = {}; subjects = set()
    for item in bounded(q['identities']):
        closed(item, ('identity', 'role', 'canonical_id', 'first_a_tier_date', 'forecast_identity', 'evidence_sha256'))
        key = identity(item['identity']); pin(item['evidence_sha256'])
        require(key not in identities and item['role'] in ('anchor', 'pre_debut'), 'identity duplicate/role differs')
        if item['first_a_tier_date'] is not None:
            iso(item['first_a_tier_date'])
        if item['role'] == 'anchor':
            require(type(item['canonical_id']) is str and item['canonical_id'] and
                    item['first_a_tier_date'] is not None and item['forecast_identity'] is None, 'anchor identity differs')
        else:
            fk = identity(item['forecast_identity'])
            require(fk[0] == 'fis' and fk[1] == key[1] and fk not in subjects and
                    (key[0] != 'fis' or fk == key) and item['canonical_id'] is None, 'reviewed forecast crosswalk differs')
            subjects.add(fk)
        identities[key] = item
    anchors = {}
    for a in bounded(q['anchors']):
        closed(a, ('canonical_id', 'sex', 'date', 'season', 'event', 'ratings', 'previous', 'evidence_sha256'))
        day = iso(a['date']); pin(a['evidence_sha256']); anchor_streams(a['ratings'], partial); anchor_streams(a['previous'], partial)
        ak = a['sex'], a['canonical_id'], a['date']
        require(type(a['canonical_id']) is str and a['canonical_id'] and a['sex'] in ('M', 'L') and ak not in anchors and
                type(a['season']) is int and a['season'] == season(day) and a['event'] in ('A_tier_race', 'Offseason'), 'anchor scope differs')
        anchors[ak] = a
    reader = csv.DictReader(io.StringIO(raw['observations'].decode('utf-8')))
    fields = ('provider', 'source_event_id', 'source_athlete_id', 'source_competitor_id', 'source_code',
              'source_name', 'source_nation', 'sex', 'date', 'place', 'category', 'source_url',
              'source_sha256', 'canonical_athlete_id')
    require(tuple(reader.fieldnames or ()) == fields, 'closed observation fields differ')
    rows = list(reader)
    require(len(rows) <= 100_000 and type(c['source_rows']) is int and c['source_rows'] == len(rows), 'observation count differs')
    grouped = {}; seen = set()
    for row in rows:
        require(set(row) == set(fields) and all(type(v) is str for v in row.values()), 'malformed observation row')
        key = identity({k: row[k] for k in ('provider', 'sex', 'source_athlete_id')})
        ek = key[0], row['source_event_id'], row['date'], key[1]
        require(ek in events and (*ek, key[2]) not in seen and not row['canonical_athlete_id'], 'observation identity/event differs')
        seen.add((*ek, key[2])); e = events[ek]
        require(row['category'] == e['category'] and row['source_sha256'] == e['source_sha256'] and
                row['source_url'] in pages and pages[row['source_url']]['sha256'] == e['source_sha256'] and
                event_id(key[0], row['source_url']) == ek[1] and re.fullmatch('[1-9][0-9]*', row['place']), 'observation source/place differs')
        grouped.setdefault(ek, []).append((key, row))
    require(set(grouped) == set(events), 'exact qualified event set differs')
    expected_rows = []; comparisons = []; omissions = []; states = {}
    for ek in sorted(grouped, key=lambda x: (x[2], x[0], x[1], x[3])):
        e = events[ek]; race = grouped[ek]; fixed = []; canonicals = set()
        for key, row in race:
            item = identities.get(key)
            if item is None:
                omissions.append(dict(identity={k: row[k] for k in ('provider', 'sex', 'source_athlete_id')},
                                      source_event_id=ek[1], reason='unqualified_identity_candidate_only'))
            elif item['role'] == 'anchor':
                require(iso(item['first_a_tier_date']) < iso(e['date']), 'anchor debut not strictly prior')
                options = [a for (sex, cid, day), a in anchors.items() if sex == key[1] and cid == item['canonical_id'] and day < e['date']]
                require(options, 'strictly prior anchor missing'); a = max(options, key=lambda a: a['date'])
                require(a['date'] >= item['first_a_tier_date'] and item['canonical_id'] not in canonicals, 'anchor chronology/duplicate differs')
                applicable_anchor_values(a, tuple(s for s in STREAMS if active(s, e['distance'], e['technique'])))
                canonicals.add(item['canonical_id']); fixed.append((row, item, a))
        for key, row in race:
            item = identities.get(key)
            if item is None or item['role'] == 'anchor':
                continue
            if item['first_a_tier_date'] is not None and item['first_a_tier_date'] <= e['date']:
                omissions.append(dict(identity=item['identity'], source_event_id=ek[1], reason='recorded_A_tier_path_required'))
                continue
            year = season(iso(e['date'])); old = states.get(key)
            before = {s: 1300.0 if old is None else regress(old['ratings'][s], year-old['season']) for s in STREAMS}
            evidence = []
            for ar, ai, a in fixed:
                score = float(int(row['place']) < int(ar['place'])) if row['place'] != ar['place'] else .5
                needed = tuple(s for s in STREAMS if active(s, e['distance'], e['technique']))
                base = applicable_anchor_values(a, needed)
                values = {s: regress(base[s], max(0, year-a['season'])) for s in needed}
                evidence.append((score, values))
                comparisons.append(dict(identity=item['identity'], source_event_id=ek[1], date=e['date'],
                                        anchor_canonical_id=ai['canonical_id'], anchor_date=a['date'],
                                        anchor_evidence_sha256=a['evidence_sha256'], score=score))
            after = {}
            for s in STREAMS:
                try:
                    after[s] = before[s] + 4 * sum(score - 1/(1+10**((av[s]-before[s])/400)) for score, av in evidence) if active(s, e['distance'], e['technique']) else before[s]
                except OverflowError:
                    raise ProviderLedgerError('anchor arithmetic out of range') from None
            states[key] = dict(season=year, ratings=after)
            expected_rows.append(dict(identity=item['identity'], forecast_identity=item['forecast_identity'],
                                      source_event_id=ek[1], date=e['date'], season=year, category=e['category'],
                                      distance=e['distance'], technique=e['technique'], place=int(row['place']),
                                      source_sha256=e['source_sha256'], identity_evidence_sha256=item['evidence_sha256'],
                                      event_evidence_sha256=e['evidence_sha256'], k_factor=4.0, anchor_comparisons=len(evidence),
                                      update_status='updated_from_fixed_anchors' if evidence else 'anchor_free_no_update',
                                      previous=before, ratings=after))
    require(expected_rows, 'no qualified pre-debut ledger rows')
    sources = {k: pins[k] for k in ('capture', 'observations', 'qualification', 'policy')}
    expected = dict(schema_version=PREFIX+'fixed-anchor-ledger/'+version, as_of=q['as_of'], source_sha256=sources,
                    rows=expected_rows, comparisons=comparisons, omissions=omissions)
    equal(got, expected)
    equal(receipt, dict(schema_version=PREFIX+'fixed-anchor-report/'+version, status='prediction_only_ledger_ready',
                        ledger_sha256=pins['ledger'], ledger_rows=len(expected_rows), omissions=len(omissions), k_factor=4.0,
                        verified_anchor_updates=0, unknown_vs_unknown_comparisons=0,
                        accepted_history_modified=False, publication_authorized=False, source_sha256=sources))
    return dict(ledger=deepcopy(got), qualification=deepcopy(q), pins=dict(pins))


def validate_provider_ledger(**inputs):
    """Reject expected malformed-input failures with a static, path-free receipt."""
    try:
        return _validate_provider_ledger(**inputs)
    except ProviderLedgerError:
        raise
    except (KeyError, TypeError, IndexError, OverflowError, UnicodeError, OSError, csv.Error, RecursionError):
        raise ProviderLedgerError('malformed provider evidence') from None


def apply_provider_overlay(validated, by_sex, baseline):
    """Overlay only externally qualified pre-debut subjects; retain provider proof.

    Baseline is the existing validated recorded-history/newcomer shadow overlay.
    A pre-race forecast on the debut day may use strictly prior proxy evidence.
    Recorded debut results still start at1300; after debut, missing accepted
    history is an error, never permission for a stale proxy.
    """
    require(baseline is not None, 'validated recorded-history baseline required')
    output = deepcopy(baseline); used = []; exclusions = []
    q = validated['qualification']; ledger = validated['ledger']
    qualified = {identity(i['forecast_identity']): i for i in q['identities'] if i['role'] == 'pre_debut'}
    for sex, source_rows in by_sex.items():
        for row in source_rows:
            k = sex, row['race_id'], row['canonical_athlete_id']
            require(k in output, 'baseline subject missing')
            current = output[k]
            # Explicit competitor ID is distinct from the FIS code and canonical ID.
            native = row['fis_competitor_id'].strip()
            if not native:
                continue
            require(re.fullmatch('[0-9]+', native), 'forecast competitor ID differs')
            subject = 'fis', sex, 'fis:cc:competitor:' + native
            item = qualified.get(subject)
            if item is None:
                continue
            day = iso(row['race_date'])
            require(iso(q['as_of']) <= day, 'qualification snapshot after forecast date')
            first = None if item['first_a_tier_date'] is None else iso(item['first_a_tier_date'])
            if current['rating_source'] == 'accepted_official_elo':
                exclusions.append(dict(subject=item['forecast_identity'], reason='accepted_A_tier_history_preserved'))
                continue
            if first is not None and first < day:
                raise ProviderLedgerError('post-debut accepted history missing')
            candidates = [r for r in ledger['rows'] if identity(r['forecast_identity']) == subject and iso(r['date']) < day]
            if not candidates:
                exclusions.append(dict(subject=item['forecast_identity'], reason='no_strictly_prior_provider_row'))
                continue
            latest = max(candidates, key=lambda r: r['date'])
            require(sum(r['date'] == latest['date'] for r in candidates) == 1, 'ambiguous latest provider row')
            ratings = {s: regress(latest['ratings'][s], season(day)-latest['season']) for s in STREAMS}
            output[k] = {**current, 'rating_source': 'fixed_anchor_prediction_elo',
                         'rating_as_of_date': latest['date'], 'rating_k_factor': '4.0',
                         **{s: str(ratings[s]) for s in STREAMS}}
            used.append(dict(subject=item['forecast_identity'], provider_identity=latest['identity'],
                             source_event_id=latest['source_event_id'], date=latest['date'],
                             source_sha256=latest['source_sha256'], identity_evidence_sha256=latest['identity_evidence_sha256']))
    return output, dict(schema_version=PREFIX+'runtime-overlay/v1', pins=validated['pins'],
                        producer_revision=V2_PRODUCER_REVISION if q['schema_version'].endswith('/v2') else MERGED_SKI_REVISION,
                        producer_sha256=V2_PRODUCER_SHA256 if q['schema_version'].endswith('/v2') else PRODUCER_SHA256,
                        applied=used, exclusions=exclusions, accepted_history_modified=False,
                        scheduled_activation=False)


def provider_handoff_args(*, root, manifest_sha256, repository, run_id, artifact_name):
    """Bind an explicit downloaded artifact to six CLI paths/pins; no approval.

    This only authenticates a caller-reviewed immutable handoff manifest. The
    existing311 validator remains the sole ledger/qualification arithmetic gate.
    """
    root = Path(root)
    require(type(repository) is str and re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+', repository), 'artifact repository required')
    require(type(run_id) is str and re.fullmatch('[1-9][0-9]*', run_id), 'exact artifact run required')
    require(type(artifact_name) is str and re.fullmatch('[A-Za-z0-9_-]{1,128}', artifact_name), 'exact artifact name required')
    doc = parse(snapshot(root/'provider-handoff.json', manifest_sha256, 16_000))
    closed(doc, ('schema_version', 'artifact', 'files'))
    require(doc['schema_version'] == PREFIX+'input-handoff/v1', 'handoff version differs')
    equal(doc['artifact'], dict(repository=repository, run_id=run_id, name=artifact_name))
    fields = ('capture', 'observations', 'qualification', 'policy', 'ledger', 'report')
    closed(doc['files'], fields)
    args = []; used = set(); pins = {}
    for field in fields:
        desc = doc['files'][field]; closed(desc, ('file', 'sha256'))
        relative = desc['file']
        require(type(relative) is str and len(relative) <= 256 and
                all(re.fullmatch('[A-Za-z0-9_-][A-Za-z0-9_.-]*', part) for part in relative.split('/')),
                'closed relative handoff path required')
        require(relative not in used, 'duplicate handoff path'); used.add(relative)
        path = root / relative
        snapshot(path, desc['sha256'])
        pins[field] = desc['sha256']
        args.extend(('--provider-'+field, str(path), '--provider-'+field+'-sha256', desc['sha256']))
    return args, dict(schema_version=PREFIX+'input-handoff-metadata/v1',
                      status='six_inputs_hash_bound_not_ledger_validated', manifest_sha256=manifest_sha256,
                      artifact=dict(repository=repository, run_id=run_id, name=artifact_name),
                      pins=pins, accepted_history_modified=False, raw_evidence_uploaded=False)
