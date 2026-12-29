"""Observe result-intake publication; never use result rows as a forecast roster.

Identity, accepted raw observations, rating application and model admission are
different facts. A successful updater or eligible canonical input is not proof
that a physical event is complete or that its rows reached the rating history.
"""
from __future__ import annotations

from collections import Counter
from datetime import date
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import subprocess

SCHEMA = 'nordicnumbers.result-intake-observation/v1'
INTAKE = 'nordicnumbers.result-identity-intake/v1'
PUBLICATION = 'nordicnumbers.result-intake-publication/v1'
IDENTITIES = {'known', 'unresolved', 'conflict'}
PENDING = {'identity_pending', 'canonical_metadata_pending',
           'canonical_consumer_namespace_pending', 'coupled_rating_season_pending'}
AL_WORKFLOW = '.github/workflows/alpine-site-data-update.yml'
AL_CONTRACT = '98b6dc95bf3a9bdcda75022ccf7224d402c23f78f550ef5932776a9135e86b96'
# Exact accepted Ski265 producer; its metadata/identity changes retain the five
# reviewed rating-law pins. Preserve the previously admitted producer for saved
# normal receipts rather than invalidating their provenance retroactively.
AL_PRODUCER = 'd614ffe32839efaa33254a505cb44c4dc5d88c536595a0baeb779922461bf12f'
AL_REVIEWED_PRODUCERS = frozenset({
    'ad3d279fa332cc92c17252b3e6efcdc9adf2b6bacad8412d64701d22bfeb37e3',
    AL_PRODUCER,
})
AL_NORMALIZED_PRODUCER = 'c9c7b70855c8b6316163150870f65bf03a949cf939e58eea2a4d30531d9b984d'
AL_OBSERVATION_PROFILE = 'nordicnumbers.alpine-normalized-result-admission/v1'
AL_LOGICAL_SEMANTICS = 'logical_selected_final_input_observations_after_typed_normalization'
AL_ACCOUNTING_FIELDS = ('observation_profile', 'source_appearance_count_semantics',
    'physical_source_occurrence_count', 'auxiliary_phase_occurrence_count',
    'normalized_outcome_counts')
AL_MEMBERS = {'report': 'alpine-results-update/participation/registry-intake/report.json',
              'publication': 'alpine-results-update/registry-publication.json'}
AL_ROOT = 'elo/python/alpine/polars/excel365/'
AL_INTAKE_ROLES = {'queue': 'elo/python/ski/polars/identity_review_queue.json',
                   'raw_ledger': AL_ROOT + 'raw_result_contexts.json'}
AL_HISTORY_ROLES = {AL_ROOT + n for n in ('men_chrono.csv', 'ladies_chrono.csv')}
AL_PARTICIPATION_ROLES = {AL_ROOT + n for n in (
    'alpine_participation_observations.jsonl', 'alpine_participation_transitions.jsonl',
    'alpine_participation_state.json')}
AL_PENDING = {'identity_pending', 'canonical_state_authority_pending',
              'coupled_rating_season_pending', 'rating_season_boundary_pending',
              'unsupported_zero_rating_cohort', 'source_context_conflict'}


class IntakeObservationError(ValueError):
    pass


def require(condition, message):
    if not condition:
        raise IntakeObservationError(message)


def digest(raw):
    return hashlib.sha256(raw).hexdigest()


def pin(value, size=64):
    require(isinstance(value, str) and re.fullmatch('[0-9a-f]{%d}' % size, value),
            'invalid digest/revision')


def count(value):
    require(type(value) is int and value >= 0, 'invalid source count')
    return value


def load(raw, expected_sha256):
    pin(expected_sha256)
    require(type(raw) is bytes and digest(raw) == expected_sha256,
            'independently bound report digest differs')
    result = json.loads(raw)
    require(isinstance(result, dict), 'report object required')
    return result


def committed_product(repository, revision, product):
    """Verify only a named intake product, with no network or history parsing."""
    root = Path(repository).resolve()
    rel = PurePosixPath(product['path'])
    require(not rel.is_absolute() and '..' not in rel.parts and str(rel) != '.',
            'unsafe published product path')
    path = root.joinpath(*rel.parts)
    require(not any(p.is_symlink() for p in [path, *path.parents]
                    if p == root or root in p.parents), 'published product symlink')
    pin(product['git_blob'], 40); pin(product['sha256'])
    count(product['bytes'])
    env = {**os.environ, 'GIT_NO_LAZY_FETCH': '1', 'GIT_ALLOW_PROTOCOL': '',
           'GIT_NO_REPLACE_OBJECTS': '1', 'GIT_TERMINAL_PROMPT': '0'}
    def git(*args):
        r = subprocess.run(['git', '-C', str(root), *args], env=env,
                           text=True, capture_output=True, check=False)
        require(r.returncode == 0, 'accepted Git product unavailable')
        return r.stdout.strip()
    require(git('rev-parse', 'HEAD') == revision, 'active accepted source differs')
    require(git('rev-parse', revision + ':' + str(rel)) == product['git_blob'],
            'published Git blob differs')
    h = hashlib.sha256()
    g = hashlib.sha1(('blob ' + str(product['bytes']) + '\0').encode())
    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW)
    with os.fdopen(fd, 'rb') as handle:
        before = os.fstat(handle.fileno()); size = 0
        while chunk := handle.read(65536):
            h.update(chunk); g.update(chunk); size += len(chunk)
        after = os.fstat(handle.fileno())
    stable = lambda s: (s.st_dev, s.st_ino, s.st_size, s.st_mtime_ns)
    require(stable(before) == stable(after) and size == product['bytes'] and
            h.hexdigest() == product['sha256'] and
            g.hexdigest() == product['git_blob'], 'published product bytes differ')


def source_event(event):
    """A's SJ source tuple stays distinct from the shared accepted-phase key."""
    key = event['event_key']
    values = json.loads(key)
    require(isinstance(values, list) and len(values) == 7 and values[0] == 'JP',
            'uncertified source event namespace')
    _, day, sex, season, race, kind, native = values
    require(date.fromisoformat(day).isoformat() == day and sex in {'M', 'L', 'Mixed'}
            and kind in {'individual', 'team'} and (sex != 'Mixed' or kind == 'team')
            and isinstance(native, str) and re.fullmatch('[A-Za-z0-9_-]+', native),
            'invalid typed source event')
    require((event['date'], event['sex'], event['source_native_id'],
             str(event['season']), str(event['local_race']), event['event_kind']) ==
            (day, sex, native, str(season), str(race), kind),
            'source event key/context conflict')
    return {'source_event_key': key,
            'event_key': f'skijump:{sex}:{day}:source-{native}',
            'event_key_kind': 'source_context', 'sport': 'skijump', 'sex': sex,
            'race_date': day, 'source_native_id': native, 'final_native_id': None,
            'phase_sha256': None, 'parser_sha256': None,
            'source_event_kind': kind, 'entity_kind': event.get('entity_kind'),
            'support': 'unsupported' if sex == 'Mixed' or kind == 'team'
                       or event.get('entity_kind') == 'team'
                       else 'pending',
            'support_reason': 'no certified physical-phase adapter from this result-intake report'}


def alpine_source_event(event):
    """Keep the accepted AL six-tuple and source final ID, without phase admission."""
    key = event['event_key']
    values = json.loads(key)
    require(isinstance(values, list) and len(values) == 6 and values[0] == 'AL'
            and json.dumps(values, separators=(',', ':')) == key,
            'uncertified Alpine source event namespace')
    _, sex, season, day, race, event_id = values
    require(sex in {'M', 'L'} and type(season) is int and season > 0
            and type(race) is int and race > 0
            and isinstance(day, str) and date.fromisoformat(day).isoformat() == day
            and isinstance(event_id, str) and re.fullmatch(r'FIS:AL:[1-9][0-9]*', event_id),
            'invalid typed Alpine source event')
    native = event_id.removeprefix('FIS:AL:')
    require((event['sex'], event['season'], event['date'], event['event_id'],
             event['source_native_event_id']) == (sex, season, day, event_id, native),
            'Alpine source event key/context conflict')
    return dict(source_event_key=key,
        event_key=f'alpine:{sex}:{day}:source-{native}', event_key_kind='source_context',
        sport='alpine', sex=sex, race_date=day, source_native_id=native,
        source_event_kind=None, entity_kind='individual', final_native_id=None,
        phase_sha256=None, parser_sha256=None, support='pending',
        support_reason='no certified physical-phase adapter from this result-intake report')


def alpine_product(repository, revision, product, *, read_bytes=False):
    """Check exact Git identity; only queue/raw products are read, never histories.

    AL pins do not contain a byte count. Obtain that count from the accepted Git
    object metadata before using the existing stable-FD byte verifier for intake
    products. Missing history/participation pins retain explicit absence.
    """
    root = Path(repository).resolve()
    relative = product['path']
    require(relative in set(AL_INTAKE_ROLES.values()) | AL_HISTORY_ROLES |
            AL_PARTICIPATION_ROLES, 'unreviewed Alpine product role')
    pin(revision, 40)
    env = {**os.environ, 'GIT_NO_LAZY_FETCH': '1', 'GIT_ALLOW_PROTOCOL': '',
           'GIT_NO_REPLACE_OBJECTS': '1', 'GIT_TERMINAL_PROMPT': '0'}
    def git(*args):
        result = subprocess.run(['git', '-C', str(root), *args], env=env,
                                text=True, capture_output=True, check=False)
        require(result.returncode == 0, 'accepted Alpine Git product unavailable')
        return result.stdout.strip()
    require(git('rev-parse', 'HEAD') == revision, 'active accepted source differs')
    entry = git('ls-tree', revision, '--', relative)
    if product['git_blob'] is None or product['sha256'] is None:
        require(product['git_blob'] is None and product['sha256'] is None
                and not read_bytes and entry == '', 'absent Alpine product differs')
        return
    pin(product['git_blob'], 40); pin(product['sha256'])
    require(entry == f"100644 blob {product['git_blob']}\t{relative}",
            'published Alpine Git product differs')
    if read_bytes:
        size = int(git('cat-file', '-s', product['git_blob']))
        committed_product(root, revision, dict(product, bytes=size))


def validate_alpine_normalized_actor(actor):
    require(actor.get('observation_profile') == AL_OBSERVATION_PROFILE
            and actor.get('result_phase') == 'selected_final',
            'Alpine normalized actor profile/phase differs')
    resolution = actor.get('outcome_resolution')
    alternatives = count(actor.get('source_alternative_count'))
    require(alternatives >= 1, 'Alpine normalized alternatives missing')
    if resolution == 'unresolved':
        require(alternatives > 1 and actor['result_status'] == 'UNRESOLVED_SOURCE_RESULT'
                and actor['elo_eligible'] is False
                and actor['canonical_application_ready'] is False
                and all(actor.get(k) is None for k in ('canonical_local_id',
                    'canonical_sex', 'canonical_name', 'canonical_nation', 'source_role')),
                'unresolved Alpine outcome cannot carry numerical admission')
    else:
        require(resolution == 'resolved' and alternatives == 1
                and isinstance(actor['result_status'], str) and actor['result_status'] in {'FINISHED', 'DNQ', 'DNF1', 'DNF2',
                    'DNS1', 'DNS2', 'DSQ1', 'DSQ2'}
                and actor['elo_eligible'] == (actor['result_status'] != 'DNS1'),
                'Alpine resolved outcome disposition differs')


def validate_alpine_normalized_accounting(report, actors):
    require(report.get('observation_profile') == AL_OBSERVATION_PROFILE
            and report.get('source_appearance_count_semantics') == AL_LOGICAL_SEMANTICS,
            'Alpine normalized logical count semantics differ')
    expected = dict(resolved_eligible=sum(a['elo_eligible'] for a in actors),
        resolved_nonstarter=sum(a['result_status'] == 'DNS1' for a in actors),
        unresolved=sum(a['outcome_resolution'] == 'unresolved' for a in actors))
    counts = report.get('normalized_outcome_counts')
    require(type(counts) is dict and counts.keys() == expected.keys()
            and all(type(v) is int and v >= 0 for v in counts.values())
            and counts == expected and sum(counts.values()) == count(report['source_appearance_count']),
            'Alpine normalized outcome partition differs')
    require(count(report.get('physical_source_occurrence_count')) >=
            sum(a['source_alternative_count'] for a in actors),
            'Alpine normalized physical count smaller than alternatives')
    count(report.get('auxiliary_phase_occurrence_count'))


def alpine_normalized_ledger(repository, report, actors):
    """Reconcile accounting against the already verified accepted raw product.

    Only selected source contexts named by this receipt are projected. Existing
    unrelated contexts and chronology/state bodies are not interpreted here.
    """
    path = Path(repository).resolve() / AL_INTAKE_ROLES['raw_ledger']
    fd = os.open(path, os.O_RDONLY | os.O_NOFOLLOW)
    with os.fdopen(fd, 'rb') as handle:
        raw = handle.read()
    ledger = load(raw, report['raw_ledger']['sha256'])
    physical = auxiliary = 0
    for event in report['events']:
        members = [a for a in actors if a['event_key'] == event['event_key']]
        contexts = [c for c in ledger['contexts'] if c['event_key'] == event['event_key']
                    and c['source_sha256'] == members[0]['source_sha256']]
        require(len(contexts) == 1, 'Alpine normalized accepted source context differs')
        context = contexts[0]
        rows = context['rows']
        require(len(rows) == len(members), 'Alpine normalized accepted row count differs')
        summary = context['event'].get('source_normalization', {})
        require(summary.get('profile') == AL_OBSERVATION_PROFILE,
                'Alpine normalized accepted event profile differs')
        auxiliary += count(summary.get('other_phase_occurrence_count'))
        for actor, row in zip(members, rows):
            require(all(actor.get(k) == row.get(k) for k in ('observation_profile',
                'outcome_resolution', 'result_phase', 'source_alternative_count',
                'elo_eligible', 'result_status')),
                'Alpine normalized raw/entrant disposition differs')
            require(type(row.get('source_occurrences')) is list,
                    'Alpine normalized source occurrences missing')
            physical += len(row['source_occurrences'])
            if actor['outcome_resolution'] == 'unresolved':
                require(row.get('official_place') is None
                        and type(row.get('result_alternatives')) is list
                        and len(row['result_alternatives']) == actor['source_alternative_count']
                        and row.get('placing_points_eligible') is False,
                        'Alpine unresolved accepted alternatives/numerical null differs')
    require(physical == report['physical_source_occurrence_count']
            and auxiliary == report['auxiliary_phase_occurrence_count'],
            'Alpine normalized accepted physical/auxiliary accounting differs')


def observe_alpine_intake(*, report, report_sha256, expected_cutoff,
                          publication_raw, publication_sha256,
                          ski_repository, accepted_ski_commit):
    """Observe AL's published raw/rating accounting; do not reconstruct its law."""
    require(report.get('schema_version') == INTAKE and report.get('sector') == 'AL'
            and report.get('status') == 'success'
            and report.get('publication_state') == 'candidate_not_published',
            'normal Alpine intake schema/state differs')
    producer = report.get('rating_producer_sha256')
    require(isinstance(producer, str) and producer in AL_REVIEWED_PRODUCERS | {AL_NORMALIZED_PRODUCER},
            'reviewed Alpine rating producer differs')
    # The same reviewed C producer supports its unchanged flag-off legacy
    # report as well as the explicitly versioned opt-in profile. A hash alone
    # cannot select observation semantics.
    normalized = report.get('observation_profile') == AL_OBSERVATION_PROFILE
    require((producer == AL_NORMALIZED_PRODUCER) if normalized
            else not any(k in report for k in AL_ACCOUNTING_FIELDS),
            'Alpine producer/profile binding differs')
    require(date.fromisoformat(expected_cutoff).isoformat() == expected_cutoff
            and report['cutoff'] == expected_cutoff, 'normal update cutoff differs')
    pin(report['accepted_ski_input_commit'], 40)
    n = count(report['source_appearance_count'])
    raw_context = report['raw_result_context']
    require(raw_context['format'] == 'ordered_alpine_observations_json'
            and count(raw_context['row_count']) == n
            and raw_context['state'] == 'normalized_candidate'
            and raw_context['complete_context'] is None
            and report['complete_context'] is None, 'Alpine raw observation format differs')
    proof = report['correspondence_validation']
    require(proof['schema_version'] == 'nordicnumbers.identity-intake-correspondence/v1'
            and proof['status'] == 'passed' and count(proof['source_appearance_count']) == n,
            'Alpine producer correspondence assertion differs')
    for key, expected in [('normalized_input_sha256', raw_context['sha256']),
                          ('queue_sha256', report['queue']['sha256']),
                          ('raw_ledger_sha256', report['raw_ledger']['sha256'])]:
        pin(expected)
        require(proof[key] == expected, 'Alpine producer correspondence input differs')
    actors, events = report['entrants'], report['events']
    require(isinstance(actors, list) and len(actors) == n and
            all(type(a['source_record']) is int for a in actors) and
            [a['source_record'] for a in actors] == list(range(1, n + 1)),
            'all ordered Alpine source appearances must remain present')
    by_key = {e['event_key']: e for e in events}
    grouped = Counter(a['event_key'] for a in actors)
    require(len(by_key) == len(events) and set(grouped) == set(by_key),
            'Alpine source event/entrant inventory differs')
    for a in actors:
        event = by_key[a['event_key']]
        require(a['sector'] == 'AL' and a['provider'] == 'FIS'
                and a['source_sex'] == event['sex']
                and a['source_native_event_id'] == event['source_native_event_id'],
                'typed Alpine source actor differs')
        require(a['identity_state'] in IDENTITIES and a['model_admission'] == 'pending'
                and a['history_state'] in {'unchecked', 'present', 'absent_in_bound_prefix'}
                and a['history_role'] == 'alpine_normal_chronology_strict_prefix'
                and type(a['canonical_application_ready']) is bool
                and type(a['elo_eligible']) is bool, 'Alpine identity/history admission differs')
        if normalized:
            validate_alpine_normalized_actor(a)
        else:
            require(not any(k in a for k in ('observation_profile', 'outcome_resolution',
                    'source_alternative_count', 'result_phase')) and
                    a['result_status'] != 'UNRESOLVED_SOURCE_RESULT' and
                    a['elo_eligible'] == (a['result_status'] != 'DNS1'),
                    'Alpine raw/rating appearance disposition differs')
    require(dict(Counter(a['identity_state'] for a in actors)) == report['identity_counts'],
            'Alpine source identity counts differ')
    if normalized:
        validate_alpine_normalized_accounting(report, actors)
    observations = []
    for event in events:
        facts = alpine_source_event(event)
        members = [a for a in actors if a['event_key'] == event['event_key']]
        require(facts['race_date'] <= expected_cutoff and
                count(event['source_rows']) == grouped[event['event_key']],
                'Alpine source event cutoff/appearance count differs')
        require([a['event_record'] for a in members] == list(range(1, len(members) + 1))
                and all(type(a['event_record']) is int for a in members),
                'Alpine source event appearance order differs')
        held, reason = event['withheld_from_rating'], event['withheld_reason']
        require(type(held) is bool and ((held and reason in (AL_PENDING | ({'result_observation_conflict'} if normalized else set())))
                or (not held and reason is None)), 'Alpine withholding reason differs')
        require(not normalized or not any(a['outcome_resolution'] == 'unresolved' for a in members)
                or (held and reason == 'result_observation_conflict'),
                'unresolved Alpine source result requires whole-event hold')
        require(held or all(a['identity_state'] == 'known' and
                a['canonical_application_ready'] for a in members if a['elo_eligible']),
                'unresolved Alpine rating input cannot claim eligibility')
        observations.append(dict(facts, update_state='pending',
            raw_state='candidate_not_published', raw_count=event['source_rows'],
            withheld_reason=reason, canonical_rating_state=None,
            accepted_history_application='not_run', rated_accepted_rows=None,
            complete_context=None, entrants=[dict(a) for a in members]))
    rating = report['canonical_rating']
    held_keys = {e['event_key'] for e in events if e['withheld_from_rating']}
    require(count(rating['withheld_events']) == len(held_keys)
            and count(rating['eligible_events']) == len(events) - len(held_keys)
            and count(rating['withheld_input_rows']) == sum(
                a['elo_eligible'] for a in actors if a['event_key'] in held_keys)
            and count(rating['eligible_input_rows']) == sum(
                a['elo_eligible'] for a in actors if a['event_key'] not in held_keys)
            and proof['blocked_season_sex_components'] == rating['blocked_season_sex_components'],
            'Alpine canonical input disposition counts differ')
    keys = ('eligible_input_rows', 'withheld_input_rows', 'eligible_events',
            'withheld_events', 'blocked_season_sex_components')
    result = dict(schema_version=SCHEMA, sector='AL', role='result_history_update_observation',
        cutoff=expected_cutoff, state='pending', source_report_sha256=report_sha256,
        reason='source candidate has no accepted publication receipt', appearance_count=n,
        reported_correspondence_validation=dict(proof), events=observations,
        model_input_admission='not_assessed', forecast_roster_admission=False,
        rated_accepted_rows=None, reported_rating_input_disposition={k: rating[k] for k in keys})
    if normalized:
        result.update({k: report[k] for k in AL_ACCOUNTING_FIELDS})
    if publication_raw is None:
        require(publication_sha256 is None, 'publication digest without receipt')
        return result
    final = load(publication_raw, publication_sha256)
    pin(accepted_ski_commit, 40)
    require(final['schema_version'] == PUBLICATION and final['sector'] == 'AL'
            and final['status'] == 'success' and final['publication_state'] == 'published'
            and final['published_ski_commit'] == final['observed_remote_commit'] == accepted_ski_commit
            and final['accepted_ski_input_commit'] == report['accepted_ski_input_commit']
            and final['source_report_sha256'] == report_sha256
            and final['cutoff'] == expected_cutoff, 'accepted Alpine publication binding differs')
    require(final['source_appearance_count'] == n and final['identity_counts'] == report['identity_counts']
            and final['correspondence_validation'] == proof
            and final['raw_result_context'] == dict(raw_context, state='accepted')
            and final['complete_context'] is None, 'published Alpine source inventory differs')
    require(all(final.get(k) == report.get(k) for k in AL_ACCOUNTING_FIELDS)
            and (normalized or not any(k in final for k in AL_ACCOUNTING_FIELDS)),
            'published Alpine observation profile/accounting differs')
    if normalized:
        validate_alpine_normalized_accounting(final, actors)
    pin(final['intake_application_sha256'])
    products = final['accepted_intake_products']
    require(set(products) == set(AL_INTAKE_ROLES), 'published Alpine intake inventory differs')
    for role, path in AL_INTAKE_ROLES.items():
        require(products[role]['path'] == path and
                products[role]['sha256'] == report[role]['sha256'],
                'published Alpine intake role differs')
        alpine_product(ski_repository, accepted_ski_commit, products[role], read_bytes=True)
    if normalized:
        alpine_normalized_ledger(ski_repository, report, actors)
    final_rating = final['canonical_rating']
    for name, paths in [('accepted_history_products', AL_HISTORY_ROLES),
                         ('accepted_participation_products', AL_PARTICIPATION_ROLES)]:
        values = final_rating[name]
        require(isinstance(values, list) and len(values) == len(paths)
                and {p['path'] for p in values} == paths, 'published Alpine product roles differ')
        for product in values:
            alpine_product(ski_repository, accepted_ski_commit, product)
    require(all(final_rating[k] == rating[k] for k in keys),
            'published Alpine rating input disposition changed')
    rated = count(final_rating['rated_accepted_rows'])
    require(rated <= rating['eligible_input_rows'], 'Alpine applied rows exceed eligible input')
    expected_events = [dict(e, raw_state='accepted', accepted_history_application=(
        'withheld' if e['withheld_from_rating'] else 'normal_application_receipted')) for e in events]
    require(final['events'] == expected_events, 'published Alpine event dispositions changed')
    for observed, event in zip(observations, final['events']):
        observed.update(raw_state='accepted', accepted_history_application=event['accepted_history_application'])
    result.update(reason='raw intake accepted; phase/context and per-event history completeness remain unproven',
        publication_sha256=publication_sha256, accepted_ski_commit=accepted_ski_commit,
        rated_accepted_rows=rated, reported_history_products=final_rating['accepted_history_products'],
        reported_participation_products=final_rating['accepted_participation_products'])
    return result


def observe_result_intake(*, report_raw, report_sha256, expected_cutoff,
                          publication_raw=None, publication_sha256=None,
                          ski_repository=None, accepted_ski_commit=None,
                          expected_sector=None):
    report = load(report_raw, report_sha256)
    sector = report.get('sector', 'JP')
    require(sector in {'JP', 'AL'} and
            (expected_sector is None or expected_sector == sector),
            'result intake sector differs from selected producer')
    if sector == 'AL':
        return observe_alpine_intake(report=report, report_sha256=report_sha256,
            expected_cutoff=expected_cutoff, publication_raw=publication_raw,
            publication_sha256=publication_sha256, ski_repository=ski_repository,
            accepted_ski_commit=accepted_ski_commit)
    require(report.get('schema_version') == INTAKE and report.get('status') == 'success'
            and report.get('publication_state') == 'candidate_not_published',
            'normal intake report schema/state differs')
    require(date.fromisoformat(expected_cutoff).isoformat() == expected_cutoff and
            report['cutoff'] == expected_cutoff, 'normal update cutoff differs')
    pin(report['accepted_ski_input_commit'], 40)
    entrants = report['entrants']; events = report['events']
    n = count(report['source_appearance_count'])
    correspondence = report['correspondence_validation']
    require(correspondence.get('schema_version') ==
            'nordicnumbers.identity-intake-correspondence/v1' and
            correspondence.get('status') == 'passed' and
            count(correspondence['source_appearances']) == n and
            count(correspondence['current_occurrences']) == n,
            'producer correspondence assertion differs')
    for key, expected in (
            ('normalized_input_sha256', report['raw_result_context']['sha256']),
            ('queue_sha256', report['queue']['sha256']),
            ('raw_ledger_sha256', report['raw_ledger']['sha256'])):
        pin(expected)
        require(correspondence[key] == expected, 'producer correspondence input differs')
    require(isinstance(entrants, list) and len(entrants) == n and
            [a['source_record'] for a in entrants] == list(range(1, n + 1)) and
            all(type(a['source_record']) is int for a in entrants),
            'all ordered source appearances must remain present')
    by_key = {e['event_key']: e for e in events}
    require(len(by_key) == len(events), 'duplicate source event')
    grouped = Counter(a['event_key'] for a in entrants)
    require(set(grouped) == set(by_key), 'source event/entrant inventory differs')
    for actor in entrants:
        require(actor['identity_state'] in IDENTITIES and
                actor['history_state'] == 'unchecked' and actor['model_admission'] == 'pending',
                'intake identity must not claim history/model admission')
        require(actor['event_key'] in by_key and actor['sector'] == 'JP'
                and actor['provider'] == 'FIS', 'typed source actor differs')
        require(actor['source_sex'] == by_key[actor['event_key']]['sex'],
                'entrant/source event sex differs')
    require(dict(Counter(a['identity_state'] for a in entrants)) == report['identity_counts'],
            'source identity counts differ')
    observations = []
    for event in events:
        facts = source_event(event)
        members = [a for a in entrants if a['event_key'] == event['event_key']]
        require(facts['race_date'] <= expected_cutoff and
                count(event['raw_count']) == grouped[event['event_key']],
                'source event cutoff/appearance count differs')
        require(count(event['canonical_known_count']) == sum(a['identity_state'] == 'known' for a in members)
                and count(event['canonical_application_pending_count']) ==
                sum(a['canonical_application_ready'] is False for a in members)
                and all(type(a['canonical_application_ready']) is bool for a in members),
                'source event identity/application counts differ')
        require(event['source_context_conflict'] is False, 'source context conflict')
        reason = event['withheld_reason']
        require(type(event['withheld_from_rating']) is bool and
                ((event['withheld_from_rating'] and reason in PENDING) or
                 (not event['withheld_from_rating'] and reason is None)),
                'source withholding reason differs')
        require(event['withheld_from_rating'] or
                all(a['identity_state'] == 'known' and a['canonical_application_ready'] for a in members),
                'unresolved source context cannot claim rating eligibility')
        observations.append({**facts, 'update_state': 'pending',
            'raw_state': 'candidate_not_published', 'raw_count': event['raw_count'],
            'withheld_reason': reason, 'canonical_rating_state': event['canonical_rating_state'],
            'accepted_history_application': 'not_run', 'rated_accepted_rows': None,
            'complete_context': None,
            'entrants': [dict(a) for a in members]})
    rating = report['canonical_rating']
    withheld = [e for e in events if e['withheld_from_rating']]
    require(count(rating['withheld_events']) == len(withheld) and
            count(rating['eligible_events']) == len(events) - len(withheld) and
            count(rating['withheld_input_rows']) == sum(e['raw_count'] for e in withheld) and
            count(rating['eligible_input_rows']) == n - rating['withheld_input_rows'],
            'canonical input disposition counts differ')
    result = {'schema_version': SCHEMA, 'role': 'result_history_update_observation',
              'cutoff': expected_cutoff, 'state': 'pending',
              'reason': 'source candidate has no accepted publication receipt',
              'source_report_sha256': report_sha256, 'appearance_count': n,
              'reported_correspondence_validation': dict(correspondence),
              'events': observations, 'model_input_admission': 'not_assessed',
              'forecast_roster_admission': False, 'rated_accepted_rows': None,
              'reported_rating_input_disposition': {
                  key: rating[key] for key in ('eligible_input_rows', 'withheld_input_rows',
                      'eligible_events', 'withheld_events', 'blocked_season_sex_components')}}
    if publication_raw is None:
        require(publication_sha256 is None, 'publication digest without receipt')
        return result
    final = load(publication_raw, publication_sha256)
    pin(accepted_ski_commit, 40)
    require(final.get('schema_version') == PUBLICATION and final.get('status') == 'success'
            and final.get('publication_state') == 'published' and
            final['published_ski_commit'] == final['observed_remote_commit'] == accepted_ski_commit
            and final['accepted_ski_input_commit'] == report['accepted_ski_input_commit']
            and final['source_report_sha256'] == report_sha256 and final['cutoff'] == expected_cutoff,
            'accepted normal publication binding differs')
    require(final['source_appearance_count'] == n and final['identity_counts'] == report['identity_counts'],
            'published source inventory differs')
    require(final['correspondence_validation'] == correspondence,
            'published producer correspondence assertion changed')
    require(final['raw_result_context'] == dict(report['raw_result_context'], state='accepted')
            and final.get('complete_context') is None,
            'publication cannot invent complete result context')
    require(set(final['accepted_intake_products']) == {'queue', 'raw_ledger'},
            'published intake product inventory differs')
    require(len({p['path'] for p in final['accepted_intake_products'].values()}) == 2,
            'published intake roles share a product path')
    for role, product in final['accepted_intake_products'].items():
        require(product['sha256'] == report[role]['sha256'],
                'published intake product differs from source projection')
        committed_product(ski_repository, accepted_ski_commit, product)
    expected_events = [dict(e, raw_state='accepted',
        accepted_history_application='withheld' if e['withheld_from_rating']
        else 'normal_application_receipted') for e in events]
    require(final['events'] == expected_events, 'published event dispositions changed')
    rated = count(final['canonical_rating']['rated_accepted_rows'])
    application = final['canonical_rating']['application']
    if application is None:
        require(rated == 0, 'applied rows lack normal rating application receipt')
    else:
        pin(application['sha256'])
        require(count(application['inserted_member_rows']) == rated,
                'normal rating application count differs')
    for key in ('eligible_input_rows', 'withheld_input_rows', 'eligible_events',
                'withheld_events', 'blocked_season_sex_components'):
        require(final['canonical_rating'][key] == report['canonical_rating'][key],
                'published rating input disposition changed')
    for observed, published in zip(observations, final['events']):
        observed['raw_state'] = 'accepted'
        observed['accepted_history_application'] = published['accepted_history_application']
        # Global applied-row count cannot certify a particular physical event.
        observed['update_state'] = 'pending'
    result.update(reason='raw intake accepted; phase/context and per-event history completeness remain unproven',
                  publication_sha256=publication_sha256,
                  accepted_ski_commit=accepted_ski_commit, rated_accepted_rows=rated,
                  reported_history_products=final['canonical_rating']['accepted_history_products'])
    return result


def runtime_observations(runtime_root, metadata, ski_repository):
    """Consume explicitly transported normal receipts, without acquisition.

    The ordinary caller supplies receipt digests in its pinned run_metadata.
    Absent receipts stay absent; no search, inferred latest run, or sidecar seal.
    Results remain history-update observations, never a prematch entrant field.
    """
    bindings = metadata.get('result_intakes', [])
    require(isinstance(bindings, list), 'result intake handoff inventory differs')
    root = Path(runtime_root).resolve()
    observations, paths = [], []
    seen = set()
    for binding in bindings:
        require(binding['schema_version'] == 'nordicnumbers.result-intake-handoff/v1',
                'result intake handoff schema differs')
        def input_file(ref):
            rel = PurePosixPath(ref['file'])
            require(not rel.is_absolute() and '..' not in rel.parts and str(rel) != '.',
                    'unsafe transported receipt path')
            path = root.joinpath(*rel.parts)
            require(not any(p.is_symlink() for p in [path, *path.parents]
                            if p == root or root in p.parents), 'receipt symlink')
            paths.append(path)
            return path.read_bytes()
        report = binding['report']
        require(report['sha256'] not in seen, 'duplicate result intake handoff')
        seen.add(report['sha256'])
        publication = binding.get('publication')
        raw = input_file(report)
        final_raw = input_file(publication) if publication is not None else None
        observed = observe_result_intake(report_raw=raw, report_sha256=report['sha256'],
            expected_cutoff=binding['cutoff'], publication_raw=final_raw,
            publication_sha256=publication['sha256'] if publication is not None else None,
            ski_repository=ski_repository,
            accepted_ski_commit=binding.get('accepted_ski_commit'),
            expected_sector=binding.get('sector'))
        if observed.get('sector') == 'AL':
            require(binding.get('sector') == 'AL', 'explicit Alpine handoff sector required')
        if binding.get('transport_receipt') is not None:
            ref = binding['transport_receipt']
            receipt = load(input_file(ref), ref['sha256'])
            require(receipt.get('schema_version') == 'nordicnumbers.result-intake-artifact-transport/v1'
                    and receipt.get('state') == 'bound' and publication is not None and
                    receipt['source_report_sha256'] == report['sha256'] and
                    receipt['publication_sha256'] == publication['sha256'] and
                    receipt['accepted_ski_commit'] == binding['accepted_ski_commit'] and
                    receipt['selection']['cutoff'] == binding['cutoff'],
                    'artifact transport receipt differs from normal handoff')
            require(set(receipt['evidence_files']) == {'run', 'artifact', 'selection'},
                    'artifact provenance inventory differs')
            provenance = {}
            for role, expected in [('run', receipt['run_metadata_sha256']),
                                   ('artifact', receipt['artifact_metadata_sha256']),
                                   ('selection', receipt['selection_sha256'])]:
                proof = receipt['evidence_files'][role]
                require(proof['sha256'] == expected, 'artifact provenance digest differs')
                provenance[role] = load(input_file(proof), expected)
            if observed.get('sector') == 'AL':
                selected = receipt['selection']
                run, artifact = provenance['run'], provenance['artifact']
                require(provenance['selection'] == selected
                        and selected['workflow_path'] == AL_WORKFLOW
                        and selected['producer_contract_sha256'] == AL_CONTRACT
                        and selected['artifact_name'] ==
                        f"alpine-daily-pipeline-{selected['cutoff']}-{selected['run_id']}"
                        and run['path'] == AL_WORKFLOW
                        and str(run['id']) == selected['run_id']
                        and run['repository']['full_name'] == selected['repository']
                        and run['head_repository']['full_name'] == selected['repository']
                        and run['head_sha'] == selected['head_sha']
                        and run['event'] == 'workflow_dispatch' and run['status'] == 'completed'
                        and run['conclusion'] == 'success'
                        and str(artifact['id']) == selected['artifact_id']
                        and artifact['name'] == selected['artifact_name']
                        and artifact['expired'] is False
                        and str(artifact['workflow_run']['id']) == selected['run_id']
                        and artifact['workflow_run']['head_sha'] == selected['head_sha'],
                        'Alpine artifact provenance differs from admitted profile')
            observed['reported_artifact_transport'] = receipt
        if final_raw is not None:
            final = json.loads(final_raw)
            paths.extend(Path(ski_repository).resolve() / p['path']
                         for p in final['accepted_intake_products'].values())
        observations.append(observed)
    return observations, paths
