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


def observe_result_intake(*, report_raw, report_sha256, expected_cutoff,
                          publication_raw=None, publication_sha256=None,
                          ski_repository=None, accepted_ski_commit=None):
    report = load(report_raw, report_sha256)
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
            accepted_ski_commit=binding.get('accepted_ski_commit'))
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
            for role, expected in [('run', receipt['run_metadata_sha256']),
                                   ('artifact', receipt['artifact_metadata_sha256']),
                                   ('selection', receipt['selection_sha256'])]:
                proof = receipt['evidence_files'][role]
                require(proof['sha256'] == expected, 'artifact provenance digest differs')
                load(input_file(proof), expected)
            observed['reported_artifact_transport'] = receipt
        if final_raw is not None:
            final = json.loads(final_raw)
            paths.extend(Path(ski_repository).resolve() / p['path']
                         for p in final['accepted_intake_products'].values())
        observations.append(observed)
    return observations, paths
