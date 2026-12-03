"""Pure, opt-in validation of one reviewed field's identity INPUT, never an importer.

All arguments are already-acquired immutable byte snapshots. This module performs
no I/O, path resolution, network access, state lookup, preparation or registration.
No production caller uses it. Source adoption is not a runtime import permit.
"""
from __future__ import annotations

from collections import Counter
from dataclasses import dataclass
from datetime import date
import hashlib
import json
import math
import re
from types import MappingProxyType
from typing import Mapping

_ROOT_SHA = 'df7dc8cc329e13e1903dc56f9c78f6fa3218039d173bf56e00ef29506d7a6418'
_INPUT_SHA = 'fc4eb9a496bb1fc35516f88ce2ee9b1cc62f4dccff66616a98067a6fd9daf578'
_SCHEMA_SHA = 'd7d70783d3703aefe5fabfbb6ae84224430351290024b59a25ba25f910e2672b'
_ROSTER_SHA = '49af6ed31efd8fcfd62a175d9f701281862752096f0b69d4ba3818f3ea10a014'
_EXPECTED_COUNTS = (59, 7, 52)
_EVENT = {'source_namespace': 'FIS:AL', 'source_event_id': '131702',
          'source_stage': 'startlist', 'sex': 'M', 'event_date': '2026-12-03',
          'discipline': 'Downhill'}
_FAMILIES = ('E-ALPINE-DEC3-FIELD-IDENTITY-01', 'E-ALPINE-BORMIO-TWO-ID-BRIDGE-01',
             'E-ALPINE-BORMIO-REMAINING42-01', 'E-ALPINE-TWO-TARGET-OFFICIAL-01',
             'E-ALPINE-BOSCA-ONE-EVENT-01', 'E-ALPINE-MANSER-ONE-RESULT-01')
_PERMISSIONS = ('identity_import', 'state', 'prior', 'history_continuity',
                'feature_preparation', 'history_gate_execution', 'forecast',
                'publication_or_activation')
_MAX_SNAPSHOT = 4 * 1024 * 1024
_MAX_TOTAL = 16 * 1024 * 1024


class IdentityInputError(ValueError):
    """The entire input is rejected; no partial field or fallback is returned."""


def _require(condition, message):
    if not condition:
        raise IdentityInputError(message)


def _hash(raw):
    return hashlib.sha256(raw).hexdigest()


def _canonical(obj):
    return json.dumps(obj, sort_keys=True, separators=(',', ':'),
                      ensure_ascii=False, allow_nan=False).encode('utf-8')


def _json(raw):
    def pairs(items):
        result = {}
        for key, value in items:
            _require(key not in result, 'duplicate JSON key')
            result[key] = value
        return result
    try:
        return json.loads(raw.decode('utf-8', errors='strict'), object_pairs_hook=pairs,
                          parse_constant=lambda _: (_ for _ in ()).throw(
                              IdentityInputError('nonfinite JSON number')))
    except (UnicodeError, ValueError, RecursionError) as exc:
        raise IdentityInputError('invalid strict UTF-8 JSON snapshot') from exc


def _snapshot(raw, expected):
    _require(type(raw) is bytes and len(raw) <= _MAX_SNAPSHOT,
             'immutable bytes snapshot required within cap')
    _require(type(expected) is str and re.fullmatch('[0-9a-f]{64}', expected),
             'invalid external digest')
    _require(_hash(raw) == expected, 'snapshot digest mismatch')
    return raw


def _same(actual, expected):
    return type(actual) is type(expected) and actual == expected


def _shape(value, schema):
    """Closed subset used by the exact pinned schema; never loads $ref/URLs."""
    _require(type(schema) is dict and set(schema) <= {
        '$id', '$schema', 'title', 'type', 'const', 'enum', 'anyOf', 'properties',
        'required', 'additionalProperties', 'items', 'minItems', 'maxItems',
        'minLength', 'pattern', 'minimum', 'maximum'}, 'unsupported schema keyword')
    if 'anyOf' in schema:
        for variant in schema['anyOf']:
            try:
                _shape(value, variant)
                return
            except IdentityInputError:
                pass
        raise IdentityInputError('no permitted schema variant')
    if 'const' in schema:
        _require(_same(value, schema['const']), 'schema constant mismatch')
    if 'enum' in schema:
        _require(any(_same(value, item) for item in schema['enum']), 'schema enum mismatch')
    kind = schema.get('type')
    types = {'null': lambda: value is None, 'boolean': lambda: type(value) is bool,
             'integer': lambda: type(value) is int,
             'number': lambda: type(value) in (int, float) and math.isfinite(value),
             'string': lambda: type(value) is str, 'array': lambda: type(value) is list,
             'object': lambda: type(value) is dict}
    _require(kind in types and types[kind](), 'wrong schema type')
    if kind == 'object':
        props = schema['properties']
        _require(set(schema['required']) <= set(value), 'missing schema field')
        _require(schema['additionalProperties'] is False and set(value) <= set(props),
                 'unknown schema field')
        for key, item in value.items():
            _shape(item, props[key])
    elif kind == 'array':
        _require(schema.get('minItems', 0) <= len(value) <= schema.get('maxItems', 10000),
                 'array cardinality mismatch')
        for item in value:
            _shape(item, schema['items'])
    elif kind == 'string':
        _require(len(value) >= schema.get('minLength', 0), 'short string')
        _require('pattern' not in schema or re.fullmatch(schema['pattern'], value),
                 'string pattern mismatch')
    elif kind in ('integer', 'number'):
        _require(schema.get('minimum', -math.inf) <= value <= schema.get('maximum', math.inf),
                 'number outside schema bounds')


def _native(row):
    if 'native_key' in row:
        n = row['native_key']
        _require(type(n) is list and len(n) == 4 and n[0] == 'FIS:AL', 'bad decision native key')
        return tuple(n[1:])
    return row['sex'], row['fis_competitor_id'], row['fis_code']


def _cid(row):
    return row.get('canonical_recommendation', row.get('canonical_ID_recommended'))


def _positive_string(value):
    _require(type(value) is str and re.fullmatch('[1-9][0-9]*', value),
             'noncanonical ID string; no coercion or allocation')


def _resolve(ref, snapshots):
    _require(ref['path'] in snapshots, 'undeclared provenance role')
    raw = _snapshot(snapshots[ref['path']], ref['sha256'])
    loc = ref['locator']
    if loc.startswith('/jsonl/'):
        index = loc[len('/jsonl/'):]
        _positive_string(index)
        lines = raw.splitlines(keepends=True)
        _require(int(index) <= len(lines), 'JSONL locator out of range')
        line = lines[int(index) - 1]
        _require(ref['raw_record_sha256'] == _hash(line), 'raw JSONL row digest mismatch')
        obj = _json(line)
    else:
        _require(loc == '' or loc.startswith('/'), 'invalid JSON pointer')
        _require(ref['raw_record_sha256'] is None, 'raw line digest on non-JSONL role')
        obj = _json(raw)
        for token in loc.split('/')[1:]:
            token = token.replace('~1', '/').replace('~0', '~')
            if type(obj) is list:
                _require(re.fullmatch('0|[1-9][0-9]*', token), 'invalid array pointer')
                obj = obj[int(token)]
            else:
                obj = obj[token]
    _require(_hash(_canonical(obj)) == ref['object_sha256'], 'provenance object digest mismatch')
    return obj


def _freeze(value):
    if type(value) is dict:
        return MappingProxyType({k: _freeze(v) for k, v in value.items()})
    if type(value) is list:
        return tuple(_freeze(v) for v in value)
    return value


@dataclass(frozen=True)
class IdentityMappingData:
    """Validated SOURCE INPUT only. Not an activated registry or runtime permit."""
    phase: str
    event: Mapping
    cutoff: str
    rows: tuple
    native_to_canonical: Mapping
    source_input_validated: bool
    actual_mapping_imported: bool
    root_import_authority: None
    execution_permissions: Mapping
    source_implementation_adoption_sha256: str


def validate_identity_input(*, root_record: bytes, identity_input: bytes,
                            input_manifest: bytes, schema: bytes, roster: bytes,
                            personal_review: bytes, provenance: Mapping[str, bytes],
                            phase: str, cutoff: str,
                            execution_permissions: Mapping[str, bool]) -> IdentityMappingData:
    """Validate complete snapshots against fixed production pins, returning DATA only.

    No configurable trust pins, path callbacks, file readers or execution methods.
    Every provenance key is a label for supplied bytes, never a path to open.
    A caller must explicitly request this source-only phase with all permissions
    false. No runtime importer/producer/acquisition integration is supplied.
    """
    try:
        return _validate(root_record, identity_input, input_manifest, schema, roster,
                         personal_review, provenance, phase, cutoff, execution_permissions)
    except IdentityInputError:
        raise
    except (KeyError, IndexError, TypeError, ValueError, RecursionError) as exc:
        raise IdentityInputError('incomplete or contradictory identity input') from exc


def _validate(root_raw, input_raw, manifest_raw, schema_raw, roster_raw, review_raw,
              supplied, phase, cutoff, permissions):
    _require(phase == 'source_input_validation_only', 'runtime import/activation phase forbidden')
    _require(type(cutoff) is str and cutoff == _EVENT['event_date']
             and date.fromisoformat(cutoff).isoformat() == cutoff, 'wrong field cutoff')
    _require(type(permissions) is dict and set(permissions) == set(_PERMISSIONS)
             and all(value is False for value in permissions.values()), 'execution permissions forbidden')
    _require(type(supplied) is dict and all(type(k) is str and type(v) is bytes
                                          for k, v in supplied.items()), 'closed snapshot map required')
    snapshots = dict(supplied)  # capture caller's role mapping once; values are immutable bytes
    all_bytes = (root_raw, input_raw, manifest_raw, schema_raw, roster_raw, review_raw,
                 *snapshots.values())
    _require(all(type(b) is bytes and len(b) <= _MAX_SNAPSHOT for b in all_bytes)
             and sum(map(len, all_bytes)) <= _MAX_TOTAL, 'snapshot byte budget exceeded')
    root = _json(_snapshot(root_raw, _ROOT_SHA))
    _require(root['issuer'] == 'root' and root['schema_id'] ==
             'nordicnumbers.scoped-field-identity-implementation-adoption/v1'
             and root['status'] == 'EXACT_IDENTITY_INPUT_ADOPTED_FOR_REVIEWED_SOURCE_IMPLEMENTATION_ONLY',
             'not source implementation adoption')
    for flag in ('actual_identity_import_authorized',
                 'candidate_or_history_or_state_or_prior_change_authorized',
                 'catalog_or_alias_or_DOB_or_survivor_change_authorized',
                 'model_or_prepare_or_acquisition_or_forecast_execution_authorized',
                 'publication_or_activation_authorized'):
        _require(root[flag] is False, 'root record confers out-of-scope permission')
    _require(root['runtime_8ca_and_selected_v4_eea_unchanged'] is True, 'protected runtime changed')
    count, carried_count, support_count = _EXPECTED_COUNTS
    scope = root['field_scope']
    _require(scope == {'canonical_ID_representation': 'opaque string',
                      'carried_metadata_entries': carried_count, 'discipline': 'Downhill',
                      'entries': count, 'logical_date': cutoff, 'namespace': 'legacy_alpine_canonical_id',
                      'official_roster_sha256': _ROSTER_SHA, 'personal_physical_support_entries': support_count,
                      'sex': 'M', 'source_event_id': _EVENT['source_event_id']}, 'root scope mismatch')
    _require(root['input']['sha256'] == _INPUT_SHA and root['schema']['sha256'] == _SCHEMA_SHA,
             'root/input/schema binding mismatch')
    _snapshot(review_raw, root['personal_review']['sha256'])
    manifest = _json(_snapshot(manifest_raw, root['input_manifest']['sha256']))
    _require(manifest['identity-input.json'] == _INPUT_SHA
             and manifest['identity-input.schema.json'] == _SCHEMA_SHA
             and manifest['original-roster.json'] == _ROSTER_SHA, 'input manifest subject mismatch')
    data = _json(_snapshot(input_raw, _INPUT_SHA))
    _shape(data, _json(_snapshot(schema_raw, _SCHEMA_SHA)))
    original = _json(_snapshot(roster_raw, _ROSTER_SHA))
    _require(data['event'] == _EVENT and data['roster_source']['sha256'] == _ROSTER_SHA
             and data['roster_source']['entries'] == count, 'wrong official field')
    _require(set(snapshots) == set(data['source_pins']), 'missing or extra provenance role')
    for name, digest in data['source_pins'].items():
        _snapshot(snapshots[name], digest)
    _require(snapshots[data['roster_source']['path']] == roster_raw, 'roster source snapshot differs')
    support, carried = {}, {}
    for family in _FAMILIES:
        name = f'reviews/{family}/decisions.json'
        document = _json(snapshots[name])
        for decision in document.get('decisions', [document]):
            status = decision.get('decision', decision.get('status'))
            if status not in ('carry_original7_metadata_scope_only',
                              'SUPPORT_SCOPED_PHYSICAL_IDENTITY', 'support_scoped_physical_identity'):
                continue
            key = _native(decision)
            target = carried if status == 'carry_original7_metadata_scope_only' else support
            _require(key not in target, 'duplicate active personal decision')
            target[key] = (_cid(decision), family)
    _require(len(support) == support_count and len(carried) == carried_count
             and not set(support) & set(carried), 'active support coverage mismatch')
    _require(len(data['entries']) == len(original['entries']) == count, 'incomplete field')
    seen_native, seen_canonical, registry, output, groups = set(), set(), {}, [], Counter()
    for order, (entry, raw_entry) in enumerate(zip(data['entries'], original['entries']), 1):
        key = _native(entry['native'])
        for value in (*key[1:], entry['canonical_athlete_id']):
            _positive_string(value)
        _require(key[0] == 'M' and entry['native']['source_namespace'] == 'FIS:AL', 'native namespace/sex')
        _require(type(entry['official_order']) is int and entry['official_order'] ==
                 raw_entry['official_order'] == order and entry['bib'] == raw_entry['bib'], 'order or bib changed')
        _require(key == _native(raw_entry) and entry['original_roster_entry_sha256'] ==
                 _hash(_canonical(raw_entry)), 'original roster entry changed')
        _require(entry['canonical_namespace'] == 'legacy_alpine_canonical_id', 'canonical namespace mismatch')
        _require(key not in seen_native and entry['canonical_athlete_id'] not in seen_canonical,
                 'native/canonical collision')
        seen_native.add(key)
        seen_canonical.add(entry['canonical_athlete_id'])
        _require((entry['source_name_literal'], entry['source_nation_literal'],
                  entry['source_birth_year_literal']) ==
                 (raw_entry['official_name'], raw_entry['nation'], raw_entry['raw_year']),
                 'name/nation/year mutation; aliases forbidden')
        _require(entry['source_birth_precision'] == 'year_only_as_recorded_no_day_month_inference',
                 'DOB precision changed')
        authority = entry['authority']
        decision = _resolve(authority['decision'], snapshots)
        _require(_native(decision) == key and _cid(decision) == entry['canonical_athlete_id'],
                 'decision identity mismatch')
        _require(authority['decision']['decision_status'] == decision.get('decision', decision.get('status')),
                 'stale or contradictory decision status')
        _require(authority['review']['path'].replace('/report.md', '/decisions.json') ==
                 authority['decision']['path'], 'report/decision family mismatch')
        for ref in (authority['review'], *authority['supplemental_reviews']):
            _require(ref['path'] in snapshots, 'unknown review role')
            _snapshot(snapshots[ref['path']], ref['sha256'])
        evidence = [_resolve(ref, snapshots) for ref in authority['metadata_evidence']]
        if key in carried:
            _require(authority['kind'] == 'carried_v4_metadata' and
                     authority['decision']['decision_status'] == 'carry_original7_metadata_scope_only'
                     and carried[key][0] == entry['canonical_athlete_id'], 'invalid carried metadata')
            v4 = authority['carried_v4_row']
            _require(type(v4) is dict and _native(v4) == key and
                     v4['canonical_athlete_id'] == entry['canonical_athlete_id'] and v4 in evidence,
                     'carried row lacks exact reviewed JSONL evidence')
            _require(any(ref['locator'].startswith('/jsonl/') for ref in authority['metadata_evidence']),
                     'carried raw JSONL binding missing')
        else:
            _require(key in support and authority['kind'] == 'personal_E_physical_support'
                     and authority['carried_v4_row'] is None
                     and support[key] == (entry['canonical_athlete_id'],
                                          authority['review']['path'].split('/')[1])
                     and authority['decision']['decision_status'] in
                     ('SUPPORT_SCOPED_PHYSICAL_IDENTITY', 'support_scoped_physical_identity'),
                     'not latest active physical support')
        groups[authority['kind']] += 1
        _require(entry['mapping_adopted'] is False and all(entry[name] is None for name in
                 ('root_import_authority', 'actual_primary_membership', 'state', 'features', 'prior',
                  'history_continuity')), 'input claims readiness or runtime authority')
        q = entry['qualifications']
        _require(q['ordinary_ties_not_broken'] is True and q['historical_scope_not_backdated_state_authority'] is True
                 and q['Olympic_alias_survivor_selected'] is False and q['DOB_or_nation_rewritten'] is False,
                 'qualification removed')
        if key[1] in ('176974', '220696'):
            _require(q['participation_or_history_limit'] ==
                     'Qualified shared participation; stored Place is NOT an official classified-place proof.',
                     'participation upgraded to place proof')
        if key[1] == '120313':
            _require(entry['canonical_athlete_id'] == '1990', 'stale 2429 identity forbidden')
        if key[1] in ('156153', '212377', '126982'):
            _require(any('TIE-FIX' in ref['path'] for ref in authority['supplemental_reviews']), 'tie addendum missing')
        if key[1] == '261730':
            _require(entry['canonical_athlete_id'] == '7123' and
                     entry['canonical_catalog_authority'] == 'accepted_archive_all_men_scrape' and
                     q['historical_source_event_ids'] == ['127528'], 'archive7123 authority conflated')
        registry[('FIS:AL', *key)] = entry['canonical_athlete_id']
        output.append(_freeze(entry))
    _require(groups == {'carried_v4_metadata': carried_count, 'personal_E_physical_support': support_count},
             'field authority cardinality mismatch')
    return IdentityMappingData('source_input_validated_not_imported', _freeze(data['event']), cutoff,
                               tuple(output), MappingProxyType(registry), True, False, None,
                               MappingProxyType(dict.fromkeys(_PERMISSIONS, False)), _ROOT_SHA)
