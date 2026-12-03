"""Tiny fictional complete-field inputs; production trust is patched only in tests."""
import copy
import dataclasses
import hashlib
import importlib.util
import json
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

FILE = Path(__file__).resolve().parents[1] / 'pipelines/alpine_field_identity_input.py'
SPEC = importlib.util.spec_from_file_location('field_input_under_test', FILE)
m = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = m
SPEC.loader.exec_module(m)
H = lambda b: hashlib.sha256(b).hexdigest()
B = lambda x: json.dumps(x, sort_keys=True, separators=(',', ':'), ensure_ascii=False).encode()


def shape(values):
    """Same closed schema subset, fictional subjects only; no executable schema refs."""
    by_type = {}
    for v in values:
        by_type.setdefault(type(v), []).append(v)
    if len(by_type) > 1:
        return {'anyOf': [shape(group) for group in by_type.values()]}
    t = type(values[0])
    if t is dict:
        names = set(values[0])
        assert all(set(v) == names for v in values)
        return {'type': 'object', 'required': sorted(names), 'additionalProperties': False,
                'properties': {k: shape([v[k] for v in values]) for k in names}}
    if t is list:
        items = [item for v in values for item in v]
        return {'type': 'array', 'items': shape(items) if items else {'type': 'string'}}
    return {'type': {str: 'string', int: 'integer', bool: 'boolean', type(None): 'null'}[t]}


class Fixture:
    def __init__(self):
        self.provenance = {}
        self.reviews = {}
        for family in m._FAMILIES:
            self.reviews[family] = {'decisions': []}
            self.provenance[f'reviews/{family}/report.md'] = b'Fictional personal review, not execution.\n'
        self.roster = {'schema_id': 'fictional-roster/v1', 'entries': [],
                       'field_intersections_or_fallbacks': False, 'no_identity_adoption': True}
        entries = []
        for i, (profile, canonical) in enumerate([('900001', '11'), ('120313', '1990'), ('261730', '7123')], 1):
            family = m._FAMILIES[0] if i == 1 else m._FAMILIES[-1]
            native = {'source_namespace': 'FIS:AL', 'sex': 'M',
                      'fis_competitor_id': profile, 'fis_code': str(700000 + i)}
            r = dict(native, official_order=i, bib=str(i), official_name=f'FICTIONAL {i}',
                     nation='ZZZ', raw_year='2000')
            self.roster['entries'].append(r)
            status = 'carry_original7_metadata_scope_only' if i == 1 else 'SUPPORT_SCOPED_PHYSICAL_IDENTITY'
            decision = dict(native, canonical_recommendation=canonical, decision=status)
            decisions = self.reviews[family]['decisions']
            index = len(decisions)
            decisions.append(decision)
            review = {'path': f'reviews/{family}/report.md',
                      'sha256': H(self.provenance[f'reviews/{family}/report.md']), 'reason': 'fictional'}
            e = {'official_order': i, 'bib': str(i), 'native': native,
                 'canonical_athlete_id': canonical, 'canonical_namespace': 'legacy_alpine_canonical_id',
                 'canonical_catalog_authority': 'accepted_archive_all_men_scrape' if i == 3 else 'fictional_reviewed_metadata',
                 'original_roster_entry_sha256': H(B(r)), 'source_name_literal': r['official_name'],
                 'source_nation_literal': r['nation'], 'source_birth_year_literal': r['raw_year'],
                 'source_birth_precision': 'year_only_as_recorded_no_day_month_inference',
                 'authority': {'kind': 'carried_v4_metadata' if i == 1 else 'personal_E_physical_support',
                    'review': review, 'decision': {'path': f'reviews/{family}/decisions.json',
                       'sha256': '', 'locator': f'/decisions/{index}', 'object_sha256': H(B(decision)),
                       'raw_record_sha256': None, 'decision_status': status},
                    'supplemental_reviews': [dict(review)], 'metadata_evidence': [], 'carried_v4_row': None},
                 'qualifications': {'DOB_or_nation_rewritten': False, 'Olympic_alias_survivor_selected': False,
                    'canonical_name_literals_in_referenced_evidence': [],
                    'historical_scope_not_backdated_state_authority': True,
                    'historical_source_event_ids': ['127528'] if i == 3 else [],
                    'name_rule': 'No global alias', 'ordinary_ties_not_broken': True,
                    'participation_or_history_limit': 'No performance or continuity authority',
                    'venue_scope': 'No global venue alias'},
                 'mapping_adopted': False, 'root_import_authority': None, 'actual_primary_membership': None,
                 'state': None, 'features': None, 'prior': None, 'history_continuity': None}
            if i == 1:
                v4 = dict(native, canonical_athlete_id=canonical, authority='fictional_carried')
                raw = B(v4) + b'\n'
                self.provenance['candidate/fictional-identity-map.jsonl'] = raw
                e['authority']['carried_v4_row'] = v4
                e['authority']['metadata_evidence'] = [{'path': 'candidate/fictional-identity-map.jsonl',
                    'sha256': H(raw), 'locator': '/jsonl/1', 'object_sha256': H(B(v4)),
                    'raw_record_sha256': H(raw)}]
            entries.append(e)
        self.provenance['fixture/roster.json'] = B(self.roster)
        for family, doc in self.reviews.items():
            self.provenance[f'reviews/{family}/decisions.json'] = B(doc)
        for e in entries:
            ref = e['authority']['decision']
            ref['sha256'] = H(self.provenance[ref['path']])
        self.data = {'schema_id': 'nordicnumbers.alpine-field-identity-input/v1',
                     'status': 'IDENTITY_ONLY_IMPLEMENTATION_INPUT_PENDING_REVIEW_NOT_ADOPTED',
                     'event': copy.deepcopy(m._EVENT), 'entries': entries,
                     'counts': {'entries': 3, 'carried_v4_metadata': 1, 'personal_E_physical_support': 2},
                     'roster_source': {'path': 'fixture/roster.json', 'sha256': H(B(self.roster)),
                                       'entries': 3, 'byte_preserved_fixture': 'roster.json'},
                     'source_pins': {k: H(v) for k, v in self.provenance.items()},
                     'historical_hold_context': [], 'json_digest_encoding': 'canonical UTF8',
                     'prohibitions': ['No runtime import']}
        self.schema = shape([self.data])
        self.root = {'issuer': 'root', 'schema_id': 'nordicnumbers.scoped-field-identity-implementation-adoption/v1',
                     'status': 'EXACT_IDENTITY_INPUT_ADOPTED_FOR_REVIEWED_SOURCE_IMPLEMENTATION_ONLY',
                     'field_scope': {'canonical_ID_representation': 'opaque string',
                       'carried_metadata_entries': 1, 'discipline': 'Downhill', 'entries': 3,
                       'logical_date': '2026-12-03', 'namespace': 'legacy_alpine_canonical_id',
                       'official_roster_sha256': H(B(self.roster)), 'personal_physical_support_entries': 2,
                       'sex': 'M', 'source_event_id': '131702'},
                     'runtime_8ca_and_selected_v4_eea_unchanged': True,
                     'input': {}, 'schema': {}, 'input_manifest': {}, 'personal_review': {'sha256': H(b'fictional E')}}
        for flag in ('actual_identity_import_authorized', 'candidate_or_history_or_state_or_prior_change_authorized',
                     'catalog_or_alias_or_DOB_or_survivor_change_authorized',
                     'model_or_prepare_or_acquisition_or_forecast_execution_authorized',
                     'publication_or_activation_authorized'):
            self.root[flag] = False

    def signed(self):
        # Test-local re-signing deliberately gets semantic mutations past digest gates.
        self.root['input']['sha256'] = H(B(self.data))
        self.root['schema']['sha256'] = H(B(self.schema))
        manifest = {'identity-input.json': H(B(self.data)),
                    'identity-input.schema.json': H(B(self.schema)), 'original-roster.json': H(B(self.roster))}
        self.root['input_manifest']['sha256'] = H(B(manifest))
        args = dict(root_record=B(self.root), identity_input=B(self.data), input_manifest=B(manifest),
                    schema=B(self.schema), roster=B(self.roster), personal_review=b'fictional E',
                    provenance=copy.deepcopy(self.provenance), phase='source_input_validation_only',
                    cutoff='2026-12-03', execution_permissions=dict.fromkeys(m._PERMISSIONS, False))
        pins = {'_ROOT_SHA': H(args['root_record']), '_INPUT_SHA': H(args['identity_input']),
                '_SCHEMA_SHA': H(args['schema']), '_ROSTER_SHA': H(args['roster']), '_EXPECTED_COUNTS': (3, 1, 2)}
        return args, pins

    def call(self, change=None):
        args, pins = self.signed()
        if change:
            change(args)
        with patch.multiple(m, **pins):
            return m.validate_identity_input(**args)


class IdentityInputTests(unittest.TestCase):
    def test_complete_data_only_immutable_result(self):
        f = Fixture(); r = f.call()
        self.assertEqual(len(r.rows), 3)
        self.assertEqual(r.native_to_canonical[('FIS:AL', 'M', '261730', '700003')], '7123')
        self.assertTrue(r.source_input_validated)
        self.assertFalse(r.actual_mapping_imported)
        self.assertIsNone(r.root_import_authority)
        self.assertFalse(any(r.execution_permissions.values()))
        with self.assertRaises(TypeError): r.rows[0]['prior'] = 1300
        with self.assertRaises(TypeError): r.native_to_canonical[('x',)] = '1'
        with self.assertRaises(dataclasses.FrozenInstanceError): r.actual_mapping_imported = True

    def test_retagged_input_semantic_counterexamples(self):
        mutations = {
            'drop': lambda f: f.data['entries'].pop(),
            'extra': lambda f: f.data['entries'].append(copy.deepcopy(f.data['entries'][0])),
            'reorder': lambda f: f.data['entries'].reverse(),
            'duplicate': lambda f: f.data['entries'].__setitem__(1, copy.deepcopy(f.data['entries'][0])),
            'numeric': lambda f: f.data['entries'][0].update(canonical_athlete_id=11),
            'float': lambda f: f.data['entries'][0].update(canonical_athlete_id=11.0),
            'bool': lambda f: f.data['entries'][0].update(canonical_athlete_id=True),
            'leading_zero': lambda f: f.data['entries'][0].update(canonical_athlete_id='011'),
            'namespace': lambda f: f.data['entries'][0].update(canonical_namespace='new_namespace'),
            'native_namespace': lambda f: f.data['entries'][0]['native'].update(source_namespace='FIS:CC'),
            'sex': lambda f: f.data['entries'][0]['native'].update(sex='L'),
            'code': lambda f: f.data['entries'][0]['native'].update(fis_code='7'),
            'profile': lambda f: f.data['entries'][0]['native'].update(fis_competitor_id='7'),
            'collision': lambda f: f.data['entries'][1].update(canonical_athlete_id='11'),
            '2429': lambda f: f.data['entries'][1].update(canonical_athlete_id='2429'),
            'event': lambda f: f.data['event'].update(source_event_id='127541'),
            'stage': lambda f: f.data['event'].update(source_stage='final'),
            'date': lambda f: f.data['event'].update(event_date='2026-12-04'),
            'bib': lambda f: f.data['entries'][0].update(bib='2'),
            'bool_order': lambda f: f.data['entries'][0].update(official_order=True),
            'stale_hold': lambda f: f.data['entries'][1]['authority']['decision'].update(decision_status='HOLD'),
            'decision_object': lambda f: f.data['entries'][0]['authority']['decision'].update(object_sha256='0'*64),
            'raw_line': lambda f: f.data['entries'][0]['authority']['metadata_evidence'][0].update(raw_record_sha256='0'*64),
            'line_out_of_range': lambda f: f.data['entries'][0]['authority']['metadata_evidence'][0].update(locator='/jsonl/2'),
            'carried_evidence_omitted': lambda f: f.data['entries'][0]['authority'].update(metadata_evidence=[]),
            'report_pin': lambda f: f.data['entries'][0]['authority']['review'].update(sha256='0'*64),
            'copied_authority': lambda f: f.data['entries'][1].update(authority=copy.deepcopy(f.data['entries'][0]['authority'])),
            'fabricated_personal': lambda f: f.data['entries'][0]['authority'].update(kind='personal_E_physical_support'),
            'ties': lambda f: f.data['entries'][0]['qualifications'].update(ordinary_ties_not_broken=False),
            'DOB': lambda f: f.data['entries'][0]['qualifications'].update(DOB_or_nation_rewritten=True),
            'OL': lambda f: f.data['entries'][0]['qualifications'].update(Olympic_alias_survivor_selected=True),
            'backdate': lambda f: f.data['entries'][0]['qualifications'].update(historical_scope_not_backdated_state_authority=False),
            'name_alias': lambda f: f.data['entries'][0].update(source_name_literal='INVENTED ALIAS'),
            'year_precision': lambda f: f.data['entries'][0].update(source_birth_precision='exact_DOB'),
            'archive_primary': lambda f: f.data['entries'][2].update(canonical_catalog_authority='primary'),
            'archive_event': lambda f: f.data['entries'][2]['qualifications'].update(historical_source_event_ids=['1']),
            'extra_readiness': lambda f: f.data.update(production_ready=True),
        }
        for field, value in [('state', {}), ('features', True), ('prior', 1300),
                             ('history_continuity', True), ('actual_primary_membership', True),
                             ('root_import_authority', 'self-issued'), ('mapping_adopted', True)]:
            mutations[field] = lambda f, k=field, v=value: f.data['entries'][0].update({k: v})
        for label, mutate in mutations.items():
            with self.subTest(label=label):
                f=Fixture();mutate(f)
                with self.assertRaises(m.IdentityInputError): f.call()

    def test_digest_caps_closed_snapshots_and_strict_json(self):
        changes = {
            'untrusted_root': lambda a: a.update(root_record=a['root_record']+b' '),
            'changed_input': lambda a: a.update(identity_input=a['identity_input']+b' '),
            'changed_schema': lambda a: a.update(schema=a['schema']+b' '),
            'changed_roster': lambda a: a.update(roster=a['roster']+b' '),
            'changed_review': lambda a: a.update(personal_review=b'forged'),
            'missing_role': lambda a: a['provenance'].pop(next(iter(a['provenance']))),
            'unknown_role': lambda a: a['provenance'].update(arbitrary=b'not a reader'),
            'mutable_bytes': lambda a: a.update(identity_input=bytearray(a['identity_input'])),
            'oversize': lambda a: a.update(roster=b'x'*(m._MAX_SNAPSHOT+1)),
            'wrong_phase': lambda a: a.update(phase='runtime_import'),
            'wrong_cutoff': lambda a: a.update(cutoff='2026-12-04'),
            'missing_permission': lambda a: a['execution_permissions'].pop('forecast'),
            'extra_permission': lambda a: a['execution_permissions'].update(activation=False),
            'bool_lookalike': lambda a: a['execution_permissions'].update(state=0),
        }
        for flag in m._PERMISSIONS:
            changes[flag] = lambda a, flag=flag: a['execution_permissions'].update({flag:True})
        for label, change in changes.items():
            with self.subTest(label=label):
                with self.assertRaises(m.IdentityInputError):Fixture().call(change)
        for raw in (b'{"x":1,"x":2}', b'{"x":NaN}', b'\xff', b'{} trailing'):
            with self.subTest(raw=raw),self.assertRaises(m.IdentityInputError):m._json(raw)

    def test_authority_flags_and_production_pins_cannot_be_supplied(self):
        f=Fixture();f.root['actual_identity_import_authorized']=True
        with self.assertRaises(m.IdentityInputError):f.call()
        f=Fixture();args,_=f.signed()
        with self.assertRaises(m.IdentityInputError):m.validate_identity_input(**args)
        with self.assertRaises(TypeError):m.validate_identity_input(**args, trusted_root='self-issued')

    def test_coherently_retagged_stale2429_still_rejects(self):
        f=Fixture();e=f.data['entries'][1];ref=e['authority']['decision']
        document=json.loads(f.provenance[ref['path']]);document['decisions'][0]['canonical_recommendation']='2429'
        raw=B(document);f.provenance[ref['path']]=raw;f.data['source_pins'][ref['path']]=H(raw)
        # Both personal rows share this decisions file, so update all file pins.
        for row in f.data['entries'][1:]:row['authority']['decision']['sha256']=H(raw)
        e['canonical_athlete_id']='2429';ref['object_sha256']=H(B(document['decisions'][0]))
        with self.assertRaisesRegex(m.IdentityInputError,'2429'):f.call()

    def test_no_io_or_partial_registry_side_effects(self):
        f=Fixture()
        with patch('builtins.open',side_effect=AssertionError('unexpected I/O')):
            result=f.call()
        self.assertEqual(len(result.rows),3)
        f.data['entries'][-1]['prior']=1300
        with patch('builtins.open',side_effect=AssertionError('unexpected I/O')):
            with self.assertRaises(m.IdentityInputError):f.call()

    def test_rehashed_provenance_and_unsupported_schema(self):
        f=Fixture();name=f.data['entries'][1]['authority']['decision']['path']
        d=json.loads(f.provenance[name]);d['decisions'][0]['decision']='HOLD';f.provenance[name]=B(d)
        f.data['source_pins'][name]=H(f.provenance[name]);f.data['entries'][1]['authority']['decision']['sha256']=H(f.provenance[name])
        with self.assertRaises(m.IdentityInputError):f.call()
        f=Fixture();f.schema['$ref']='https://invalid.example/not-opened'
        with self.assertRaises(m.IdentityInputError):f.call()
        f=Fixture();f.data['entries'][0]['authority']['metadata_evidence'][0].update(path='/arbitrary/absolute/path')
        with self.assertRaises(m.IdentityInputError):f.call()


if __name__ == '__main__':
    unittest.main()
