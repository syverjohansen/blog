import copy
import json
import unittest
from pathlib import Path
from pipelines.site_official_results import build_official_results

ROOT = Path(__file__).resolve().parents[1]


def race():
    return dict(date='2025-02-26', season=2025, sex='M', fis_race_id='46929', final_fis_race_id='46937',
                distance_km=7.5, technique='Classic', category='WSCQUA', stage='qualification', city='Trondheim (NOR)',
                source_url='https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=46929', source_sha256='a'*64,
                results=[dict(place=81, fis_competitor_id='280142', fis_code='3110044', name='CORNEJO Nicolas', nation='CHI')])


def document():
    return {'schema_version': 'nordicnumbers.cross-country-qualification-results/v1', 'races': [race()]}


class OfficialResultsTests(unittest.TestCase):
    def test_registry_binding_is_optional_and_not_an_a_tier_decision(self):
        ids = {'M': set(), 'L': set()}
        unbound = build_official_results(document(), [], ids, [])
        self.assertIsNone(unbound['races'][0]['results'][0]['local_id'])
        self.assertIn('M:fis:280142', unbound['profiles'])
        binding = dict(FIScompetitorID='280142', LocalID='123', Sex='M', **{'A-tier': '0'})
        bound = build_official_results(document(), [binding], ids, [])
        self.assertEqual(bound['races'][0]['results'][0]['local_id'], '123')
        self.assertNotIn('M:fis:280142', bound['profiles'])
        self.assertFalse(bound['profiles']['M:123']['has_rated_individual_history'])
        self.assertFalse(any('Elo' in k or 'A-tier' in k for k in bound['profiles']['M:123']))

    def test_duplicate_or_final_races_cannot_be_published_as_qualifications(self):
        for mutate in [lambda d: d['races'].append(race()), lambda d: d['races'][0].update(stage='final'),
                       lambda d: d['races'][0]['results'].append(copy.deepcopy(d['races'][0]['results'][0])),
                       lambda d: d['races'][0].update(date='2025-02-30')]:
            d = document(); mutate(d)
            with self.assertRaises(ValueError):
                build_official_results(d, [], {'M': set(), 'L': set()}, [])

    def test_team_only_profile_does_not_create_individual_history_or_ratings(self):
        team = dict(Date='2025-03-05', Season='2025', Race='32', Distance='Ts', Event='World Championship',
                    Sex='M', Nation='Colombia', Place='40', MemberIDs='20921,20922', TeamMembers='Samuel Jaramillo,Other Skier')
        d = build_official_results(document(), [], {'M': {'20922'}, 'L': set()}, [team, team])
        samuel = d['profiles']['M:20921']
        self.assertFalse(samuel['has_rated_individual_history'])
        self.assertEqual(samuel['qualifications'], [])
        self.assertEqual(len(samuel['team_appearances']), 1)
        self.assertNotIn('M:20922', d['profiles'])
        self.assertNotIn('Elo', samuel)

    def test_published_complete_fields_and_samuel_empty_history(self):
        d = json.loads((ROOT / 'static/python/cross-country/excel365/official_results.json').read_text())
        self.assertEqual([(r['fis_race_id'], len(r['results'])) for r in d['races']], [('46928', 59), ('46929', 82)])
        reviewed = [r for race in d['races'] for r in race['results'] if r['identity_match_method'] == 'user_reviewed_translation']
        self.assertEqual(len(reviewed), 10)
        self.assertTrue(all(r['identity_review']['review_method'] == 'user_confirmed' for r in reviewed))
        self.assertEqual(d['profiles']['M:20921']['skier'], 'Samuel Jaramillo')
        self.assertFalse(d['profiles']['M:20921']['has_rated_individual_history'])
        self.assertFalse(d['profiles']['M:20921']['qualifications'])
        self.assertEqual(d['profiles']['M:20921']['team_appearances'][0]['Date'], '2025-03-05')

    def test_unique_name_and_nation_is_a_candidate_not_a_published_binding(self):
        binding = dict(Name='Nicolas Cornejo', Country='Chile', Sex='M', LocalID='20562',
                       FIScompetitorID='', FIScode='', **{'A-tier': '0'})
        original = copy.deepcopy(binding)
        projected = build_official_results(document(), [binding], {'M': set(), 'L': set()}, [])
        result = projected['races'][0]['results'][0]
        self.assertEqual((result['local_id'], result['identity_match_method']), (None, 'fis_source_only'))
        self.assertEqual(binding, original)
        ambiguous = build_official_results(document(), [binding, {**binding, 'LocalID': '999'}], {'M': set(), 'L': set()}, [])
        self.assertIsNone(ambiguous['races'][0]['results'][0]['local_id'])
        wrong_nation = build_official_results(document(), [{**binding, 'Country': 'Colombia'}], {'M': set(), 'L': set()}, [])
        self.assertIsNone(wrong_nation['races'][0]['results'][0]['local_id'])

    def test_signed_retained_ids_and_dominica_are_supported(self):
        d = document()
        d['races'][0]['results'][0].update(name='MONCHABLON Tristan', nation='DMA', fis_competitor_id='259093', fis_code='3960208')
        binding = dict(Name='Tristan Monchablon', Country='Dominica', Sex='M', LocalID='17661', FIScompetitorID='259093', FIScode='3960208')
        projected = build_official_results(d, [binding], {'M': set(), 'L': set()}, [])
        self.assertIn('M:17661', projected['profiles'])
        binding.update(LocalID='-17661')
        projected = build_official_results(d, [binding], {'M': set(), 'L': set()}, [])
        self.assertIn('M:-17661', projected['profiles'])

    def test_qualification_inputs_are_passed_only_to_the_site_publisher(self):
        workflow = (ROOT / '.github/workflows/cross-country-site-data-update.yml').read_text()
        close_command = workflow.split('python3 "$root/cross_country_season_close.py"', 1)[1].split('report=', 1)[0]
        publish_command = workflow.split('python3 -m pipelines.cross_country_site_data', 1)[1]
        for flag in ('--qualification-results', '--identity-translations', '--athlete-registry'):
            self.assertNotIn(flag, close_command)
            self.assertIn(flag, publish_command)

    def test_reviewed_translation_uses_exact_review_and_source_without_rewriting_identity(self):
        source = document()
        binding = dict(Name='Nicolas Cornejo', Country='Chile', Sex='M', LocalID='20562', FIScompetitorID='', FIScode='')
        witness = {k: source['races'][0][k] for k in ('date','distance_km','technique','stage','category','fis_race_id','source_sha256')}
        witness['place'] = 81
        review = dict(schema_version='nordicnumbers.cross-country-qualification-identity-translations/v1',
                      review_method='user_confirmed', same_race_confirmation=False, review_receipt_sha256='a'*64,
                      bindings_source_sha256='b'*64, birthyear_review_sha256='c'*64,
                      confirmed_pairs=[dict(Sex='M', LocalID='20562', FIScompetitorID='280142', FIScode='3110044', qualification_witness=witness)])
        projected = build_official_results(source, [binding], {'M': set(), 'L': set()}, [], review)
        result = projected['races'][0]['results'][0]
        self.assertEqual(result['identity_match_method'], 'user_reviewed_translation')
        self.assertEqual(result['identity_review']['review_receipt_sha256'], 'a'*64)
        self.assertFalse(result['identity_review']['same_race_confirmation'])
        self.assertEqual(binding['FIScompetitorID'], '')
        broken = copy.deepcopy(review); broken['confirmed_pairs'][0]['qualification_witness']['place'] = 179
        with self.assertRaisesRegex(ValueError, 'source witness'):
            build_official_results(source, [binding], {'M': set(), 'L': set()}, [], broken)
        with self.assertRaisesRegex(ValueError, 'existing registry'):
            build_official_results(source, [], {'M': set(), 'L': set()}, [], review)


class TeamRegistryIdentityTests(unittest.TestCase):
    def test_team_profile_uses_exact_sex_local_binding_without_individual_ratings(self):
        team = dict(Date='2025-03-05', Season='2025', Race='32', Distance='Ts', Event='World Championship',
                    Sex='M', Nation='Colombia', Place='40', MemberIDs='20921', TeamMembers='Raw Source Name')
        binding = dict(Sex='M', LocalID='20921', Name='Samuel Jaramillo',
                       FIScompetitorID='281546', FIScode='3640018')
        result = build_official_results(document(), [binding], {'M': set(), 'L': set()}, [team, team])
        person = result['profiles']['M:20921']
        self.assertEqual((person['skier'], person['fis_competitor_id']), ('Raw Source Name', '281546'))
        self.assertEqual(person['nation'], 'Colombia')
        self.assertEqual(len(person['team_appearances']), 1)
        self.assertFalse(person['has_rated_individual_history'])
        self.assertEqual(person['qualifications'], [])
        self.assertFalse(any('elo' in k.lower() or k == 'A-tier' for k in person))
        opposite_sex = {**binding, 'Sex': 'L'}
        other = build_official_results(document(), [opposite_sex], {'M': set(), 'L': set()}, [team])
        self.assertEqual(other['profiles']['M:20921']['skier'], 'Raw Source Name')
        self.assertIsNone(other['profiles']['M:20921']['fis_competitor_id'])

    def test_conflicting_same_local_identity_rejected(self):
        a = dict(Sex='M', LocalID='3739', Name='Peter Blom', FIScompetitorID='5559', FIScode='1206389')
        with self.assertRaisesRegex(ValueError, 'conflicting local'):
            build_official_results(document(), [a, {**a, 'FIScompetitorID': '9999'}], {'M': set(), 'L': set()}, [])

    def test_multiple_provider_only_rows_do_not_conflict_or_create_local_profiles(self):
        rows = [dict(Sex='M', LocalID='', Name='Provider One', FIScompetitorID='111', FIScode='1111'),
                dict(Sex='M', LocalID='', Name='Provider Two', FIScompetitorID='222', FIScode='2222')]
        empty = build_official_results(document(), [], {'M': set(), 'L': set()}, [])
        result = build_official_results(document(), rows, {'M': set(), 'L': set()}, [])
        self.assertEqual(result, empty)
