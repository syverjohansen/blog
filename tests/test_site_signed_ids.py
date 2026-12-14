"""Synthetic accepted-history fixtures; -110925 is the actual failure LocalID.
No real ratings/history is loaded. Browser functions are executed verbatim.
"""
import json
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from pipelines.site_athletes import (
    AthleteMetadataError, parse_athlete_id, athlete_group_key,
    build_athlete_index, build_skier_info,
)
from pipelines.site_all_time import AllTimeEloError, build_all_time_elo
from pipelines.site_head_to_head import HeadToHeadError, build_head_to_head
from pipelines.cross_country_site_data import write_site_data
from pipelines.site_official_results import build_official_results, SCHEMA
from test_cross_country_site_data import row, write_history

ROOT = Path(__file__).resolve().parents[1]


def fixture(sex, identifier, place=1):
    return row(sex=sex, athlete_id=identifier, skier=f'{sex} {identifier}',
               season=2027, race=1, event='World Cup', place=place,
               pelo=1400, elo=1401, date='2026-12-12')


class SignedLocalIDTests(unittest.TestCase):
    def test_exact_positive_normalization_preserved(self):
        for value in (123, 123.0, '123', '123.0', ' +123.0 ', '1.23e2'):
            self.assertEqual(parse_athlete_id(value), 123)
        self.assertEqual(parse_athlete_id('9007199254740991'), 9007199254740991)
        for identifier, group in ((1,'0_to_499_0'),(499,'0_to_499_400'),
                (500,'500_to_999_500'),(999,'500_to_999_900'),
                (1000,'1000_plus_1000'),(110925,'1000_plus_110500')):
            self.assertEqual(athlete_group_key(identifier), group)

    def test_isolated_negative_boundaries(self):
        for identifier, group in ((-1,'negative_0'),(-499,'negative_0'),
                (-500,'negative_500'),(-110925,'negative_110500'),
                (-110999,'negative_110500'),(-111000,'negative_111000')):
            self.assertEqual(athlete_group_key(identifier), group)
            self.assertEqual(parse_athlete_id(str(identifier)+'.0'), identifier)

    def test_invalid_identifiers_rejected_at_all_three_boundaries(self):
        invalid = (0, '0', '-0.0', None, True, False, '', ' ', 1.5, '-1.1',
                   float('nan'), float('inf'), '-Infinity', 'NaN',
                   '../110925', '-110925/../../x', 'M-110925', 'fis:110925',
                   [], {}, '9007199254740992', '-9007199254740992', '1e999999', '-1e1000000')
        for value in invalid:
            with self.subTest(value=repr(value)):
                with self.assertRaises(AthleteMetadataError):
                    parse_athlete_id(value)
                with self.assertRaises(AthleteMetadataError):
                    athlete_group_key(value)
                source = {k:str(v) for k,v in fixture('M',1).items()}
                source['ID'] = value
                with self.assertRaises(AthleteMetadataError):
                    build_athlete_index([source])
                with self.assertRaises(AllTimeEloError):
                    build_all_time_elo([source], {'Elo':'Overall'})
                with self.assertRaises(HeadToHeadError):
                    build_head_to_head([source], race_fields={'Distance':'distance'})

    def test_sex_namespace_guard_preserved(self):
        with self.assertRaises(AthleteMetadataError):
            build_skier_info([fixture('M',-110925)], '../M')

    def test_provider_only_and_known_empty_admission_unchanged(self):
        registry = [{'Sex':'M', 'LocalID':'-205937', 'FIScompetitorID':'266129',
                     'FIScode':'3487806', 'Name':'Synthetic registry-only actor'}]
        empty = build_official_results({'schema_version':SCHEMA, 'races':[]},
                                      registry, {'M':set(), 'L':set()}, [])
        self.assertEqual(empty['profiles'], {})
        base = {'date':'2026-02-01', 'season':2026, 'sex':'M', 'fis_race_id':'123',
                'final_fis_race_id':'124', 'distance_km':10, 'technique':'C',
                'category':'WSCQUA', 'stage':'qualification', 'city':'Synthetic',
                'source_url':'https://example.invalid/fixture', 'source_sha256':'0'*64}
        base['results'] = [
            {'place':1, 'fis_competitor_id':'266129', 'fis_code':'3487806',
             'name':'Synthetic registry-only actor', 'nation':'AIN'},
            {'place':2, 'fis_competitor_id':'999', 'fis_code':'999',
             'name':'Synthetic provider-only actor', 'nation':'AIN'}]
        output=build_official_results({'schema_version':SCHEMA, 'races':[base]},
                                     registry, {'M':set(), 'L':set()}, [])
        self.assertEqual(set(output['profiles']), {'M:-205937','M:fis:999'})
        self.assertTrue(all(not p['has_rated_individual_history'] for p in output['profiles'].values()))
        self.assertIsNone(output['profiles']['M:fis:999']['id'])
        # A same-native actor in the other sex cannot inherit the binding.
        base['sex']='L'
        output=build_official_results({'schema_version':SCHEMA, 'races':[base]},
                                     registry, {'M':set(), 'L':set()}, [])
        self.assertIn('L:fis:266129', output['profiles'])
        self.assertNotIn('L:-205937', output['profiles'])

    def test_actual_writer_signed_keys_all_time_h2h_and_browser_readback(self):
        self.assertIsNotNone(shutil.which('node'), 'Node required: actual browser consumer test')
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            men, ladies, output = root/'M.csv', root/'L.csv', root/'out'
            ids = [-110925, -110999, -111000, 110925]
            def history(sex, identifiers):
                rows = []
                for index, identifier in enumerate(identifiers):
                    current = fixture(sex, identifier, index+1)
                    previous = {**current, 'Season':2026, 'Race':0, 'Event':'Offseason', 'Date':'2026-05-01'}
                    rows.extend([previous, current])
                return rows
            write_history(men, history('M', ids))
            write_history(ladies, history('L', [-110925]))
            write_site_data(men_history=men, ladies_history=ladies, season=2027, output_root=output)
            load = lambda path: json.loads((output/path).read_text())
            for sex, expected in (('M',ids),('L',[-110925])):
                self.assertEqual(set(load(f'{sex}_all_ids.json')), {str(i) for i in expected})
                self.assertEqual({x['id'] for x in load(f'{sex}/skier_info.json')}, set(expected))
                self.assertEqual({x['ID'] for x in load(f'{sex}_chrono_all_time.json')}, set(expected))
                self.assertEqual(set(load(f'head2head/{sex}_head2head_data.json')), {str(i) for i in expected})
                for item in load(f'{sex}_skiers_lookup.json'):
                    shard = load(f"{sex}/skiers_{item['group']}.json")
                    self.assertEqual(shard[str(item['id'])]['ID'], [item['id'], item['id']])
                # A registry/provider-only actor is not synthesized from an ID:
                self.assertNotIn('-205937', load(f'{sex}_all_ids.json'))
            self.assertEqual(set(load('M/skiers_negative_110500.json')), {'-110925','-110999'})
            self.assertEqual(set(load('M/skiers_1000_plus_110500.json')), {'110925'})
            self.assertEqual(load('L/skiers_negative_110500.json')['-110925']['Skier'], ['L -110925', 'L -110925'])
            source = (ROOT/'layouts/partials/cross-country/skier-table.html').read_text()
            functions = source[source.index('function formatSkierData'):source.index('function rowIdentity')]
            functions += source[source.index('async function fetchSkierGroup'):source.index('async function fetchSkierData')]
            script = r'''
const fs=require('node:fs'); const assert=require('node:assert/strict');
const root=process.argv[1];
global.fetch=async url=>({json:async()=>JSON.parse(fs.readFileSync(root+url.replace('/python/cross-country/excel365',''),'utf8'))});
''' + functions + r'''
(async()=>{
  for(const [sex,id,group] of [['M','-110925','negative_110500'],['M','110925','1000_plus_110500'],['L','-110925','negative_110500'],['M','-111000','negative_111000']]) {
    assert.equal(await fetchSkierGroup(sex,id),group);
    const rows=formatSkierData(JSON.parse(fs.readFileSync(`${root}/${sex}/skiers_${group}.json`)),id);
    assert.equal(rows.length,2); assert.equal(String(rows[0].ID),id);
    assert.equal(rows[0].Skier,`${sex} ${id}`);
    const info=JSON.parse(fs.readFileSync(`${root}/${sex}/skier_info.json`));
    assert.equal(info.find(s=>String(s.id)===id).id,Number(id));
  }
  assert.equal(await fetchSkierGroup('M','-205937'),null);
})().catch(e=>{console.error(e);process.exitCode=1});
'''
            subprocess.run(['node','-e',script,str(output)],check=True, capture_output=True,text=True)
            links=(ROOT/'layouts/partials/cross-country/athletes-list.html').read_text()
            self.assertIn('id=${id}&gender=M',links)
            self.assertIn('id=${id}&gender=L',links)


if __name__ == '__main__':
    unittest.main()
