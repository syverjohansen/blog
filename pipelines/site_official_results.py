"""Source-keyed qualification results and profiles without rated individual rows.

These artifacts never enter rating, ranking, appearance or A-tier calculations.
Local links require an explicit FIS binding or a unique same-sex/name/nation
registry match. FIS identity is retained; ambiguous people remain source-keyed.
"""
from __future__ import annotations

import argparse
import csv
import json
import re
import unicodedata
from pathlib import Path

SCHEMA = 'nordicnumbers.cross-country-qualification-results/v1'


def build_official_results(document, registry, individual_ids, team_rows, translations=None):
    if document.get('schema_version') != SCHEMA:
        raise ValueError('unknown qualification results schema')
    from pipelines.site_athletes import normalize_nation, AthleteMetadataError
    def name_key(value):
        value = value.lower().translate(str.maketrans({'æ': 'ae', 'ø': 'oe', 'ł': 'l', 'œ': 'oe', 'ß': 'ss', 'ð': 'd', 'þ': 'th'}))
        plain = ''.join(c for c in unicodedata.normalize('NFKD', value) if not unicodedata.combining(c))
        return tuple(sorted(re.findall(r'[a-z0-9]+', plain)))
    def local_id(value):
        return bool(re.fullmatch(r'-?[1-9][0-9]*', value))
    reviewed = {}
    if translations is not None:
        if (translations.get('schema_version') != 'nordicnumbers.cross-country-qualification-identity-translations/v1'
                or translations.get('review_method') != 'user_confirmed'
                or translations.get('same_race_confirmation') is not False
                or not re.fullmatch('[0-9a-f]{64}', translations.get('review_receipt_sha256', ''))):
            raise ValueError('invalid user-reviewed qualification translation evidence')
        for pair in translations['confirmed_pairs']:
            key = (pair['Sex'], pair['FIScompetitorID'])
            if key in reviewed or pair['Sex'] not in ('M', 'L') or not local_id(pair['LocalID']):
                raise ValueError('invalid or duplicate reviewed qualification identity')
            reviewed[key] = pair
    local_registry = {(r['Sex'], r['LocalID']): r for r in registry}
    bindings = {}
    names = {}
    for row in registry:
        native, local, sex = row.get('FIScompetitorID', ''), row.get('LocalID', ''), row.get('Sex', '')
        if local and local_id(local) and sex in ('M', 'L') and row.get('Name') and row.get('Country'):
            try:
                _, nation = normalize_nation(row['Country'], local)
                names.setdefault((sex, name_key(row['Name']), nation.upper()), []).append(row)
            except AthleteMetadataError:
                pass
        if native and local:
            if not native.isdigit() or not local_id(local) or sex not in ('M', 'L'):
                raise ValueError('invalid registry binding')
            key = (sex, native)
            if key in bindings and bindings[key]['LocalID'] != local:
                raise ValueError('conflicting FIS/local registry binding')
            bindings[key] = row
    output = {'schema_version': 'nordicnumbers.cross-country-official-site/v1',
              'races': [], 'profiles': {}}
    seen = set()
    for race in sorted(document['races'], key=lambda r: (r['date'], r['sex'], r['fis_race_id'])):
        key = (race['sex'], race['fis_race_id'])
        if key in seen or race['stage'] != 'qualification' or race['category'] not in ('WSCQUA', 'OWGQUA'):
            raise ValueError('duplicate or invalid qualification race')
        seen.add(key)
        if key[0] not in ('L', 'M') or not key[1].isdigit():
            raise ValueError('invalid qualification source identity')
        from datetime import date
        raced = date.fromisoformat(race['date'])
        if raced.year + (raced.month >= 7) != race['season']:
            raise ValueError('invalid qualification chronology')
        projected = {k: race[k] for k in ('date', 'season', 'sex', 'fis_race_id', 'final_fis_race_id',
                     'distance_km', 'technique', 'category', 'stage', 'city', 'source_url', 'source_sha256')}
        projected['results'] = []
        entrants = set()
        for result in sorted(race['results'], key=lambda r: (r['place'], r['fis_competitor_id'])):
            native = result['fis_competitor_id']
            if (not native.isdigit() or native in entrants or type(result['place']) is not int
                    or result['place'] < 1):
                raise ValueError('duplicate or unclassified qualification entrant')
            entrants.add(native)
            binding = bindings.get((race['sex'], native))
            method = 'registry_fis' if binding else 'fis_source_only'
            pair = reviewed.get((race['sex'], native))
            if pair:
                witness = pair['qualification_witness']
                if (pair['FIScode'] != result['fis_code']
                        or any(witness[k] != race[k] for k in ('date', 'distance_km', 'technique', 'stage', 'category', 'fis_race_id', 'source_sha256'))
                        or witness['place'] != result['place']):
                    raise ValueError('reviewed translation does not match qualification source witness')
                target = local_registry.get((race['sex'], pair['LocalID']))
                if target is None or (binding and binding['LocalID'] != pair['LocalID']):
                    raise ValueError('reviewed translation must use the existing registry identity')
                binding = target
                method = 'user_reviewed_translation' 
            if not binding:
                candidates = names.get((race['sex'], name_key(result['name']), result['nation'].upper()), [])
                if len(candidates) == 1:
                    candidate = candidates[0]
                    if (candidate.get('FIScompetitorID', '') in ('', native)
                            and candidate.get('FIScode', '') in ('', result['fis_code'])):
                        binding = candidate
                        method = 'registry_unique_name_nation'
            if binding and binding.get('FIScode', '') not in ('', result['fis_code']):
                raise ValueError('registry FIS code does not match official source')
            local = binding['LocalID'] if binding else None
            translated = {**result, 'local_id': local, 'identity_match_method': method}
            if pair:
                translated['identity_review'] = {k: translations[k] for k in (
                    'review_method', 'review_receipt_sha256', 'bindings_source_sha256',
                    'birthyear_review_sha256', 'same_race_confirmation')}
            projected['results'].append(translated)
            profile_key = f'{race["sex"]}:{local}' if local else f'{race["sex"]}:fis:{native}'
            profile = output['profiles'].setdefault(profile_key, {
                'sex': race['sex'], 'id': local, 'fis_competitor_id': native,
                'skier': binding.get('Name', result['name']) if binding else result['name'], 'nation': result['nation'],
                'has_rated_individual_history': local in individual_ids[race['sex']],
                'qualifications': [], 'team_appearances': []})
            profile['qualifications'].append({'fis_race_id': race['fis_race_id'], 'date': race['date'],
                                              'place': result['place']})
        output['races'].append(projected)
    for row in sorted(team_rows, key=lambda r: (r['Date'], r['Sex'], r['Season'], r['Race'])):
        if row.get('Event') == 'Offseason' or row.get('Race') == '0':
            continue
        names = [v.strip() for v in row['TeamMembers'].split(',')]
        ids = [v.strip() for v in row['MemberIDs'].split(',')]
        if len(names) != len(ids) or not all(names) or row['Sex'] not in ('M', 'L'):
            raise ValueError('team members do not match IDs')
        for local, name in zip(ids, names, strict=True):
            if not local_id(local):
                raise ValueError('invalid team member local ID')
            if local in individual_ids[row['Sex']]:
                continue
            profile = output['profiles'].setdefault(f'{row["Sex"]}:{local}', {
                'sex': row['Sex'], 'id': local, 'fis_competitor_id': None,
                'skier': name, 'nation': row['Nation'], 'has_rated_individual_history': False,
                'qualifications': [], 'team_appearances': []})
            appearance = {k: row[k] for k in ('Date', 'Season', 'Race', 'Distance', 'Nation', 'Place')}
            if appearance not in profile['team_appearances']:
                profile['team_appearances'].append(appearance)
    return output


def read_rows(path):
    with path.open(newline='', encoding='utf-8-sig') as handle:
        return list(csv.DictReader(handle))


def write_official_results(*, qualification_results, athlete_registry, individual_ids, team_rows, output, identity_translations=None):
    document = json.loads(qualification_results.read_text()) if qualification_results else {'schema_version': SCHEMA, 'races': []}
    registry = read_rows(athlete_registry) if athlete_registry else []
    translations = json.loads(identity_translations.read_text()) if identity_translations else None
    artifact = build_official_results(document, registry, individual_ids, team_rows, translations)
    from pipelines.cross_country_site_data import _atomic_text
    _atomic_text(output, json.dumps(artifact, ensure_ascii=False, indent=2) + '\n')
    return artifact


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--qualification-results', required=True, type=Path)
    parser.add_argument('--athlete-registry', required=True, type=Path)
    parser.add_argument('--identity-translations', type=Path)
    parser.add_argument('--individual-info-root', required=True, type=Path)
    parser.add_argument('--team-history', action='append', required=True, type=Path)
    parser.add_argument('--output', required=True, type=Path)
    args = parser.parse_args()
    ids = {sex: {str(r['id']) for r in json.loads((args.individual_info_root / sex / 'skier_info.json').read_text())}
           for sex in ('M', 'L')}
    write_official_results(qualification_results=args.qualification_results, athlete_registry=args.athlete_registry,
                          individual_ids=ids, team_rows=[r for p in args.team_history for r in read_rows(p)], output=args.output,
                          identity_translations=args.identity_translations)


if __name__ == '__main__':
    main()
