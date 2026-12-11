"""Read-only metadata proof of the normal accepted-history eligibility rule."""
from pathlib import Path
import csv
import hashlib
import ast
import re
import io
import json
import os
import subprocess
from datetime import date, datetime
from collections import Counter


def normal_prefix_eligibility(schedule, preparation, logical_date, *, source_revision, source_repository=None, witness_keys=()):
    """Check frozen prefix hashes, then inspect ID/sex/date metadata only.

    This repeats no rating arithmetic and admits no newcomer. The rule is the
    normal promoter's presence in the supplied accepted prediction chronology.
    """
    data = Path(schedule).resolve().parent
    raw = Path(preparation).read_bytes()
    proof = json.loads(raw)
    if proof.get('schema_id') != 'nordicnumbers.xc-runtime-history-prefix/v1' or proof.get('cutoff_exclusive') != logical_date.isoformat():
        raise ValueError('eligibility prefix cutoff/schema mismatch')
    module_path = data.parent / 'cross_country_athlete_registry.py'
    sources_path = data.parent / 'cross_country_prediction_sources.py'
    module_raw = module_path.read_bytes()
    sources_raw = sources_path.read_bytes()
    # Decode only the accepted registry's literal alias declaration. The
    # consumer never imports or executes producer code to certify itself.
    tree = ast.parse(module_raw)
    declarations = [n.value for n in tree.body if isinstance(n, ast.Assign)
                    and any(isinstance(k, ast.Name) and k.id == 'LOCAL_ID_ALIASES' for k in n.targets)]
    if len(declarations) != 1 or not isinstance(declarations[0], (ast.Tuple, ast.List)):
        raise ValueError('eligibility literal alias declaration missing')
    aliases = {}
    fields = {'sector', 'sex', 'legacy_local_id', 'canonical_local_id', 'evidence'}
    for node in declarations[0].elts:
        if not (isinstance(node, ast.Call) and isinstance(node.func, ast.Name)
                and node.func.id == 'dict' and not node.args
                and all(k.arg and isinstance(k.value, ast.Constant) and type(k.value.value) is str for k in node.keywords)):
            raise ValueError('eligibility aliases must be literal accepted rows')
        row = {k.arg:k.value.value for k in node.keywords}
        if (len(node.keywords) != len(fields) or set(row) != fields
                or row['sector'] != 'CC' or row['sex'] not in {'M', 'L'} or not row['evidence']
                or any(not re.fullmatch(r'-?[0-9]+', row[k]) for k in ('legacy_local_id','canonical_local_id'))):
            raise ValueError('eligibility alias source row invalid')
        key = (row['sex'], row['legacy_local_id'])
        if key in aliases:
            raise ValueError('eligibility duplicate alias source')
        aliases[key] = row['canonical_local_id']
    def resolve(local, sex):
        seen = set()
        while (sex, local) in aliases:
            if local in seen:
                raise ValueError('eligibility cyclic alias source')
            seen.add(local); local = aliases[(sex, local)]
        return local
    for sex, local in aliases:
        resolve(local, sex)
    if not isinstance(source_revision, str) or not re.fullmatch(r'[0-9a-f]{40}', source_revision):
        raise ValueError('eligibility accepted source revision invalid')
    repository = Path(source_repository) if source_repository is not None else data
    def git_value(*args):
        try:
            return subprocess.check_output(['git', '-C', str(repository), *args], stderr=subprocess.PIPE,
                env={**os.environ, 'GIT_NO_LAZY_FETCH':'1', 'GIT_NO_REPLACE_OBJECTS':'1',
                     'GIT_ALLOW_PROTOCOL':'', 'GIT_TERMINAL_PROMPT':'0'}).decode().strip()
        except subprocess.CalledProcessError as exc:
            raise ValueError('eligibility accepted Git source unavailable') from exc
    git_value('cat-file', '-e', source_revision + '^{commit}')
    source_blobs = {}
    def require_source(path, content):
        expected = git_value('rev-parse', source_revision + ':elo/python/ski/polars/' + path)
        actual = hashlib.sha1(b'blob ' + str(len(content)).encode() + b'\0' + content).hexdigest()
        if expected != actual:
            raise ValueError('eligibility accepted source Git blob mismatch')
        source_blobs[path] = expected
    require_source('cross_country_athlete_registry.py', module_raw)
    require_source('cross_country_prediction_sources.py', sources_raw)
    witnesses = {}
    witness_keys = frozenset(witness_keys)
    keys = set()
    histories = {}
    def metadata_key(row, sex):
        if row.get('Sex') != sex:
            raise ValueError('eligibility prefix sex mismatch')
        stamp = row.get('Date', '')
        try:
            parsed = date.fromisoformat(stamp[:10])
            if len(stamp) > 10:
                if stamp[10] not in {'T', ' '}:
                    raise ValueError('unsupported date separator')
                datetime.fromisoformat(stamp)
            if len(stamp) < 10:
                raise ValueError('incomplete history date')
        except (TypeError, ValueError) as exc:
            raise ValueError('eligibility prefix date mismatch') from exc
        local = str(row.get('ID', '')).strip()
        if not local:
            raise ValueError('eligibility source ID missing')
        if local.lstrip('-').isdigit():
            local = resolve(local, sex)
        return sex, local, parsed.isoformat()

    for gender, sex in [('men', 'M'), ('ladies', 'L')]:
        declared = proof['histories'][gender]
        primary = data / (gender + '_chrono.csv')
        primary_raw = primary.read_bytes()
        require_source('excel365/' + primary.name, primary_raw)
        if hashlib.sha256(primary_raw).hexdigest() != declared['primary_sha256']:
            raise ValueError('eligibility accepted primary hash mismatch')
        # The preparation receipt is not authority for eligibility by itself.
        # Independently reconstruct the strict-prior metadata multiset from
        # the Git-authenticated primary, without interpreting rating values.
        primary_metadata = Counter()
        for row in csv.DictReader(io.StringIO(primary_raw.decode('utf-8-sig'))):
            key = metadata_key(row, sex)
            if key[2] < logical_date.isoformat():
                primary_metadata[key] += 1
        runtime = data / (gender + '_chrono_elevation.csv')
        content = runtime.read_bytes()
        digest = hashlib.sha256(content).hexdigest()
        if digest != declared['runtime_sha256']:
            raise ValueError('eligibility prepared prefix hash mismatch')
        count = 0
        runtime_metadata = Counter()
        for row in csv.DictReader(io.StringIO(content.decode('utf-8-sig'))):
            count += 1
            key = metadata_key(row, sex)
            if key[2] >= logical_date.isoformat():
                raise ValueError('eligibility prefix date mismatch')
            runtime_metadata[key] += 1
            local = key[1]
            keys.add((sex, local))
            if (sex, local) in witness_keys:
                prior = witnesses.get((sex, local))
                if prior is None or key[2] >= prior['date']:
                    witnesses[(sex, local)] = {'sex':sex, 'canonical_athlete_id':local,
                        'source_ID':str(row['ID']), 'date':key[2],
                        'Skier':row.get('Skier',''), 'Nation':row.get('Nation','')}
        if count != declared['retained_rows']:
            raise ValueError('eligibility prefix row count mismatch')
        if runtime_metadata != primary_metadata:
            raise ValueError('eligibility prepared prefix differs from accepted primary metadata')
        metadata_bytes = json.dumps(sorted((*key, value) for key, value in primary_metadata.items()), separators=(',', ':')).encode()
        histories[gender] = {'sex': sex, 'rows': count, 'primary_sha256': declared['primary_sha256'], 'runtime_sha256': digest,
            'strict_prior_primary_rows': sum(primary_metadata.values()),
            'metadata_multiset_sha256': hashlib.sha256(metadata_bytes).hexdigest(),
            'accepted_primary_metadata_exact': True}
    key_bytes = json.dumps(sorted(keys), separators=(',', ':')).encode()
    result = {
        'rule': 'present_in_supplied_accepted_prediction_chronology',
        'accepted_ski_revision': source_revision, 'accepted_source_git_blobs': source_blobs,
        'cutoff_exclusive': logical_date.isoformat(),
        'preparation_sha256': hashlib.sha256(raw).hexdigest(),
        'registry_source_sha256': hashlib.sha256(module_raw).hexdigest(),
        'registry_dependency_sha256': hashlib.sha256(sources_raw).hexdigest(),
        'histories': histories, 'eligible_key_count': len(keys),
        'eligible_keys_sha256': hashlib.sha256(key_bytes).hexdigest(),
        'numeric_state_values_interpreted': False,
    }
    if witness_keys:
        result['requested_metadata_witnesses'] = [witnesses[k] for k in sorted(witnesses)]
        result['requested_absent_keys'] = [list(k) for k in sorted(witness_keys - set(witnesses))]
    return frozenset(keys), result
