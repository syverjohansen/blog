"""Publish only sealed biathlon outputs, with at most three genuine ref-race attempts."""
import argparse
from datetime import date
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile

BIO = 'elo/python/biathlon/polars/'
SITE = 'static/python/biathlon/excel365/'
SCHEMA = 'nordicnumbers.biathlon-publication/v1'
PROMOTION = 'nordicnumbers.biathlon-additive-promotion/v1'


def require(test, message):
    if not test:
        raise ValueError(message)


def git(root, *args, check=True, env=None):
    return subprocess.run(['git', '-C', str(root), *args], capture_output=True, check=check, env=env)


def sha(path):
    result = hashlib.sha256()
    with path.open('rb') as handle:
        for block in iter(lambda: handle.read(1024*1024), b''):
            result.update(block)
    return result.hexdigest()


def load(path):
    return json.loads(path.read_bytes())


def allowed(role, path):
    if role == 'ski-results':
        return bool(re.fullmatch(re.escape(BIO)+r'(?:ibu_identity_aliases\.csv|(?:excel365|relay/excel365)/(?:[A-Za-z0-9_-]+\.csv|rating_append_checkpoint\.json))', path))
    return role == 'blog-site' and path.startswith(SITE) and all(p not in ('', '.', '..') for p in path[len(SITE):].split('/')) and Path(path).suffix in ('.json', '.csv')


def prefixes(role):
    require(role in ('ski-results', 'blog-site'), 'Unknown publication role')
    return [BIO+'excel365', BIO+'relay/excel365', BIO+'ibu_identity_aliases.csv'] if role == 'ski-results' else [SITE.rstrip('/')]


def tree(root, revision, role):
    rows = git(root, 'ls-tree', '-r', '-z', revision, '--', *prefixes(role)).stdout.split(b'\0')
    result = {}
    for row in filter(None, rows):
        meta, name = row.split(b'\t', 1); mode, kind, oid = meta.decode().split(); path = name.decode()
        require(allowed(role, path) and mode == '100644' and kind == 'blob', 'Unexpected/nonregular publication path: '+path)
        result[path] = oid
    return result


def working(root, role):
    paths = set()
    for prefix in prefixes(role):
        target = root/prefix
        require(not target.is_symlink(), 'Symlink publication scope')
        for path in (target.rglob('*') if target.is_dir() else [target]):
            if path.is_file() or path.is_symlink():
                name = path.relative_to(root).as_posix()
                require(allowed(role, name) and not path.is_symlink(), 'Unexpected publication file: '+name)
                paths.add(name)
    return paths


def blob_oid(root, path):
    require(path.is_file() and not path.is_symlink(), 'Missing/nonregular output')
    return git(root, 'hash-object', '--no-filters', '-w', '--', str(path)).stdout.decode().strip()


def promotion_paths():
    names = {'men_scrape_update.csv', 'ladies_scrape_update.csv', 'men_chrono.csv', 'ladies_chrono.csv', 'men_chrono_elevation.csv', 'ladies_chrono_elevation.csv'}
    names |= {s+x+'.csv' for s in ('M', 'L') for x in ('', '_Individual', '_Sprint', '_Pursuit', '_Mass_Start')}
    result = {'promotion/'+p+'/'+name for p in ('individual', 'relay') for name in names}
    result |= {'promotion/relay/'+name+'_chrono.csv' for name in ('men_relay', 'ladies_relay', 'mixed_relay', 'single_mixed_relay')}
    result |= {'promotion/'+p+'/rating_append_checkpoint.json' for p in ('individual','relay')}
    return result | {'promotion/identity/ibu_identity_aliases.csv'}


def optional_team_paths():
    # The producer emits these only when the batch updates a relay aggregate.
    return {'promotion/relay/'+name+'_chrono.csv'
            for name in ('men_relay', 'ladies_relay', 'mixed_relay', 'single_mixed_relay')}


def results_targets(root, evidence, as_of):
    report_path = evidence/'report.json'; report = load(report_path)
    require(report.get('schema_version') == 'nordicnumbers.biathlon-results-update/v1' and report.get('as_of') == as_of and report.get('publication') == {'status':'disabled'}, 'Invalid original results receipt')
    proofs = [report_path]
    if report.get('status') == 'no_op':
        require(report.get('application') == {'status':'disabled', 'performed':False} and report.get('schedule_missing') == 0 and report.get('final_results_missing') == 0, 'Invalid no-op results receipt')
        return {}, proofs
    require(re.fullmatch('[0-9]{4}', report.get('season_id','')) and isinstance(report.get('race_ids'),list) and report['race_ids'] and len(set(report['race_ids'])) == len(report['race_ids']) and all(isinstance(r,str) and r for r in report['race_ids']), 'Missing/duplicate original race identity')
    require(report.get('status') == 'applied' and report.get('application') == {'status':'passed', 'performed':True}, 'Results were not successfully applied')
    for stage in ('gap_audit', 'capture_final_results', 'adapt_additive_results', 'rebuild_derived_artifacts', 'apply_promotion'):
        require(report.get('stages', {}).get(stage) == 'passed', 'Results validation stage did not pass: '+stage)
    require(report['stages'].get('build_promotion_bundle') == 'promotion_candidate', 'No validated promotion')
    bundle = evidence/'promotion_bundle'; promotion_path = bundle/'promotion_report.json'; promotion = load(promotion_path); proofs.append(promotion_path)
    require(promotion.get('schema_version') == PROMOTION and promotion.get('status') == 'promotion_candidate' and promotion.get('apply_ready') is True and promotion.get('publication') == {'status':'disabled'} and promotion.get('application') == {'status':'disabled', 'performed':False}, 'Invalid promotion receipt')
    rows = promotion.get('artifacts', [])
    names = {r['file'] for r in rows}
    require(len(rows) == len(names) and
            promotion_paths()-optional_team_paths() <= names <= promotion_paths(),
            'Incomplete/duplicate promotion inventory')
    require(promotion.get('target_count') == len(rows) == report.get('target_count') and promotion.get('race_ids') == report.get('race_ids') and promotion.get('season_id') == report.get('season_id'), 'Promotion event/season/count mismatch')
    actual = {p.relative_to(bundle).as_posix() for p in (bundle/'promotion').rglob('*') if p.is_file()}
    require(actual == names, 'Promotion contains unreceipted files')
    desired = {}
    for row in rows:
        relative = row['file']; source = bundle/relative
        require(not source.is_symlink() and source.stat().st_size == row['bytes'] and sha(source) == row['sha256'], 'Original promotion bytes changed')
        _, policy, name = relative.split('/')
        target = BIO+({'individual':'excel365/', 'relay':'relay/excel365/', 'identity':''}[policy])+name
        require(sha(root/target) == row['sha256'], 'Applied output differs from original validation')
        desired[target] = source
    return desired, proofs


def seal(root, role, source_sha, as_of, run_id, output, evidence=None, candidate=None, season=None, ski_sha=None):
    require(re.fullmatch('[0-9a-f]{40}', source_sha) and git(root, 'rev-parse', 'HEAD').stdout.decode().strip() == source_sha, 'Accepted source revision mismatch')
    date.fromisoformat(as_of)
    require(re.fullmatch('[0-9]+:[0-9]+', run_id), 'Invalid run/attempt identity')
    changed = git(root, 'diff', '--name-only', '-z', source_sha).stdout.decode().split('\0')
    require(all(allowed(role, path) for path in changed if path), 'Generation changed tracked files outside publication scope')
    before = tree(root, source_sha, role)
    if role == 'ski-results':
        desired, proofs = results_targets(root, evidence, as_of)
        # Non-target files in the original publish roots are also protected, unchanged.
        current = working(root, role)
        introduced = set(desired) - set(before)
        checkpoints = {BIO+directory+'/rating_append_checkpoint.json'
                       for directory in ('excel365', 'relay/excel365')}
        require(introduced <= checkpoints, 'Results scope introduced an unexpected target')
        require(current == set(before) | introduced, 'Results scope gained/lost unvalidated files')
        for p in current-set(desired):
            require(blob_oid(root, root/p) == before[p], 'Unvalidated results output change: '+p)
        desired = {p:root/p for p in current}
    else:
        require(candidate is not None and re.fullmatch('[0-9]{4}', season or '') and re.fullmatch('[0-9a-f]{40}', ski_sha or ''), 'Missing site source/season')
        desired = {p:root/p for p in before}
        # The existing materialization deletes this season only, not prior archives.
        for p in list(desired):
            if any(p.startswith(SITE+s+'/'+season+'/') for s in ('M', 'L')): desired[p] = None
        files = list(candidate.rglob('*'))
        require(any(p.is_file() for p in files), 'Empty validated site candidate')
        for p in files:
            require(not p.is_symlink(), 'Symlink site candidate')
            if p.is_file():
                target = SITE+p.relative_to(candidate).as_posix()
                require(allowed(role, target), 'Unexpected site candidate output')
                desired[target] = p
        proofs = []
    inventory = {}
    for p in sorted(set(before)|set(desired)):
        path = desired.get(p)
        inventory[p] = {'before':before.get(p), 'after':blob_oid(root, path) if path is not None else None, 'sha256':sha(path) if path is not None else None}
    saved = {'schema_version':SCHEMA, 'role':role, 'source_sha':source_sha, 'as_of':as_of, 'run_id':run_id, 'ski_sha':ski_sha, 'season':season,
             'inventory':inventory, 'proofs':[{'path':str(p.resolve()), 'sha256':sha(p)} for p in proofs]}
    output.write_text(json.dumps(saved, sort_keys=True)+'\n')
    return sha(output)


def rejection(reason, base):
    """Only Git's actual ref status summary; remote hook text has a remote: prefix."""
    lines = [line.rstrip() for line in reason.splitlines()]
    if any('fatal:' in line or 'error: RPC failed' in line for line in lines):
        raise RuntimeError('Transport/execution failure; publication stopped')
    for line in lines:
        if re.fullmatch(r' ! \[rejected\] +\S+ -> main \((?:fetch first|non-fast-forward)\)', line):
            return 'advance', None
        match = re.fullmatch(r" ! \[remote rejected\] +\S+ -> main \(cannot lock ref 'refs/heads/main': is at ([0-9a-f]{40}) but expected ([0-9a-f]{40})\)", line)
        if match and match[2] == base and match[1] != base:
            return 'cas', match[1]
    # Local receive-pack reports the same CAS error separately from its ref summary.
    if any(re.fullmatch(r' ! \[remote rejected\] +\S+ -> main \((?:failed to update ref|incorrect old value provided)\)', line) for line in lines):
        errors = [re.fullmatch(r"remote: error: cannot lock ref 'refs/heads/main': is at ([0-9a-f]{40}) but expected ([0-9a-f]{40})", line) for line in lines]
        errors = [match for match in errors if match]
        if len(errors) == 1 and errors[0][2] == base and errors[0][1] != base:
            return 'cas', errors[0][1]
    raise RuntimeError('Non-concurrency push failure; publication stopped')


def publish(root, receipt, receipt_sha, role, source_sha, as_of, run_id, attempts=3):
    require(1 <= attempts <= 3, 'Invalid publication retry bound')
    require(sha(receipt) == receipt_sha, 'Original publication seal changed')
    saved = load(receipt)
    require(saved.get('schema_version') == SCHEMA and all(saved.get(k) == v for k,v in {'role':role,'source_sha':source_sha,'as_of':as_of,'run_id':run_id}.items()), 'Publication binding mismatch')
    inventory = saved['inventory']; require(inventory and all(allowed(role, p) for p in inventory), 'Invalid sealed scope')
    require(git(root, 'rev-parse', 'HEAD').stdout.decode().strip() == source_sha, 'Runtime HEAD changed')
    require(tree(root, source_sha, role) == {p:r['before'] for p,r in inventory.items() if r['before'] is not None}, 'Original inventory mismatch')
    require(working(root, role) == {p for p,r in inventory.items() if r['after'] is not None}, 'Output set changed after validation')
    for proof in saved['proofs']:
        require(sha(Path(proof['path'])) == proof['sha256'], 'Original validation receipt changed')
    for p,row in inventory.items():
        if row['after'] is not None:
            require(sha(root/p) == row['sha256'] and blob_oid(root, root/p) == row['after'], 'Candidate bytes changed after validation: '+p)
    previous = observed = None
    with tempfile.TemporaryDirectory(prefix='biathlon-publication-index-') as temp:
        env = dict(os.environ, GIT_INDEX_FILE=str(Path(temp)/'index'))
        for attempt in range(1, attempts+1):
            git(root, 'fetch', '--no-tags', 'origin', 'main')
            base = git(root, 'rev-parse', 'FETCH_HEAD').stdout.decode().strip()
            if previous:
                require(base != previous and git(root, 'merge-base', '--is-ancestor', previous, base, check=False).returncode == 0, 'Remote did not advance strictly as descendant')
                if observed: require(git(root, 'merge-base', '--is-ancestor', observed, base, check=False).returncode == 0, 'Ref-CAS observed tip was rewritten')
            current = tree(root, base, role)
            require(set(current) <= set(inventory), 'Concurrent file appeared in sealed/absent output scope')
            git(root, 'read-tree', base, env=env)
            for p,row in inventory.items():
                require(current.get(p) in (row['before'], row['after']), 'Concurrent output content conflict: '+p)
                if row['after'] is None: git(root, 'update-index', '--force-remove', '--', p, env=env)
                else: git(root, 'update-index', '--add', '--cacheinfo', '100644,'+row['after']+','+p, env=env)
            tree_sha = git(root, 'write-tree', env=env).stdout.decode().strip()
            if tree_sha == git(root, 'rev-parse', base+'^{tree}').stdout.decode().strip():
                return {'status':'unchanged', 'attempts':attempt, 'sha':base, 'receipt_sha256':receipt_sha}
            head = git(root, 'commit-tree', tree_sha, '-p', base, '-m', 'Publish validated biathlon '+role+' through '+as_of).stdout.decode().strip()
            result = git(root, 'push', 'origin', head+':refs/heads/main', check=False)
            if result.returncode == 0: return {'status':'published', 'attempts':attempt, 'sha':head, 'receipt_sha256':receipt_sha}
            require(result.returncode == 1, 'Transport/push execution failed')
            _, observed = rejection(result.stderr.decode(errors='replace'), base)
            previous = base
        raise RuntimeError('Biathlon publication retry bound exhausted')


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('command', choices=('seal', 'publish'));p.add_argument('--role', choices=('ski-results','blog-site'), required=True)
    p.add_argument('--root', type=Path, required=True);p.add_argument('--source-sha', required=True);p.add_argument('--as-of', required=True);p.add_argument('--run-id', required=True)
    p.add_argument('--receipt', type=Path, required=True);p.add_argument('--receipt-sha256');p.add_argument('--evidence',type=Path);p.add_argument('--candidate',type=Path);p.add_argument('--season');p.add_argument('--ski-sha')
    p.add_argument('--github-env',type=Path);p.add_argument('--github-output',type=Path);p.add_argument('--report',type=Path)
    a=p.parse_args();root=a.root.resolve()
    if a.command=='seal':
        require(a.github_env is not None,'Missing digest handoff')
        value=seal(root,a.role,a.source_sha,a.as_of,a.run_id,a.receipt,a.evidence,a.candidate,a.season,a.ski_sha)
        with a.github_env.open('a') as handle: handle.write(('BIO_RESULTS' if a.role=='ski-results' else 'BIO_SITE')+'_PUBLICATION_SHA256='+value+'\n')
    else:
        require(a.report is not None,'Missing publication report')
        result=publish(root,a.receipt,a.receipt_sha256,a.role,a.source_sha,a.as_of,a.run_id)
        a.report.write_text(json.dumps(result,indent=2)+'\n')
        if a.github_output:
            with a.github_output.open('a') as handle:handle.write('sha='+result['sha']+'\n')
        print(json.dumps(result))

if __name__=='__main__':main()
