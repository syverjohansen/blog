"""Prepare a bounded profile and encrypted archive; never contact the provider."""
import argparse
from datetime import datetime, timedelta, timezone
import hashlib
import http.client
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import tarfile
import tempfile

EXPIRY = datetime(2027, 4, 1, tzinfo=timezone.utc)
MAX_INPUT = 512 * 1024 * 1024
MAX_ENCRYPTED = 256 * 1024 * 1024
CHUNK = 24 * 1024 * 1024


class EntitlementConnection(http.client.HTTPSConnection):
    """Check the live clock at each HTTP request, including discovery requests."""
    def request(self, *args, **kwargs):
        if datetime.now(timezone.utc) >= EXPIRY:
            raise ValueError('Winter access window has ended')
        return super().request(*args, **kwargs)


def collect_private(profile_path, root):
    from pipelines import odds_api_collector as collector
    from pipelines import odds_api_private as api
    if datetime.now(timezone.utc) >= EXPIRY:
        raise ValueError('Winter access window has ended')
    config = json.loads(profile_path.read_text())
    collector.validate_config(config)
    client = api.Client(os.environ.get('ODDS_API_KEY'), connection_factory=EntitlementConnection)
    try:
        summary = collector.collect(client, root, config)
    except collector.CollectorInterrupted as exc:
        print('Private collector interrupted; no retry.')
        return exc.exit_code
    print(json.dumps(summary))
    return 0


def profile(adapter, now=None):
    now = now or datetime.now(timezone.utc)
    if now.tzinfo is None or now >= EXPIRY:
        raise ValueError('Winter access window is closed or clock is invalid')
    start = now.astimezone(timezone.utc).replace(hour=0, minute=0, second=0, microsecond=0)
    end = min(start + timedelta(days=7), EXPIRY)
    return {'schema': 'daehl-e.odds-private-window/v1',
            'window_start_utc': start.isoformat().replace('+00:00', 'Z'),
            'window_end_utc': end.isoformat().replace('+00:00', 'Z'),
            'max_request_attempts': 13, 'max_priced_races': 10,
            'adapter_sha256': hashlib.sha256(adapter.read_bytes()).hexdigest()}


def inventory(root):
    """Collector must have exited; only its owned, private, regular files qualify."""
    if root.is_symlink() or not root.is_dir():
        raise ValueError('Invalid capture root')
    files, total = [], 0
    for entry in [root, *sorted(root.rglob('*'))]:
        meta = entry.lstat()
        if meta.st_uid != os.getuid() or stat.S_ISLNK(meta.st_mode):
            raise ValueError('Invalid capture ownership or link')
        if stat.S_ISDIR(meta.st_mode):
            if stat.S_IMODE(meta.st_mode) != 0o700:
                raise ValueError('Invalid directory permissions')
        elif stat.S_ISREG(meta.st_mode):
            if stat.S_IMODE(meta.st_mode) != 0o600 or meta.st_nlink != 1:
                raise ValueError('Invalid capture file')
            total += meta.st_size
            if total > MAX_INPUT:
                raise ValueError('Capture size exceeds archive limit')
            files.append(entry)
            if len(files) > 2000:
                raise ValueError('Too many capture members')
        else:
            raise ValueError('Unsupported capture member')
    if not files:
        raise ValueError('No private evidence to archive')
    return files


def seal(root, destination, recipient, age='age'):
    if not re.fullmatch(r'age1[0-9a-z]{58}', recipient):
        raise ValueError('An age public recipient is required')
    files = inventory(root)
    destination.mkdir(mode=0o700, parents=False, exist_ok=False)
    try:
        with tempfile.TemporaryDirectory(prefix='odds-seal-') as scratch:
            scratch = Path(scratch)
            bundle, encrypted = scratch / 'capture.tar.gz', scratch / 'capture.age'
            with bundle.open('xb') as output:
                os.chmod(bundle, 0o600)
                with tarfile.open(fileobj=output, mode='w:gz') as archive:
                    for member in files:
                        archive.add(member, arcname=str(member.relative_to(root)), recursive=False)
            subprocess.run([age, '-r', recipient, '-o', str(encrypted), str(bundle)],
                           check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                           timeout=120, env={k: v for k, v in os.environ.items()
                                             if k not in ('ODDS_API_KEY', 'GH_TOKEN', 'GITHUB_TOKEN')})
            size = encrypted.stat().st_size
            if not 0 < size <= MAX_ENCRYPTED:
                raise ValueError('Encrypted archive size exceeds limit')
            parts, full_hash = [], hashlib.sha256()
            with encrypted.open('rb') as source:
                for ordinal in range(1, 100):
                    chunk = source.read(CHUNK)
                    if not chunk:
                        break
                    name = f'capture.age.part{ordinal:03d}'
                    with (destination / name).open('xb') as output:
                        os.chmod(destination / name, 0o600)
                        output.write(chunk)
                    full_hash.update(chunk)
                    parts.append({'file': name, 'bytes': len(chunk),
                                  'sha256': hashlib.sha256(chunk).hexdigest()})
            manifest = {'schema': 'daehl-e.encrypted-odds-archive/v1',
                        'encryption': 'age', 'bytes': size,
                        'sha256': full_hash.hexdigest(), 'parts': parts}
            with (destination / 'manifest.json').open('x') as output:
                os.chmod(destination / 'manifest.json', 0o600)
                json.dump(manifest, output, indent=2)
        return manifest
    except BaseException:
        shutil.rmtree(destination)
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest='action', required=True)
    p = commands.add_parser('profile')
    p.add_argument('--adapter', type=Path, required=True)
    p.add_argument('--output', type=Path, required=True)
    p = commands.add_parser('seal')
    p.add_argument('--root', type=Path, required=True)
    p.add_argument('--output', type=Path, required=True)
    p.add_argument('--recipient-file', type=Path, required=True)
    p = commands.add_parser('collect')
    p.add_argument('--profile', type=Path, required=True)
    p.add_argument('--store-root', type=Path, required=True)
    p.add_argument('--execute', action='store_true')
    args = parser.parse_args()
    try:
        if args.action == 'profile':
            value = profile(args.adapter)
            fd = os.open(args.output, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
            with os.fdopen(fd, 'w') as output:
                json.dump(value, output)
        elif args.action == 'seal':
            seal(args.root, args.output, args.recipient_file.read_text().strip())
        else:
            if not args.execute:
                raise ValueError('Collection requires explicit execution')
            return collect_private(args.profile, args.store_root)
    except (OSError, ValueError, subprocess.SubprocessError):
        raise SystemExit('Private odds operation failed; no retry or plaintext upload permitted.') from None


if __name__ == '__main__':
    raise SystemExit(main())
