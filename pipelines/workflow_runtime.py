"""Fail early on tool/import defects, before reading inputs or calculating.

Entrypoints used here must implement argparse's side-effect-free --help path.
This is a runtime check, never an event/data readiness or publication decision.
"""
from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


class RuntimeDefect(RuntimeError):
    pass


def run_check(command: list[str], *, cwd: Path | None = None) -> str:
    env = os.environ.copy()
    env.pop('PYTHONPATH', None)
    try:
        result = subprocess.run(command, cwd=cwd, env=env, text=True,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                timeout=30, check=False)
    except (OSError, subprocess.TimeoutExpired) as exc:
        raise RuntimeDefect(f'cannot execute {command[0]}: {exc}') from exc
    if result.returncode:
        raise RuntimeDefect(f'{command} exited {result.returncode}: {result.stdout[-8192:]}')
    return result.stdout


def preflight(*, hugo_version: str | None = None,
              entrypoints: list[Path] = ()) -> dict:
    checks = []
    if hugo_version:
        hugo = shutil.which('hugo')
        if not hugo:
            raise RuntimeDefect('missing required executable: hugo')
        version = run_check([hugo, 'version']).strip()
        if not re.search(r'\bv' + re.escape(hugo_version) + r'(?:-[0-9a-f]{7,40})?\+extended\b', version):
            raise RuntimeDefect(f'expected Hugo {hugo_version} extended, got {version}')
        checks.append({'kind': 'executable', 'name': 'hugo', 'version': version})
    for entrypoint in entrypoints:
        entrypoint = entrypoint.resolve(strict=True)
        output = run_check([sys.executable, str(entrypoint), '--help'], cwd=entrypoint.parent)
        if 'usage:' not in output.lower():
            raise RuntimeDefect(f'entrypoint did not expose argparse help: {entrypoint}')
        checks.append({'kind': 'python_entrypoint', 'path': str(entrypoint), 'status': 'passed'})
    if not checks:
        raise RuntimeDefect('at least one runtime check is required')
    return {'schema_version': 'nordicnumbers.workflow-runtime/v1',
            'status': 'passed', 'stage': 'runtime_preflight', 'checks': checks}


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--hugo-version')
    parser.add_argument('--python-entrypoint', type=Path, action='append', default=[])
    parser.add_argument('--report', type=Path, required=True)
    args = parser.parse_args(argv)
    try:
        report = preflight(hugo_version=args.hugo_version, entrypoints=args.python_entrypoint)
    except (RuntimeDefect, OSError) as exc:
        report = {'schema_version': 'nordicnumbers.workflow-runtime/v1',
                  'status': 'failed', 'stage': 'runtime_preflight',
                  'failure_class': 'runtime_defect', 'error_code': 'required_runtime_unavailable',
                  'error': str(exc)}
    args.report.parent.mkdir(parents=True, exist_ok=True)
    args.report.write_text(json.dumps(report, indent=2, sort_keys=True) + '\n')
    print(json.dumps(report, sort_keys=True))
    return 0 if report['status'] == 'passed' else 1


if __name__ == '__main__':
    raise SystemExit(main())
