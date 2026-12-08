#!/usr/bin/env python3
"""Send a weekly-workflow failure alert, independent of recap calculation."""
import argparse
from datetime import datetime, timedelta, timezone
import hashlib
import html
import json
import os
from pathlib import Path
import re
import smtplib
import tempfile

from fantasyxc_roster_digest import send_digest

LABELS = {'alpine': 'Alpine', 'biathlon': 'Biathlon',
          'cross-country': 'Cross-country', 'skijump': 'Ski jumping'}
# verify_results_receipts retains the actual GitHub run conclusion, including
# unsuccessful terminal states beyond "failure". "partial" is our verified case.
RESULT_STATUSES = {'success', 'failure', 'partial', 'neutral', 'cancelled', 'skipped',
                   'timed_out', 'action_required', 'stale', 'startup_failure', None}


def message(evidence, repo, run_id, attempt, logical_date, preflight_only=False):
    if repo != 'syverjohansen/blog' or not all(re.fullmatch(r'[1-9][0-9]*', v) for v in (run_id, attempt)):
        raise ValueError('Invalid workflow context')
    url = f'https://github.com/{repo}/actions/runs/{run_id}/attempts/{attempt}'
    lines = ['The weekly recap workflow failed.', f'Logical week: {logical_date}',
             'Publication is not confirmed by this alert.', f'Workflow: {url}', '']
    if preflight_only:
        lines[0] = 'The weekly recap input preflight failed.'
        lines[2] = 'This diagnostic preflight does not generate or publish a recap.'
    collection = 'unavailable'
    try:
        paths = list(evidence.rglob('results-receipts.json'))
        if len(paths) != 1 or paths[0].is_symlink() or paths[0].stat().st_size > 128 * 1024:
            raise ValueError()
        report = json.loads(paths[0].read_text())
        if (not isinstance(report, dict)
                or report.get('schema_id') != 'nordicnumbers.weekly-recap-results/v1'
                or report.get('logical_date') != logical_date
                or not isinstance(report.get('receipts'), dict)
                or not report['receipts']):
            raise ValueError()
        entries = []
        for sport, receipt in report['receipts'].items():
            if (sport not in LABELS or not isinstance(receipt, dict)
                    or receipt.get('status') not in RESULT_STATUSES):
                raise ValueError()
            entries.append(f"{LABELS[sport]}: {receipt.get('status') or 'not completed'}")
        collection = 'complete'
        lines += ['Results verification recorded:', *entries]
    except (OSError, ValueError, KeyError, TypeError):
        lines += ['Detailed results evidence was unavailable; open the workflow for the failed stage.']
    lines += ['', 'This alert does not retry ingestion, run models or change accepted results.']
    text = '\n'.join(lines) + '\n'
    label = 'Weekly recap preflight failed' if preflight_only else 'Weekly recap workflow failed'
    return f'{label} — {logical_date}', text, '<pre>' + html.escape(text) + '</pre>', collection


def retain(path, status):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(mode='w', encoding='utf-8', dir=path.parent, delete=False) as output:
        temporary = Path(output.name)
        json.dump(status, output, indent=2)
    try:
        temporary.replace(path)
    finally:
        temporary.unlink(missing_ok=True)


def notify(*, evidence, output, repo, run_id, attempt, logical_date, address, password, preflight_only=False):
    subject, text, markup, collection = message(evidence, repo, run_id, attempt, logical_date, preflight_only)
    status = {'schema_version': 'nordicnumbers.weekly-recap-alert/v1',
              'run_id': run_id, 'attempt': attempt, 'logical_date': logical_date,
              'collection': collection, 'delivery': 'not_confirmed', 'status': 'pending',
              'attempted_at': datetime.now(timezone.utc).isoformat(),
              'body_sha256': hashlib.sha256(text.encode()).hexdigest()}
    if preflight_only:
        status['preflight_only'] = True
    try:
        retain(output, status)
    except OSError:
        print('::warning::Recap alert pending receipt could not be retained; no email attempted.')
        return 1
    try:
        send_digest(sender=address, recipient=address, password=password,
                    subject=subject, text_body=text, html_body=markup)
    except (smtplib.SMTPException, OSError, ValueError):
        status.update(status='failed', delivery='not_confirmed')
        try:
            retain(output, status)
        except OSError:
            print('::warning::Recap alert failure receipt could not be retained.')
        print('::warning::Recap failure email submission was not confirmed.')
        return 1
    status.update(status='sent', delivery='smtp_submission_confirmed')
    try:
        retain(output, status)
    except OSError:
        print('::warning::Recap failure email was submitted; final receipt is incomplete.')
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--evidence', type=Path, required=True)
    parser.add_argument('--status-output', type=Path, required=True)
    args = parser.parse_args()
    today = datetime.now(timezone.utc).date()
    monday = str(today - timedelta(days=today.weekday()))
    return notify(evidence=args.evidence, output=args.status_output,
                  repo=os.environ.get('GITHUB_REPOSITORY', ''), run_id=os.environ.get('GITHUB_RUN_ID', ''),
                  attempt=os.environ.get('GITHUB_RUN_ATTEMPT', ''), logical_date=monday,
                  address=os.environ.get('FANTASYXC_EMAIL_ADDRESS', ''),
                  password=os.environ.get('FANTASYXC_SMTP_PASSWORD', ''),
                  preflight_only=os.environ.get('RECAP_PREFLIGHT_ONLY') == 'true')


if __name__ == '__main__':
    raise SystemExit(main())
