"""Describe already-consumed roster facts; never admit inputs or run a model.

The sport/format matrix is documentary, not an approval registry. Runtime
admission remains in each normal controller's independently validated contract.
"""
from __future__ import annotations


def consumed_roster(members):
    """XC normal mask semantics: source flags, not probability-derived DNS.

    Every supplied mask entry remains visible, including official nonstarters
    and unknown history-projected participants. No completeness claim is inferred
    from the number of rows. Only an all-official event is an official field.
    """
    ids = set()
    counts = dict(official=0, announced=0, unknown=0, known_starters=0,
                  known_nonstarters=0)
    for member in members:
        ident = member.get('id')
        if not isinstance(ident, str) or not ident or ident in ids:
            raise ValueError('duplicate or missing consumed roster identity')
        ids.add(ident)
        official, announced = member.get('official'), member.get('announced')
        if type(official) is not bool or type(announced) is not bool or (official and announced):
            raise ValueError('invalid consumed source flags')
        value = member.get('probability')
        if official or announced:
            if type(value) is not int or value not in (0, 1):
                raise ValueError('known participation needs literal 0 or 1')
            counts['known_starters' if value == 1 else 'known_nonstarters'] += 1
            counts['official' if official else 'announced'] += 1
        else:
            if value is not None:
                raise ValueError('unknown participation cannot be invented or zeroed')
            counts['unknown'] += 1
    all_official = bool(members) and counts['official'] == len(members)
    return {
        'schema_version': 'nordicnumbers.consumed-roster-observation/v1',
        'list_state': 'present' if all_official else ('partial' if counts['official'] or counts['announced'] else 'missing'),
        'official_source': all_official,
        'pool_rows': len(members),
        'counts': counts,
        'coverage': 'consumed conditional candidate pool; not a complete entries certificate',
        'source_basis': 'official' if all_official else 'qualified_announced_projected',
        'participation_note': 'unknown is not DNS; place probabilities remain conditional on the simulated pool',
        'refresh_policy': 're-admit a newer source before a new unsealed forecast; never overwrite an accepted first forecast',
    }
