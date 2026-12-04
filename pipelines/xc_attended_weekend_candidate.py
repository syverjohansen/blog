"""Versioned empirical participation candidate; no fit, quota change or data lookup.

The outer adapter must authenticate and normalize ordinary-WC meeting evidence.
This core consumes complete offered-type and participation observations, not names.
"""
from datetime import date, timedelta
import math

VERSION = 'xc-attended-ordinary-wc-empirical/v1'
TYPES = frozenset({'Distance_C','Distance_F','Sprint_C','Sprint_F','Distance_skiathlon'})

class CandidateError(ValueError):
    pass


def estimate(*, baseline_raw_q, selection_positive, fixed_event_value, target_type,
             target_meeting_id, target_meeting_start, logical_date, cutoff_date, meetings):
    """Return empirical q only for a positive selected weekend with support.

    One normalized row per past athlete/meeting: offered types are complete;
    started_any and target_started are true/false/None. None never means false.
    Target duplicates and event/native provenance are checked by the outer adapter.
    """
    if type(baseline_raw_q) not in (float,int) or not math.isfinite(baseline_raw_q) or not 0<=baseline_raw_q<=1:
        raise CandidateError('invalid baseline raw q')
    if type(selection_positive) is not bool or target_type not in TYPES:
        raise CandidateError('invalid selection flag or target type')
    if fixed_event_value is not None:
        if type(fixed_event_value) is not int or fixed_event_value not in (0,1):
            raise CandidateError('exact event mask must be integer zero or one')
        return dict(version=VERSION,raw_q=fixed_event_value,numerator=None,denominator=None,
                    method='strong_event_mask',confirmed=True,unknown_meetings=0)
    if not selection_positive:
        return dict(version=VERSION,raw_q=baseline_raw_q,numerator=None,denominator=None,
                    method='unchanged_legacy_fallback',confirmed=False,unknown_meetings=0)
    logical=date.fromisoformat(logical_date);cutoff=date.fromisoformat(cutoff_date)
    limit=min(cutoff,date.fromisoformat(target_meeting_start))
    start=logical-timedelta(days=5*365);seen=set();numerator=denominator=unknown=0
    excluded={'outside_window':0,'whole_meeting_not_attended':0,'type_not_offered':0,'current_or_incomplete_meeting':0}
    for row in meetings:
        required={'meeting_id','first_date','completed_date','offered_types','offered_types_complete','started_any','target_started'}
        if not isinstance(row,dict) or set(row)!=required:raise CandidateError('normalized meeting fieldset mismatch')
        key=row['meeting_id']
        if not isinstance(key,str) or not key or key in seen:raise CandidateError('duplicate/malformed meeting ID')
        seen.add(key)
        first=date.fromisoformat(row['first_date']);end=date.fromisoformat(row['completed_date'])
        if first>end:raise CandidateError('meeting date order invalid')
        if key==target_meeting_id or end>=limit:
            excluded['current_or_incomplete_meeting']+=1;continue
        if first<start:
            excluded['outside_window']+=1;continue
        if type(row['offered_types_complete']) is not bool:raise CandidateError('invalid completeness flag')
        if not isinstance(row['offered_types'],list) or not set(row['offered_types'])<=TYPES:
            raise CandidateError('invalid offered types')
        if not row['offered_types_complete']:
            unknown+=1;continue
        if target_type not in row['offered_types']:
            excluded['type_not_offered']+=1;continue
        for field in ('started_any','target_started'):
            if row[field] is not None and type(row[field]) is not bool:raise CandidateError('started status must be boolean or unknown')
        if row['target_started'] is True and row['started_any'] is not True:
            raise CandidateError('target start contradicts meeting attendance')
        if row['started_any'] is None:
            unknown+=1;continue
        if row['started_any'] is False:
            excluded['whole_meeting_not_attended']+=1;continue
        if row['target_started'] is None:
            unknown+=1;continue
        denominator+=1;numerator+=int(row['target_started'])
    return dict(version=VERSION,raw_q=numerator/denominator if denominator else baseline_raw_q,
                numerator=numerator,denominator=denominator,
                method='attended_opportunity_empirical' if denominator else 'no_support_unchanged_legacy_fallback',
                confirmed=False,unknown_meetings=unknown,excluded=excluded)
