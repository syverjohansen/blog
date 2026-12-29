"""Declared prediction-field accounting; never changes identities or ratings."""
from __future__ import annotations

import math

SCHEMA = "nordicnumbers.alpine-prediction-coverage/v1"
THRESHOLDS = {"Win": 1, "Podium": 3, "Top-5": 5, "Top-10": 10, "Top-30": 30}


def validate_field_output(document: dict, expected_ids: set[str]) -> None:
    """Validate the selected field, including probability mass for N < cutoff.

    Values are the normal writer's percentages rounded to one decimal place.
    No post-model omissions, missing-value replacement or renormalization.
    """
    headers, rows = document["headers"], document["rows"]
    index = headers.index("ID")
    ids = [str(row[index]).removesuffix(".0") for row in rows]
    if not expected_ids or set(ids) != expected_ids or len(ids) != len(expected_ids):
        raise ValueError("forecast rows differ from the declared eligible field")
    n = len(ids)
    previous = [-1.0] * n
    for column, k in THRESHOLDS.items():
        j = headers.index(column)
        values = [float(row[j]) for row in rows]
        if any(not math.isfinite(v) or not 0 <= v <= 100 for v in values):
            raise ValueError("forecast has nonfinite/out-of-range probabilities")
        if any(v < p for v, p in zip(values, previous)):
            raise ValueError("forecast probabilities are not monotone")
        if abs(sum(values) - min(k, n) * 100) > n * 0.051 + 1e-8:
            raise ValueError("probability mass does not describe the declared field")
        previous = values


def delivery_payload(quality: dict, logical_date: str, component_scope: dict | None = None) -> dict:
    """One saved payload for the existing consolidated notification channel.

    Publication success is supplied by the delivery owner after actual publish;
    creating a candidate never claims an email or live post was delivered.
    """
    events = quality["events"]
    return {
        "schema_version": SCHEMA,
        "logical_date": logical_date,
        "status": quality["status"],
        "publication_status": "not_verified",
        "publication_path": f"/race-picks/{logical_date.replace('-', '')}/",
        "probability_scope": "conditional_on_declared_eligible_field",
        "original_entries": sum(e["official_athletes"] for e in events),
        "included_entries": sum(e["modeled_athletes"] for e in events),
        "excluded_entries": sum(e["unknown_omissions"] for e in events),
        "events": events,
        "pending_sections": (component_scope or {}).get("pending_rating_events", []),
        "entry_count_scope": "acquired official fields only; unacquired sections have unknown native counts",
        "review_queue": quality["review_queue"],
        "review_queue_sha256": quality["review_queue_sha256"],
        "accepted_histories_modified": False,
    }
