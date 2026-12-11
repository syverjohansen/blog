"""Early operational hold for pursuit forecasts lacking starting-gap semantics."""
from datetime import date, datetime, timedelta
import csv
import hashlib
from pathlib import Path


def source_date(value):
    for pattern in ("%m/%d/%Y", "%m/%d/%y", "%Y-%m-%d"):
        try:
            return datetime.strptime(value.strip(), pattern).date()
        except ValueError:
            pass
    raise ValueError(f"Unsupported schedule date: {value!r}")


def classify_target(rows, *, target):
    """Keep the existing whole-date scope; never invent a gap-to-points mapping."""
    selected = [row for row in rows if source_date(row["Date"]) == target]
    blocked = [dict(row) for row in selected
               if " ".join(row.get("RaceType", "").split()).casefold() == "pursuit"]
    return {"status": "unsupported_pursuit_starting_gaps" if blocked else "ready",
            "logical_date": target.isoformat(), "selected_events": selected,
            "unsupported_events": blocked, "has_work": bool(selected) and not blocked,
            "publication": {"status": "disabled"},
            "reason": ("The production point-score model does not consume current pursuit starting gaps; "
                       "no finishing-probability forecast is issued for this selected date.") if blocked else None}


def select_and_classify(schedule, *, requested="", today, repository_root):
    raw = Path(schedule).read_bytes()
    import io
    rows = list(csv.DictReader(io.StringIO(raw.decode("utf-8-sig"))))
    available = sorted({source_date(row["Date"]) for row in rows})
    if requested:
        target = date.fromisoformat(requested)
        if target not in available:
            raise ValueError(f"No Biathlon race is scheduled for {target}")
    else:
        candidates = [d for d in available if today <= d <= today + timedelta(days=2)]
        unpublished = [d for d in candidates if not (Path(repository_root) /
            f"race-picks/fragments/{d.strftime('%Y%m%d')}/biathlon.md").is_file()]
        target = unpublished[0] if unpublished else None
    report = classify_target(rows, target=target) if target else {
        "status": "no_work", "logical_date": None, "has_work": False,
        "selected_events": [], "unsupported_events": [], "publication": {"status": "disabled"}}
    return {"schema_version": "nordicnumbers.biathlon-pursuit-readiness/v1",
            "schedule_sha256": hashlib.sha256(raw).hexdigest(), **report}
