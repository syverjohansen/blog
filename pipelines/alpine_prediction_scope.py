"""Localize known rating-input holds before acquiring a prediction field.

This is section eligibility, not a partial canonical rating method. Transported
normal-run holds only RESTRICT eligibility; the target rechecks its own exact
accepted ledger and model inputs. Unknown/unattributed pending remains a failure.
"""
from __future__ import annotations

import argparse
import csv
from datetime import date
import hashlib
import io
import json
from pathlib import Path
import re
import subprocess

SCHEMA = "nordicnumbers.alpine-prediction-component-scope/v1"
LEDGER = "nordicnumbers.alpine-raw-result-contexts/v1"


def require(value, message):
    if not value:
        raise ValueError(message)


def component(sex, season, reasons):
    require(sex in {"M", "L"} and type(season) is int and 1900 <= season <= 2200,
            "invalid rating component")
    require(isinstance(reasons, list) and reasons and all(isinstance(r, str) and r for r in reasons),
            "unattributed rating component hold")
    return dict(sex=sex, season=season, reasons=sorted(set(reasons)))


def normal_scope(path: Path) -> dict:
    raw = path.read_bytes()
    report = json.loads(raw)
    require(report.get("schema_version") == "nordicnumbers.alpine-results-update/v1",
            "unknown normal report schema")
    require(report.get("status") in {"candidate", "no_changes", "waiting_for_results", "identity_pending", "source_result_pending"},
            "normal result stage is not qualified for prediction admission")
    date.fromisoformat(report["as_of"])
    components, proofs = [], []
    for key in ("provider_readiness", "registry_intake"):
        if not report.get(key):
            continue
        source = (path.parent / report[key]).resolve()
        require(path.parent.resolve() in source.parents and not source.is_symlink(), "scope source escapes")
        data = source.read_bytes()
        digest = hashlib.sha256(data).hexdigest()
        require(digest == report[key+"_sha256"], "normal component source hash mismatch")
        value = json.loads(data)
        proofs.append(dict(role=key, sha256=digest))
        if key == "provider_readiness":
            require(value.get("schema_version") == "nordicnumbers.provider-result-readiness/v1"
                    and value.get("fatal") is False, "unqualified provider readiness")
            blocked = value.get("blocked_rating_components", [])
            require(bool(blocked) == bool(value.get("rating_pending")), "provider pending attribution mismatch")
            components.extend(component(r["sex"], r["season"], r["reasons"]) for r in blocked)
            require(report.get("provider_rating_pending", False) == value.get("rating_pending"), "provider pending report mismatch")
        else:
            require(value.get("schema_version") == "nordicnumbers.result-identity-intake/v1", "unknown registry report")
            canonical = value["canonical_rating"]
            blocked = canonical.get("blocked_season_sex_components", [])
            require(not canonical["withheld_events"] or blocked, "registry pending attribution missing")
            components.extend(component(sex, season, ["dependent_rating_component_pending"])
                              for season, sex in blocked)
    require(not report.get("provider_rating_pending") or any(p["role"] == "provider_readiness" for p in proofs),
            "unattributed provider pending")
    require(not report.get("canonical_rating_pending") or components, "unattributed canonical pending")
    return dict(schema_version=SCHEMA, as_of=report["as_of"],
                normal_report_sha256=hashlib.sha256(raw).hexdigest(),
                components=components, source_proofs=proofs,
                policy="hold_dependent_sections_continue_independent_fields")


def select_schedule(schedule: Path, ledger: Path, ski_root: Path,
                    logical_date: str, transported: str, output: Path) -> tuple[Path, dict]:
    target = date.fromisoformat(logical_date)
    season = target.year + (target.month >= 7)
    require(ledger.is_file() and not ledger.is_symlink(), "ledger role must be a regular file")
    raw = ledger.read_bytes()
    relative = ledger.resolve().relative_to(ski_root.resolve()).as_posix()
    require(relative == "elo/python/alpine/polars/excel365/raw_result_contexts.json", "unexpected ledger role")
    oid = subprocess.check_output(["git", "-C", str(ski_root), "rev-parse", "HEAD:"+relative], text=True).strip()
    require(hashlib.sha1(b"blob "+str(len(raw)).encode()+b"\0"+raw).hexdigest() == oid,
            "rating ledger differs from exact accepted Git bytes")
    value = json.loads(raw)
    require(value.get("schema_version") == LEDGER and isinstance(value.get("pending"), list), "rating ledger schema")
    components = [component(r["sex"], r["season"], [r["withheld_reason"]]) for r in value["pending"]]
    require(len(transported.encode()) <= 16384, "component transport exceeds bound")
    transport = json.loads(transported) if transported else None
    if transport is not None:
        require(transport.get("schema_version") == SCHEMA and isinstance(transport.get("source_proofs"), list), "unknown component scope transport")
        require(date.fromisoformat(transport["as_of"]) <= target, "future rating scope")
        require(len(transport.get("normal_report_sha256", "")) == 64, "normal scope provenance missing")
        components.extend(component(r["sex"], r["season"], r["reasons"]) for r in transport["components"])
    blocked = {r["sex"] for r in components if r["season"] <= season}
    schedule_raw = schedule.read_bytes()
    reader = csv.DictReader(io.StringIO(schedule_raw.decode("utf-8-sig")))
    columns, rows = reader.fieldnames, list(reader)
    original = [r for r in rows if any(r.get("Date") == target.strftime(fmt)
                                     for fmt in ("%m/%d/%Y", "%m/%d/%y", "%Y-%m-%d"))]
    pending = [dict(r, reason="dependent_rating_component_pending", native_field_status="not_acquired")
               for r in original if r.get("Sex") in blocked]
    kept = [r for r in original if r.get("Sex") not in blocked]
    require(all(r.get("Sex") in {"M", "L"} for r in original), "unknown scheduled sex")
    output.mkdir(parents=True, exist_ok=False)
    selected = output / "races.csv"
    with selected.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=columns)
        writer.writeheader()
        writer.writerows(kept)
    receipt = dict(schema_version=SCHEMA, logical_date=logical_date,
                   status="partial" if pending and kept else "unavailable" if pending else "complete",
                   original_scheduled_events=original, pending_rating_events=pending,
                   selected_scheduled_events=kept, rating_components=components,
                   original_schedule_sha256=hashlib.sha256(schedule_raw).hexdigest(),
                   ledger_git_oid=oid, ledger_sha256=hashlib.sha256(raw).hexdigest(),
                   transported_normal_scope=transport,
                   native_counts_for_unacquired_sections=None,
                   accepted_histories_modified=False)
    (output / "scope.json").write_text(json.dumps(receipt, indent=2, sort_keys=True)+"\n")
    return selected, receipt


def validate_scope_receipt(value: dict, logical_date: str) -> None:
    """Reconcile section omissions without asserting unacquired athlete counts."""
    target = date.fromisoformat(logical_date)
    season = target.year + (target.month >= 7)
    require(value.get("schema_version") == SCHEMA and value.get("logical_date") == logical_date
            and value.get("accepted_histories_modified") is False,
            "component receipt schema/date")
    require(re.fullmatch(r"[a-f0-9]{40}", value.get("ledger_git_oid", "")) is not None
            and all(re.fullmatch(r"[a-f0-9]{64}", value.get(key, "")) is not None
                    for key in ("ledger_sha256", "original_schedule_sha256")),
            "component source bindings missing")
    blocked = set()
    for row in value["rating_components"]:
        component(row["sex"], row["season"], row["reasons"])
        if row["season"] <= season:
            blocked.add(row["sex"])
    original = value["original_scheduled_events"]
    require(isinstance(original, list) and original, "component source schedule missing")
    require(all(r.get("Sex") in {"M", "L"} for r in original), "component source sex")
    expected_pending = [dict(r, reason="dependent_rating_component_pending", native_field_status="not_acquired")
                        for r in original if r["Sex"] in blocked]
    require(value["pending_rating_events"] == expected_pending
            and value["selected_scheduled_events"] == [r for r in original if r["Sex"] not in blocked]
            and value["native_counts_for_unacquired_sections"] is None,
            "component omission partition mismatch")
    expected_status = ("partial" if expected_pending and value["selected_scheduled_events"]
                       else "unavailable" if expected_pending else "complete")
    require(value.get("status") == expected_status, "component availability mismatch")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--normal-report", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    value = normal_scope(args.normal_report)
    raw = json.dumps(value, sort_keys=True, separators=(",", ":"))+"\n"
    require(len(raw.encode()) <= 16384, "component scope transport exceeds bound")
    args.output.write_text(raw)


if __name__ == "__main__":
    main()
