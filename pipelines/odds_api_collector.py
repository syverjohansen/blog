"""Manual, finite-window private collector. No scheduler, public output or name joins."""
from __future__ import annotations

import argparse
from datetime import datetime, timedelta, timezone
import hashlib
import json
import os
from pathlib import Path
import stat
import sys
from urllib.parse import urlsplit
import uuid

from pipelines import odds_api_private as api

ADAPTER_SHA256 = "dc4e5f23c53df0f10eb9e1256b958df204c05e3476daf4717f95b30e35ba8b2b"
CONFIG_SCHEMA = "daehl-e.odds-private-window/v1"
MATCH_SCHEMA = "daehl-e.odds-explicit-matches/v1"
PROFILE = Path(__file__).parent / "resources/odds_api/next-week-20261207.json"


class CollectorInterrupted(api.CaptureError):
    """Sanitized manual abort, retaining process exit semantics and durability."""

    def __init__(self, exit_code, *, failure_durable):
        super().__init__("collector interrupted; no retry", failure_durable=failure_durable)
        self.exit_code = exit_code


def digest(value):
    return isinstance(value, str) and len(value) == 64 and all(c in "0123456789abcdef" for c in value)


def validate_config(config):
    if not isinstance(config, dict) or set(config) != {
            "schema", "window_start_utc", "window_end_utc", "max_request_attempts",
            "max_priced_races", "adapter_sha256"} or config["schema"] != CONFIG_SCHEMA:
        raise api.CaptureError("collector configuration fieldset mismatch")
    start, end = (api.instant(config[k]) for k in ("window_start_utc", "window_end_utc"))
    if start.utcoffset() != timedelta(0) or end.utcoffset() != timedelta(0) or not timedelta(0) < end - start <= timedelta(days=7):
        raise api.CaptureError("collector requires a positive UTC window of at most seven days")
    if type(config["max_request_attempts"]) is not int or not 3 <= config["max_request_attempts"] <= 13:
        raise api.CaptureError("collector request budget must be three to thirteen")
    if type(config["max_priced_races"]) is not int or not 0 <= config["max_priced_races"] <= 10:
        raise api.CaptureError("collector race budget must be zero to ten")
    if config["adapter_sha256"] != ADAPTER_SHA256 or hashlib.sha256(Path(api.__file__).read_bytes()).hexdigest() != ADAPTER_SHA256:
        raise api.CaptureError("collector requires the exact reviewed adapter")
    return start, end


def validate_matches(plan):
    """Check explicit evidence declarations; never turn a name into a binding.

    Digest syntax is not independent approval of the underlying evidence.
    Later comparison/import needs the actual human-reviewed source receipts.
    """
    if plan is None:
        return {}
    if not isinstance(plan, dict) or set(plan) != {"schema", "events"} or plan["schema"] != MATCH_SCHEMA or not isinstance(plan["events"], list):
        raise api.CaptureError("explicit match-plan fieldset mismatch")
    result = {}
    for row in plan["events"]:
        if not isinstance(row, dict) or set(row) != {"binding", "source_event_identity"}:
            raise api.CaptureError("match plan requires source event identity evidence")
        b, source = row["binding"], row["source_event_identity"]
        if not isinstance(b, dict):
            raise api.CaptureError("invalid explicit event binding")
        api.binding_for(b, b)  # Reuse reviewed closed IDs/metadata/digest checks.
        if (not isinstance(b["provider_outright_id"], str)
                or api.native_id(b["provider_outright_id"]) != b["provider_outright_id"]
                or b["kind"] != "race" or b["gender"] not in {"men", "women"}
                or not isinstance(b["discipline"], str) or not b["discipline"]):
            raise api.CaptureError("invalid explicit provider route identity")
        if not isinstance(source, dict) or set(source) != {
                "namespace", "event_id", "stage", "canonical_event_id", "source_url", "evidence_sha256"}:
            raise api.CaptureError("source event evidence fieldset mismatch")
        namespace = "FIS:CC" if b["sport"] == "cross-country" else "IBU"
        hosts = {"www.fis-ski.com", "fis-ski.com"} if namespace == "FIS:CC" else {
            "www.biathlonworld.com", "biathlonworld.com", "biathlonresults.com",
            "www.biathlonresults.com", "ibu.blob.core.windows.net"}
        if not isinstance(source["source_url"], str):
            raise api.CaptureError("source event URL missing")
        url = urlsplit(source["source_url"])
        if (source["namespace"] != namespace or not isinstance(source["event_id"], str) or not source["event_id"]
                or source["stage"] != "final" or source["canonical_event_id"] != b["canonical_event_id"]
                or not digest(source["evidence_sha256"]) or url.scheme != "https" or url.hostname not in hosts
                or url.username is not None or url.password is not None):
            raise api.CaptureError("source-qualified final-event evidence is required")
        pid = b["provider_outright_id"]
        if pid in result:
            raise api.CaptureError("duplicate explicit provider event binding")
        result[pid] = row
    return result


def _read_private_json(directory, filename):
    directory.validate()
    fd = os.open(filename, os.O_RDONLY | os.O_NOFOLLOW, dir_fd=directory.fd)
    with os.fdopen(fd, "rb") as stream:
        info = os.fstat(stream.fileno())
        if not stat.S_ISREG(info.st_mode) or info.st_uid != os.getuid() or stat.S_IMODE(info.st_mode) != 0o600:
            raise api.CaptureError("invalid private snapshot file metadata")
        raw = stream.read(api.MAX_BYTES + 1)
    directory.validate()
    if len(raw) > api.MAX_BYTES:
        raise api.CaptureError("private snapshot size bound exceeded")
    return json.loads(raw), raw


def _load_capture(step_root, capture_id):
    if not isinstance(capture_id, str) or Path(capture_id).name != capture_id:
        raise api.CaptureError("invalid capture ID")
    with api.PrivateDirectory.open(step_root / capture_id) as directory:
        snapshot, raw = _read_private_json(directory, "snapshot.json")
        outcome, _ = _read_private_json(directory, "outcome.json")
    if snapshot["capture_id"] != capture_id or outcome["status"] != "captured_private" or outcome["snapshot_sha256"] != hashlib.sha256(raw).hexdigest():
        raise api.CaptureError("private capture receipt mismatch")
    return snapshot


def collect(client, store_root, config, *, match_plan=None, now=None):
    start, end = validate_config(config)
    matches = validate_matches(match_plan)
    client.reject_secret(api.canonical({"configuration": config, "match_plan": match_plan}))
    clock = datetime.now(timezone.utc) if now is None else now
    if not isinstance(clock, datetime) or clock.tzinfo is None:
        raise api.CaptureError("collector requires an aware current clock")
    clock = clock.astimezone(timezone.utc)
    if clock >= end:
        raise api.CaptureError("collector window has already closed")
    run_id = "collector-" + clock.strftime("%Y%m%dT%H%M%S") + "-" + uuid.uuid4().hex
    charged = 0
    active_step = None
    completed_steps = 0
    with api.PrivateDirectory.open(store_root, create=True) as parent:
        with parent.child(run_id) as directory:
            try:
                api.write_private(directory, "plan.json", api.canonical({
                    "schema": "daehl-e.odds-private-collector-run/v1", "run_id": run_id,
                    "created_at": api.utc_now(), "configuration": config,
                    "collector_code_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
                    "configuration_sha256": hashlib.sha256(api.canonical(config)).hexdigest(),
                    "match_plan_sha256": hashlib.sha256(api.canonical(match_plan)).hexdigest() if match_plan else None,
                    "time_authority": "producer_clock", "comparison_ready": False,
                    "request_budget": config["max_request_attempts"], "retry": False}))

                def read(action, **kwargs):
                    nonlocal charged, active_step, completed_steps
                    if charged >= config["max_request_attempts"]:
                        raise api.CaptureError("collector request budget exhausted")
                    charged += 1  # Conservative: failed preflight still consumes a slot.
                    step = "step-%04d" % charged
                    active_step = step
                    api.write_private(directory, step + "-plan.json", api.canonical({
                        "action": action, "arguments": kwargs, "request_slot": charged,
                        "created_at": api.utc_now(), "retry": False}))
                    with directory.child(step) as step_dir:
                        result = api.capture(client, step_dir.path, action, **kwargs)
                        snapshot = _load_capture(step_dir.path, result["capture_id"])
                    api.write_private(directory, step + "-outcome.json", api.canonical({
                        "status": "captured_private", "capture_id": result["capture_id"],
                        "capture_parent": step, "received_at": snapshot["transport"]["received_at"]}))
                    completed_steps += 1
                    active_step = None
                    return snapshot

                selected = read("selected-bookmakers")["normalized"]["provider_selected_bookmakers"]
                books = selected.get("bookmakers")
                if not isinstance(books, list) or type(selected.get("count")) is not int or selected["count"] != len(books):
                    raise api.CaptureError("selected bookmaker contract needs operator inspection")
                api.request_spec("odds", outright_id="1", bookmakers=books)
                events, held = [], []
                discovered_ids = set()
                for sport in ("cross-country", "biathlon"):
                    listing = read("list", sport=sport, status="pending,live")["normalized"]["events"]
                    for event in listing:
                        event_id = event["provider_outright_id"]
                        if event_id in discovered_ids:
                            raise api.CaptureError("duplicate discovered provider event ID")
                        discovered_ids.add(event_id)
                        date = api.instant(event["date"])
                        if not start <= date < end:
                            continue
                        reason = ("not_pending" if event["status"] != "pending" else
                                  "already_started_by_collector_clock" if date <= clock else
                                  "no_current_priced_bookmaker_in_listing" if not event["provider_bookmaker_count"] else None)
                        if reason:
                            held.append({"event": event, "reason": reason})
                        else:
                            events.append(event)
                if len({e["provider_outright_id"] for e in events}) != len(events):
                    raise api.CaptureError("duplicate selected provider event ID")
                events.sort(key=lambda e: (api.instant(e["date"]), e["sport"], e["provider_outright_id"]))
                captures = []
                for event in events:
                    price_clock = datetime.now(timezone.utc) if now is None else now
                    if api.instant(event["date"]) <= price_clock:
                        held.append({"event": event, "reason": "started_before_price_request"})
                        continue
                    if len(captures) >= config["max_priced_races"] or charged >= config["max_request_attempts"]:
                        held.append({"event": event, "reason": "finite_budget_not_collected"})
                        continue
                    evidence = matches.get(event["provider_outright_id"])
                    binding = evidence["binding"] if evidence else None
                    if binding:
                        api.binding_for(event, binding)
                    snapshot = read("odds", outright_id=event["provider_outright_id"], bookmakers=books, bindings=binding)
                    n = snapshot["normalized"]
                    if any(n["event"][k] != event[k] for k in ("provider_outright_id", "sport", "date", "kind", "gender", "discipline", "status")):
                        raise api.CaptureError("price response changed from fresh listing context")
                    rows = n["observations"]
                    counts = {market: sum(r["market"] == market for r in rows) for market in sorted(api.MARKETS)}
                    captures.append({"event": event, "capture_id": snapshot["capture_id"],
                        "observations_by_market": counts,
                        "unmapped_provider_participants": len({r["provider_participant_id"] for r in rows if r["canonical_athlete_id"] is None}),
                        "source_event_identity": evidence["source_event_identity"] if evidence else None,
                        "matching_authority": "explicit_supplied_evidence_not_independent_approval" if evidence else "unmatched",
                        "field_completeness": "unknown", "comparison_ready": False})
                summary = {"run_id": run_id, "status": "collected_private",
                    "request_attempts_charged": charged, "race_responses_captured": len(captures),
                    "priced_races_captured": sum(any(c["observations_by_market"].values()) for c in captures),
                    "held_races": len(held), "comparison_ready": False}
                api.write_private(directory, "outcome.json", api.canonical({**summary,
                    "captures": captures, "held": held, "completed_at": api.utc_now(),
                    "raw_tables_public": False, "model_probabilities_loaded": False}))
                return summary
            except (KeyboardInterrupt, SystemExit) as exc:
                # Child may have sent a request or retained bytes before aborting.
                # Never infer child success or request absence from missing outcome.
                exit_code = (130 if isinstance(exc, KeyboardInterrupt) else
                             exc.code if type(exc.code) is int else 0 if exc.code is None else 1)
                terminal = {
                    "status": "interrupted_no_retry", "reason": "manual_collector_interrupted",
                    "request_attempts_charged": charged, "completed_step_receipts": completed_steps,
                    "active_step": active_step,
                    "active_child_request_retention": "unknown_may_have_requested_or_retained" if active_step else "no_active_child",
                    "exit_code": exit_code, "completed_at": api.utc_now(), "retry": False,
                    "uncatchable_termination_covered": False}
                durable = False
                for filename in ("failure.json", "outcome.json"):
                    try:
                        api.write_private(directory, filename, api.canonical(terminal))
                        durable = True
                    except (api.CaptureError, OSError):
                        pass
                raise CollectorInterrupted(exit_code, failure_durable=durable) from None
            except (api.CaptureError, OSError, ValueError, KeyError, TypeError):
                try:
                    api.write_private(directory, "failure.json", api.canonical({
                        "status": "failed_no_retry", "request_attempts_charged": charged,
                        "reason": "private_collector_failed", "completed_at": api.utc_now()}))
                except (api.CaptureError, OSError):
                    raise api.CaptureError("collector failure outcome is undurable; no retry", failure_durable=False) from None
                raise api.CaptureError("collector failed; private failure outcome recorded; no retry", failure_durable=True) from None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--profile", type=Path, default=PROFILE)
    parser.add_argument("--match-plan", type=Path)
    parser.add_argument("--store-root", type=Path, required=True)
    parser.add_argument("--execute", action="store_true", help="explicit manual network opt-in")
    args = parser.parse_args()
    if not args.execute:
        print("Manual collector requires --execute; no key read or request made.", file=sys.stderr)
        return 2
    try:
        config = json.loads(args.profile.read_text())
        matches = json.loads(args.match_plan.read_text()) if args.match_plan else None
        validate_config(config); validate_matches(matches)
        summary = collect(api.Client.from_env(), args.store_root, config, match_plan=matches)
        print(json.dumps(summary))  # Counts/IDs of the collector run only, never quotes.
        return 0
    except CollectorInterrupted as exc:
        durability = "private terminal receipt recorded" if exc.failure_durable else "terminal receipt undurable"
        print("Private collector interrupted; " + durability + "; no retry.", file=sys.stderr)
        return exc.exit_code
    except (api.CaptureError, OSError, ValueError, KeyError, TypeError) as exc:
        message = "Private collector failed; failure outcome undurable." if isinstance(exc, api.CaptureError) and exc.failure_durable is False else "Private collector failed; inspect private run receipts where available."
        print(message + " No retry.", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
