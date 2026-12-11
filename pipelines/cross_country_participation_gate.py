"""Current-run participation dependency for supported weekend publication.

Unknown countries/people are not exclusions. Official event fields supersede
announcements; budget/price validity cannot substitute for this dependency.
"""

from __future__ import annotations
import argparse
import csv
import hashlib
import io
import json
import os
import tempfile
from datetime import date, datetime, timezone
from pipelines.cross_country_native_reply import replay_public_sources
from pathlib import Path
from urllib.parse import urlparse, parse_qs


class ParticipationGateError(ValueError):
    pass


JSON_LIMIT = 4 * 1024 * 1024
SOURCE_LIMIT = 2 * 1024 * 1024
MAX_CAPTURE_BYTES = 21 * SOURCE_LIMIT


def snapshot(path, limit=JSON_LIMIT):
    with path.open("rb") as handle:
        raw = handle.read(limit + 1)
    if len(raw) > limit:
        raise ParticipationGateError("dependency snapshot exceeds cap")
    return raw, hashlib.sha256(raw).hexdigest()


def decode_document(raw):
    def pairs(items):
        out = {}
        for k, v in items:
            if k in out:
                raise ParticipationGateError("duplicate dependency JSON key")
            out[k] = v
        return out

    try:
        value = json.loads(
            raw.decode("utf-8"),
            object_pairs_hook=pairs,
            parse_constant=lambda _: (_ for _ in ()).throw(
                ParticipationGateError("nonfinite dependency JSON")
            ),
        )
    except (ValueError, UnicodeError) as exc:
        raise ParticipationGateError("invalid dependency JSON") from exc
    if type(value) is not dict:
        raise ParticipationGateError("dependency must be a JSON object")
    return value


def document(path):
    raw, digest = snapshot(path)
    return decode_document(raw), digest


def require(ok, reason):
    if not ok:
        raise ParticipationGateError(reason)


def _write_gate_receipt(output, receipt):
    output.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=output.parent, prefix=".participation-")
    try:
        with os.fdopen(fd, "w") as handle:
            json.dump(receipt, handle, indent=2)
            handle.write("\n")
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp, output)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)


def validate_participation(
    *,
    bundle_report: Path,
    roster_root: Path,
    source_schedule: Path,
    run_metadata: Path,
    output: Path,
    now=None,
    participation_only: bool = False,
    accepted_ski_repository: Path | None = None,
):
    paths = [
        bundle_report,
        run_metadata,
        source_schedule,
        roster_root / "participation-handoff.json",
    ]
    require(
        output.resolve() not in {p.resolve() for p in paths},
        "output cannot overwrite source",
    )
    require(not output.resolve().is_relative_to(roster_root.resolve()),
            'output cannot replace a roster source')
    _write_gate_receipt(output, {
        'schema_version':'nordicnumbers.cross-country-weekend-participation-gate/v1',
        'status':'blocked','public_fantasy_blocked':True,
        'errors':['validation_not_completed'],'facts':{},'inputs':{},
        'publication':{'status':'disabled'},
    })
    current = now or datetime.now(timezone.utc)
    errors = []
    facts = {}
    bindings = {}
    try:
        bundle, bindings["bundle_report"] = document(bundle_report)
        run, bindings["run_metadata"] = document(run_metadata)
        from pipelines.cross_country_source_identity_curation import validate_inspection_markers, inspection_markers, validate_inspection_announcement
        validate_inspection_markers(bundle,participation_only)
        run_mode=run.get('participation_only',False)
        require(type(run_mode) is bool and run_mode is participation_only,'run/invocation phase flag mismatch')
        require(
            bundle.get("status") == "candidate"
            and bundle.get("logical_date") == run.get("logical_date"),
            "wrong bundle/date",
        )
        events = bundle.get("events")
        require(type(events) is list and events, "no weekend event decisions")
        require(
            type(bundle.get("race_count")) is int
            and len(events) == bundle["race_count"],
            "incomplete weekend event decisions",
        )
        keys = [(e["sex"], e["race_id"]) for e in events]
        require(
            len(set(keys)) == len(keys)
            and all(
                s in ("M", "L") and type(r) is str and r.isdigit() for s, r in keys
            ),
            "invalid event identities",
        )
        allowed = {
            "official_fis_startlist",
            "announced_roster_overlay",
            "latest_season_fallback",
        }
        require(
            all(e.get("source_mode") in allowed for e in events),
            "unknown event provenance",
        )
        all_official = all(e["source_mode"] == "official_fis_startlist" for e in events)
        if all_official:
            facts = {
                "basis": "official_startlists_all_events",
                "events": len(events),
                "announcements_required": False,
                "actual_full_field_history_or_feature_coverage_certified": False,
            }
        else:
            handoff, bindings["handoff"] = document(
                roster_root / "participation-handoff.json"
            )
            require(
                handoff.get("schema_version")
                == "nordicnumbers.cross-country-participation-dependency/v1",
                "unknown participation receipt",
            )
            require(
                handoff.get("status") == ("validated_source_identity_inspection" if participation_only else "validated_current_run_evidence")
                and handoff.get("public_fantasy_blocked") is participation_only
                and handoff.get("reasons") == [],
                "roster acquisition/validation did not succeed",
            )
            require(
                handoff.get("logical_date") == run["logical_date"]
                and handoff.get("as_of") == run["roster_as_of_date"],
                "stale roster date",
            )
            captured = datetime.fromisoformat(
                handoff["facts"]["captured_at"].replace("Z", "+00:00")
            )
            start = datetime.fromisoformat(run["started_at"].replace("Z", "+00:00"))
            require(
                captured.tzinfo is not None
                and start.tzinfo is not None
                and current.tzinfo is not None,
                "timestamps require timezones",
            )
            require(
                start <= captured <= current
                and (current - captured).total_seconds() <= 86400,
                "not fresh current-run roster evidence",
            )
            fixed = {
                "feed_report": roster_root / "feed-report.json",
                "feed_items": roster_root / "evidence/fantasyxc-feed-items.json",
                "candidates": roster_root / "roster-candidates.json",
                "announced_roster": roster_root / "automated-announced-rosters.json",
                "schedule": source_schedule,
                "raw_profile": roster_root / "evidence/fantasyxc-profile.json",
            }
            sources = handoff.get("inputs")
            require(
                type(sources) is dict and set(fixed) <= set(sources),
                "missing participation subjects",
            )
            require(len(sources) <= 26, "too many captured source roles")
            raw_source_bytes = 0
            subject_lengths = {}
            consumed = {}
            for role, digest in sources.items():
                if role in fixed:
                    path = fixed[role]
                elif role.startswith("thread:") and role[7:].isdigit():
                    path = (
                        roster_root
                        / "evidence/threads"
                        / ("fantasyxc-thread-" + role[7:] + ".json")
                    )
                elif (
                    role.startswith("reply_context:")
                    and role[14:].isascii()
                    and role[14:].isdigit()
                ):
                    path = (
                        roster_root
                        / "evidence/reply-contexts"
                        / ("fantasyxc-public-" + role[14:] + ".html")
                    )
                else:
                    raise ParticipationGateError("unknown participation source role")
                require(
                    output.resolve() != path.resolve(),
                    "output cannot overwrite participation source",
                )
                require(
                    type(digest) is str and len(digest) == 64,
                    "invalid participation digest",
                )
                subject, actual = snapshot(
                    path,
                    SOURCE_LIMIT
                    if role == "raw_profile"
                    or role.startswith(("thread:", "reply_context:"))
                    else JSON_LIMIT,
                )
                require(actual == digest, "participation source bytes changed: " + role)
                bindings[role] = actual
                consumed[role] = subject
                subject_lengths[role] = len(subject)
                if role == "raw_profile" or role.startswith(
                    ("thread:", "reply_context:")
                ):
                    raw_source_bytes += len(subject)
                    require(
                        raw_source_bytes <= MAX_CAPTURE_BYTES,
                        "participation capture total byte cap",
                    )
            candidates = decode_document(consumed["candidates"])
            feed_items = decode_document(consumed["feed_items"])
            require(
                candidates.get("resolver_version") in {
                    "fantasyxc-resolver-v10", "fantasyxc-resolver-v11"
                },
                "closed-subset correction requires the current Ski resolver",
            )
            from pipelines.cross_country_source_identity_curation import (
                bindings as source_identity_bindings, replay_curations, validate_overlay,
            )
            try:
                identity_bindings = source_identity_bindings(date.fromisoformat(run["logical_date"]))
                curated_count = replay_curations(identity_bindings, candidates, feed_items,
                                                 date.fromisoformat(run['logical_date']))
                announced = decode_document(consumed['announced_roster'])
                validate_inspection_markers(handoff,participation_only)
                validate_inspection_announcement(announced,participation_only)
                eligible_keys = None
                eligibility_proof = None
                if len(announced["entries"]) != len(candidates["candidates"]):
                    # Structural partition first; actual eligibility is checked below.
                    validate_overlay(identity_bindings, candidates, announced, eligible_keys=frozenset())
                    from pipelines.cross_country_prediction_eligibility import normal_prefix_eligibility
                    eligible_keys, eligibility_proof = normal_prefix_eligibility(
                        source_schedule, roster_root.parent / "history-preparation.json",
                        date.fromisoformat(run['logical_date']),
                        source_revision=run['ski_commit'], source_repository=accepted_ski_repository)
                    require(eligibility_proof == handoff["facts"].get("prediction_history_eligibility"),
                            "independent accepted-history eligibility proof differs")
                    for gender, item in eligibility_proof["histories"].items():
                        require(bundle["input_sha256"].get(gender + "_chrono_elevation.csv") == item["runtime_sha256"],
                                "bundle uses a different eligibility history prefix")
                overlay_count = validate_overlay(identity_bindings, candidates, announced, eligible_keys=eligible_keys)
                from pipelines.cross_country_source_identity_curation import claim_partition
                partition = claim_partition(candidates, announced)
                require(not partition["true_unresolved_claims"], "unresolved target-weekend roster evidence")
                if eligible_keys is not None:
                    require(partition == handoff["facts"].get("claim_partition"), "source claim partition differs")
            except (KeyError, ValueError, TypeError) as exc:
                raise ParticipationGateError('curated identity source replay: '+str(exc)) from exc
            contexts = feed_items.get("source", {}).get("reply_contexts", [])
            require(type(contexts) is list, "invalid public reply contexts")
            context_roles = set()
            for context in contexts:
                require(
                    type(context) is dict
                    and set(context)
                    == {"status_id", "url", "sha256", "bytes", "media_type"},
                    "unknown public reply context metadata",
                )
                ident = context["status_id"]
                require(
                    type(ident) is str and ident.isascii() and ident.isdigit(),
                    "invalid public reply context identity",
                )
                role = "reply_context:" + ident
                require(
                    role not in context_roles and role in sources,
                    "duplicate/missing public reply context subject",
                )
                context_roles.add(role)
                require(
                    context["url"] == "https://x.com/FantasyXC/status/" + ident
                    and context["media_type"] == "text/html",
                    "public reply context URL/media mismatch",
                )
                require(
                    type(context["bytes"]) is int
                    and context["bytes"] == subject_lengths[role]
                    and context["sha256"] == sources[role],
                    "public reply context size/digest mismatch",
                )
            require(
                context_roles
                == {role for role in sources if role.startswith("reply_context:")},
                "unbound extra public reply context",
            )
            # Fixed, network-free consumer code. Rebuild raw source context
            # independently; never execute producer modules or trust helper green.
            replay = replay_public_sources(
                consumed,
                feed_items,
                logical_date=date.fromisoformat(run["logical_date"]),
                as_of=date.fromisoformat(run["roster_as_of_date"]),
                schedule_raw=consumed["schedule"],
            )
            coverage = (
                feed_items.get("source", {})
                .get("capture_validation", {})
                .get("unresolved_reply_terminal_status_ids")
            )
            require(
                type(coverage) is list
                and all(type(value) is str and value.isdigit() for value in coverage),
                "reply-coverage replay dependency is missing",
            )
            require(
                bundle.get("input_sha256", {}).get("automated-announced-rosters.json")
                == sources["announced_roster"],
                "bundle did not consume validated fresh roster",
            )
            require(
                all(
                    e["source_mode"] == "official_fis_startlist"
                    or (
                        e["source_mode"] == "announced_roster_overlay"
                        and e.get("announced_rosters", {}).get("available") is True
                    )
                    for e in events
                ),
                "unofficial event still uses an unqualified historical fallback",
            )
            facts = {
                "basis": "fresh_source_qualified_announcements_plus_official_precedence",
                "events": len(events),
                "country_coverage": handoff["facts"]["countries"],
                "native_source_replay": replay,
                "source_identity_claims_replayed": curated_count,
                "announced_claims_bound_to_candidates": overlay_count,
                "claim_partition": partition,
                "prediction_history_eligibility": eligibility_proof,
                "unknown_country_or_person_means_absent": False,
                "global_roster_completeness": False,
                "actual_full_field_history_or_feature_coverage_certified": False,
            }
    except (OSError, ValueError, KeyError, TypeError) as exc:
        errors.append(str(exc))
    receipt = {
        "schema_version": "nordicnumbers.cross-country-weekend-participation-gate/v1",
        "status": "blocked" if errors else "participation_dependency_validated",
        "public_fantasy_blocked": bool(errors),
        "errors": errors,
        "facts": facts,
        "inputs": bindings,
        "publication": {"status": "disabled"},
    }
    if participation_only:
        from pipelines.cross_country_source_identity_curation import inspection_markers
        receipt.update(inspection_markers())
        receipt['status']='blocked' if errors else 'participation_identity_inspection_validated'
        receipt['public_fantasy_blocked']=True
        receipt['inspection_validated']=not errors
    _write_gate_receipt(output, receipt)
    if errors:
        raise ParticipationGateError("; ".join(errors))
    return receipt


def inspect_runtime(runtime_root: Path, bundle_report: Path):
    """Read only supplied participation columns, never histories/ratings/models."""
    runtime, runtime_hash = document(runtime_root / "runtime_report.json")
    _, bundle_hash = snapshot(bundle_report)
    require(
        runtime.get("source_report_sha256") == bundle_hash,
        "runtime belongs to different bundle",
    )
    require(
        runtime.get("participation_provenance")
        == "official-event-column+per-athlete-announced-bit/v1",
        "runtime lacks explicit provenance",
    )
    outputs = runtime.get("outputs")
    require(type(outputs) is dict, "missing runtime subjects")
    schedule_raw, schedule_hash = snapshot(runtime_root / "weekends.csv")
    require(
        schedule_hash == outputs.get("weekends.csv", {}).get("sha256"),
        "runtime schedule changed",
    )
    orders = {"M": [], "L": []}
    for row in csv.DictReader(io.StringIO(schedule_raw.decode("utf-8"))):
        ids = parse_qs(urlparse(row["Startlist"]).query).get("raceid", [])
        require(
            row["Sex"] in orders and len(ids) == 1 and ids[0].isdigit(),
            "invalid runtime event",
        )
        orders[row["Sex"]].append(ids[0])
    require(
        {sex + "/" + key for sex, ids in orders.items() for key in ids}
        == set(runtime["event_modes"]),
        "runtime event order/modes differ",
    )
    require(
        all(len(ids) == len(set(ids)) for ids in orders.values()),
        "duplicate runtime event",
    )
    entries = []
    bindings = {"runtime_report": runtime_hash, "weekends.csv": schedule_hash}
    for sex, gender in (("M", "men"), ("L", "ladies")):
        name = "startlist_weekend_" + gender + ".csv"
        meta = outputs.get(name)
        require(type(meta) is dict, "missing participation CSV")
        raw, digest = snapshot(runtime_root / name, 16 * 1024 * 1024)
        require(digest == meta.get("sha256"), "participation CSV changed")
        bindings[name] = digest
        reader = csv.DictReader(io.StringIO(raw.decode("utf-8")))
        fields = reader.fieldnames or []
        require(len(fields) == len(set(fields)), "duplicate participation CSV header")
        event_keys = orders[sex]
        seen = set()
        count = 0
        for row in reader:
            require(
                None not in row and row.get("ID") and row["ID"] not in seen,
                "duplicate/malformed participation identity",
            )
            seen.add(row["ID"])
            count += 1
            events = []
            for i, event in enumerate(event_keys, 1):
                probability = row.get(f"Race{i}_Prob")
                official = row.get(f"Race{i}_Official")
                announced = row.get(f"Race{i}_Announced")
                require(
                    official in ("true", "false") and announced in ("true", "false"),
                    "invalid participation flags",
                )
                require(
                    not (official == announced == "true"),
                    "conflicting participation flags",
                )
                known = official == "true" or announced == "true"
                require(
                    probability in ("0", "1") if known else probability == "",
                    "invalid known/unknown participation value",
                )
                events.append(
                    {
                        "race_id": event,
                        "probability": int(probability) if known else None,
                        "official": official == "true",
                        "announced": announced == "true",
                    }
                )
            entries.append(
                {
                    "sex": sex,
                    "canonical_athlete_id": row["ID"],
                    "name": row.get("Skier"),
                    "events": events,
                    "known_races": sum(e["probability"] == 1 for e in events),
                    "unknown_races": sum(e["probability"] is None for e in events),
                }
            )
        require(
            type(meta.get("rows")) is int and count == meta["rows"],
            "participation CSV row count changed",
        )
    return {
        "schema_version": "nordicnumbers.cross-country-pre-model-participation/v1",
        "inputs": bindings,
        "athletes": entries,
        "model_calls": 0,
        "unknown_race_counts_are_estimates": True,
        "publication": {"status": "disabled"},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for flag in (
        "bundle-report",
        "roster-root",
        "source-schedule",
        "run-metadata",
        "output",
    ):
        parser.add_argument("--" + flag, required=True, type=Path)
    parser.add_argument("--runtime-root", type=Path)
    parser.add_argument("--accepted-ski-repository", type=Path)
    parser.add_argument("--participation-only",action="store_true")
    parser.add_argument("--inspect-source-bundle",action="store_true")
    args = parser.parse_args()
    values = vars(args)
    runtime_root = values.pop("runtime_root")
    source_inspection=values.pop('inspect_source_bundle')
    if source_inspection:
        destination=values['output'].resolve()
        require(not any(destination==root or root in destination.parents for root in [values['bundle_report'].resolve().parent,values['roster_root'].resolve()]),'inspection output cannot replace source directories')
        require(destination not in {values['run_metadata'].resolve(),values['source_schedule'].resolve()},'inspection output cannot replace inputs')
        _write_gate_receipt(values['output'],{'status':'blocked','public_fantasy_blocked':True,'errors':['inspection_not_completed'],'publication':{'status':'disabled'}})
        require(values['participation_only'] is True and runtime_root is None,'source-mask inspection requires source-only mode')
        result=validate_participation(**{**values,'output':values['output'].with_suffix('.gate.json')})
        from pipelines.cross_country_weekend_consumer import inspect_source_participation_bundle
        result=inspect_source_participation_bundle(values['bundle_report'].parent,date.fromisoformat(document(values['run_metadata'])[0]['logical_date']))
        _write_gate_receipt(values['output'],result)
    elif runtime_root is None:
        result = validate_participation(**values)
    else:
        destination = values["output"].resolve()
        protected = [
            values["bundle_report"].resolve().parent,
            values["roster_root"].resolve(),
            runtime_root.resolve(),
        ]
        require(
            not any(
                destination == path or path in destination.parents for path in protected
            ),
            "inspection output cannot overwrite source directories",
        )
        require(
            destination
            not in {
                values["run_metadata"].resolve(),
                values["source_schedule"].resolve(),
            },
            "inspection output cannot overwrite source inputs",
        )
        # Validate dependency again, then write inspection only after all masks pass.
        result = validate_participation(
            **{**values, "output": values["output"].with_suffix(".gate.json")}
        )
        result = inspect_runtime(runtime_root, values["bundle_report"])
        require(
            values["output"].resolve().parent != runtime_root.resolve(),
            "inspection output cannot overwrite runtime",
        )
        values["output"].write_text(json.dumps(result, indent=2) + "\n")
    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
