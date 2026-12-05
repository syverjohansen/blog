"""Reconstruct usable NC fields from consumed acquisition/identity evidence only.

No histories, identity guesses, ratings, model execution or external services.
"""
from __future__ import annotations

import csv
import hashlib
import io
import json
from collections import Counter, defaultdict
from pathlib import Path

SCHEMA = "nordicnumbers.nordic-combined-startlist-normalization/v2"
SOURCE_FILES = {
    "acquired": "source-evidence/acquired-startlists.csv",
    "acquisition": "source-evidence/acquisition-report.json",
    "mapped": "mapped_startlists.csv",
    "unresolved": "unresolved_identities.csv",
}
SAVED_FILES = {role: f"reports/startlist-evidence/{Path(name).name}" for role, name in SOURCE_FILES.items()}
OFFICIAL_FIELDS = {
    "logical_date", "sex", "event_kind", "race", "city", "country", "distance", "race_type",
    "source_order", "team_name", "team_nation", "member_order", "fis_competitor_id", "fis_code",
    "name", "birth_year", "nation", "source_url", "source_sha256",
}
MAPPED_FIELDS = {"canonical_athlete_id", "canonical_name", "canonical_nation", "canonical_sex", "identity_match_method"}


class FieldEvidenceError(ValueError):
    pass


def _csv(data, required):
    reader = csv.DictReader(io.StringIO(data.decode("utf-8-sig"), newline=""))
    fields = reader.fieldnames or []
    if len(set(fields)) != len(fields) or not required <= set(fields):
        raise FieldEvidenceError("invalid source CSV header")
    rows = list(reader)
    if any(None in row or any(value is None for value in row.values()) for row in rows):
        raise FieldEvidenceError("invalid source CSV row width")
    return fields, rows


def load_sources(report, *, root: Path, bindings=None):
    """Hash and parse the same snapshots; saved bindings are mandatory at publication."""
    if report.get("schema_version") != SCHEMA:
        raise FieldEvidenceError("normalization requires the v2 source-evidence contract")
    specs = report.get("source_evidence")
    if not isinstance(specs, dict) or set(specs) != set(SOURCE_FILES):
        raise FieldEvidenceError("normalization source evidence is incomplete")
    if bindings is not None:
        if not isinstance(bindings, list) or len(bindings) != len(SOURCE_FILES):
            raise FieldEvidenceError("saved source bindings are incomplete")
        saved = {item.get("role"): item for item in bindings if isinstance(item, dict)}
        if set(saved) != set(SOURCE_FILES):
            raise FieldEvidenceError("saved source roles differ")
    else:
        saved = None
    root = root.resolve()
    snapshots = {}
    for role, filename in SOURCE_FILES.items():
        spec = specs[role]
        if not isinstance(spec, dict) or set(spec) != {"file", "bytes", "sha256"} or spec["file"] != filename:
            raise FieldEvidenceError("source locator differs from the closed role")
        binding = saved[role] if saved is not None else spec
        relative = SAVED_FILES[role] if saved is not None else filename
        if binding.get("file") != relative:
            raise FieldEvidenceError("saved source locator differs")
        path = root / relative
        if path.is_symlink() or not path.is_file() or root not in path.resolve().parents:
            raise FieldEvidenceError("source path is missing or outside the evidence root")
        data = path.read_bytes()
        digest = hashlib.sha256(data).hexdigest()
        for item in (spec, binding):
            if type(item.get("bytes")) is not int or item["bytes"] != len(data) or item.get("sha256") != digest:
                raise FieldEvidenceError("consumed source bytes differ from their binding")
        snapshots[role] = data
    return snapshots


def category(row):
    sex, kind = row["sex"], row["event_kind"]
    if sex == "Mixed":
        if kind == "individual":
            raise FieldEvidenceError("mixed individual field is unsupported")
        return "mixed_team_sprint" if kind == "team_sprint" else "mixed_team"
    label = "men" if sex == "M" else "ladies"
    return label if kind == "individual" else f"{label}_{kind}"


def event(row):
    return row["sex"], row["event_kind"], row["race"]


def native(row):
    return (*event(row), row["fis_competitor_id"])


def team(row):
    return (*event(row), row["team_nation"], row["team_name"])


def verify_sources(report, snapshots):
    """Re-derive every coverage/omission and candidate identity from the raw partition."""
    fields, official = _csv(snapshots["acquired"], OFFICIAL_FIELDS)
    acquisition = json.loads(snapshots["acquisition"])
    digest = hashlib.sha256(snapshots["acquired"]).hexdigest()
    if (acquisition.get("schema_version") != "nordicnumbers.nordic-combined-startlist-acquisition/v1"
            or acquisition.get("logical_date") != report.get("logical_date")
            or acquisition.get("status") != "ready" or acquisition.get("prediction_eligible") is not True
            or acquisition.get("startlists_sha256") != digest or report.get("input_sha256") != digest):
        raise FieldEvidenceError("official acquisition evidence differs")
    if not official:
        raise FieldEvidenceError("official field is empty")
    by_native, teams, event_rows = {}, defaultdict(list), defaultdict(list)
    identity_facts = {}
    for row in official:
        if (row["logical_date"] != report["logical_date"] or row["sex"] not in {"M", "L", "Mixed"}
                or row["event_kind"] not in {"individual", "team", "team_sprint"}
                or any(not row[k].isascii() or not row[k].isdigit() or int(row[k]) < 1
                       for k in ("race", "fis_competitor_id", "source_order"))
                or row["fis_code"] and (not row["fis_code"].isascii() or not row["fis_code"].isdigit() or int(row["fis_code"]) < 1)
                or not row["name"]):
            raise FieldEvidenceError("official row lacks qualified event/native identity")
        category(row)
        key = native(row)
        if key in by_native:
            raise FieldEvidenceError("duplicate official native/event membership")
        by_native[key] = row
        facts_key = row["sex"], row["fis_competitor_id"]
        facts = row["fis_code"], row["name"], row["nation"]
        if facts_key in identity_facts and identity_facts[facts_key] != facts:
            raise FieldEvidenceError("official native identity facts conflict")
        identity_facts[facts_key] = facts
        event_rows[event(row)].append(row)
        if row["event_kind"] != "individual":
            if not row["team_name"] or not row["team_nation"]:
                raise FieldEvidenceError("official team identity is incomplete")
            teams[team(row)].append(row)
        elif row["member_order"]:
            raise FieldEvidenceError("individual has a team member order")
    for key, members in teams.items():
        allowed = {2} if key[1] == "team_sprint" else {3, 4}
        if len(members) not in allowed or sorted(int(r["member_order"]) for r in members) != list(range(1, len(members) + 1)):
            raise FieldEvidenceError("official team membership is invalid")
    _, mapped = _csv(snapshots["mapped"], set(fields) | MAPPED_FIELDS)
    resolved, canonical_members, canonical_facts = {}, set(), {}
    for row in mapped:
        key = native(row)
        original = by_native.get(key)
        if original is None or key in resolved or any(row[k] != original[k] for k in fields):
            raise FieldEvidenceError("mapped row is not an exact unique official member")
        if (not all(row[k] for k in MAPPED_FIELDS - {"canonical_nation"}) or row["canonical_sex"] not in {"M", "L"}
                or row["sex"] != "Mixed" and row["canonical_sex"] != row["sex"]):
            raise FieldEvidenceError("mapped canonical identity is incomplete or conflicts")
        canonical_key = (*event(row), row["canonical_sex"], row["canonical_athlete_id"])
        if canonical_key in canonical_members:
            raise FieldEvidenceError("duplicate mapped canonical/event membership")
        canonical_members.add(canonical_key)
        facts_key = row["sex"], row["fis_competitor_id"]
        facts = tuple(row[k] for k in ("canonical_sex", "canonical_athlete_id", "canonical_name", "canonical_nation"))
        if facts_key in canonical_facts and canonical_facts[facts_key] != facts:
            raise FieldEvidenceError("mapped native canonical identity changes across events")
        canonical_facts[facts_key] = facts
        resolved[key] = row
    missing = {k for k in by_native if k not in resolved}
    expected_unresolved = {
        (r["sex"], r["fis_competitor_id"], r["fis_code"], r["name"], r["nation"])
        for key, r in by_native.items() if key in missing
    }
    _, unresolved = _csv(snapshots["unresolved"], {
        "event_sex", "fis_competitor_id", "fis_code", "fis_name", "fis_nation", "reason", "candidate_identities"})
    actual_unresolved = [(r["event_sex"], r["fis_competitor_id"], r["fis_code"], r["fis_name"], r["fis_nation"]) for r in unresolved]
    if (len(set(actual_unresolved)) != len(actual_unresolved) or set(actual_unresolved) != expected_unresolved
            or any(r["reason"] not in {"missing", "ambiguous"} for r in unresolved)):
        raise FieldEvidenceError("unresolved sidecar differs from official/mapped partition")
    incomplete = {key for key, members in teams.items() if any(native(row) in missing for row in members)}
    usable = {key: row for key, row in resolved.items() if team(row) not in incomplete}
    omissions = [{
        "type": "unresolved_identity" if native(row) in missing else "incomplete_team",
        "sex": row["sex"], "event_kind": row["event_kind"], "race": row["race"],
        "fis_competitor_id": row["fis_competitor_id"], "fis_code": row["fis_code"],
        "fis_name": row["name"], "prediction_status": "unknown", "omitted_from_prediction": True,
    } for row in official if native(row) not in usable]
    coverage, official_events = [], []
    expected_ids = defaultdict(list)
    for key, members in sorted(event_rows.items()):
        names = ("sex", "race_type", "city", "country", "distance", "source_url", "source_sha256")
        metadata = {tuple(row[name] for name in names) for row in members}
        if len(metadata) != 1:
            raise FieldEvidenceError("official event source metadata conflicts")
        original = members[0]
        official_events.append({"category": category(original), "sex": original["sex"],
                                "race_type": original["race_type"], "city": original["city"],
                                "country": original["country"], "distance": original["distance"],
                                "race": int(original["race"]), "startlist": original["source_url"]})
        modeled = [usable[native(row)] for row in members if native(row) in usable]
        coverage.append({"sex": key[0], "event_kind": key[1], "race": key[2], "category": category(members[0]),
                         "official_rows": len(members), "modeled_rows": len(modeled),
                         "omitted_rows": len(members) - len(modeled), "coverage_ratio": len(modeled) / len(members)})
    for label in sorted({category(row) for row in usable.values()}):
        members = [row for row in usable.values() if category(row) == label]
        for race in sorted({r["race"] for r in members}, key=int):
            group = [r for r in members if r["race"] == race]
            ids = {r["canonical_athlete_id"] if r["event_kind"] == "individual" else r["team_nation"] for r in group}
            expected_ids[label].append(ids)
    expected = {"entrant_rows": len(official), "mapped_rows": len(mapped), "usable_rows": len(usable),
                "unresolved_identities": len(unresolved), "coverage": coverage, "omissions": omissions,
                "match_methods": dict(sorted(Counter(r["identity_match_method"] for r in mapped).items())),
                "status": ("ready_with_warnings" if omissions else "ready") if usable else "blocked",
                "prediction_eligible": bool(usable), "accepted_startlists_modified": False}
    for name, value in expected.items():
        observed = report.get(name)
        if isinstance(value, int) and not isinstance(value, bool) and type(observed) is not int:
            raise FieldEvidenceError(f"source-derived {name} type differs")
        if observed != value:
            raise FieldEvidenceError(f"source-derived {name} differs")
    outputs = report.get("outputs")
    if not isinstance(outputs, dict) or set(outputs) != set(expected_ids):
        raise FieldEvidenceError("candidate categories do not match usable source pool")
    for label, ids in expected_ids.items():
        metadata = outputs[label]
        expected_rows = len(set.union(*ids)) if label in {"men", "ladies"} else len(ids[0])
        if (type(metadata.get("rows")) is not int or metadata["rows"] != expected_rows
                or type(metadata.get("race_count")) is not int or metadata["race_count"] != len(ids)):
            raise FieldEvidenceError("candidate dimensions differ from usable source pool")
    team_members = defaultdict(dict)
    for key, members in teams.items():
        if key in incomplete:
            continue
        label = category(members[0])
        nation = members[0]["team_nation"]
        if nation in team_members[label]:
            raise FieldEvidenceError("multiple candidate teams share a Nation identity")
        team_members[label][nation] = [
            resolved[native(row)] for row in sorted(members, key=lambda row: int(row["member_order"]))
        ]
    return {"identities": dict(expected_ids), "team_members": dict(team_members), "events": official_events}


def bind_plan(proof, plan):
    """Require exact acquired event metadata, not just a same-size category list."""
    expected = {(e["sex"], e["race"]): e for e in proof["events"]}
    observed = plan.get("events")
    if not isinstance(observed, list) or len(observed) != len(expected):
        raise FieldEvidenceError("plan and acquired official event membership differ")
    indexed = {}
    for row in observed:
        if not isinstance(row, dict) or type(row.get("race")) is not int:
            raise FieldEvidenceError("invalid planned event identity")
        key = row.get("sex"), row["race"]
        if key in indexed:
            raise FieldEvidenceError("duplicate planned event")
        indexed[key] = row
    if indexed != expected:
        raise FieldEvidenceError("plan and acquired official event metadata differ")
    labels = {"men", "ladies", "men_team", "ladies_team", "men_team_sprint", "ladies_team_sprint", "mixed_team", "mixed_team_sprint"}
    expected_counts = {label: len(proof["identities"].get(label, [])) for label in labels}
    if (not isinstance(plan.get("categories"), dict) or set(plan["categories"]) != labels
            or any(type(n) is not int for n in plan["categories"].values())
            or plan["categories"] != expected_counts):
        raise FieldEvidenceError("plan usable event counts differ from acquired/mapped source")
    if "official_categories" in plan:
        official_counts = {label: sum(e["category"] == label for e in expected.values()) for label in labels}
        if (not isinstance(plan["official_categories"], dict)
                or any(type(n) is not int for n in plan["official_categories"].values())
                or plan["official_categories"] != official_counts):
            raise FieldEvidenceError("plan official event counts differ from acquired source")
