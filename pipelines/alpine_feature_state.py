"""Verify Alpine bundle bytes and prepare classified history / no-label state.

No rating updates, model fitting, prediction or randomness. Hashes prove content
consistency, not pre-race retention, causal rating generation, or permission.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import math
from datetime import date
from pathlib import Path

SCHEMA = "nordicnumbers.alpine-repair-bundle/v1"
STREAMS = ("Elo", "Downhill_Elo", "Super G_Elo", "Giant Slalom_Elo",
           "Slalom_Elo", "Combined_Elo", "Tech_Elo", "Speed_Elo")
PREVIOUS = {s: s.replace("Elo", "Pelo") for s in STREAMS}
EVENT_FIELDS = ("event_id", "source_namespace", "source_event_id", "stage", "sex",
                "date", "season", "race", "discipline")
VENUE_FIELDS = ("city", "country")
STATUSES = {"FINISHED", "DNQ", "DNF1", "DNF2", "DSQ1", "DSQ2", "DNS1", "DNS2"}
REQUIRED = {"observations", "rating_transitions", "classified_performance",
            "latest_rating_state", "checkpoint", "event_registry", "identity_map",
            "K_receipt", "attempt", "men_classified_history", "ladies_classified_history"}


class FeatureStateError(ValueError):
    pass


def require(ok, message):
    if not ok:
        raise FeatureStateError(message)


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":"),
                      ensure_ascii=False, allow_nan=False).encode("utf8")


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def row_digest(row, key):
    return hashlib.sha256(canonical({k: v for k, v in row.items() if k != key})).hexdigest()


def day(value):
    require(isinstance(value, str), "date must be a string")
    try:
        return date.fromisoformat(value[:10])
    except ValueError as exc:
        raise FeatureStateError("invalid ISO event date") from exc


def identity(row):
    sex, ident = row.get("sex"), row.get("canonical_athlete_id")
    require(sex in {"M", "L"} and isinstance(ident, str) and bool(ident)
            and ident == ident.strip(), "missing/malformed canonical sex/ID")
    return sex, ident


def event(row):
    require(row.get("source_namespace") == "FIS:AL" and row.get("stage") == "final",
            "unsupported event namespace/stage")
    source = row.get("source_event_id")
    require(isinstance(source, str) and source.isdigit(), "invalid source event ID")
    require(row.get("sex") in {"M", "L"}, "invalid event sex")
    require(row.get("event_id") == f"FIS:AL:race:{source}:final:{row['sex']}", "event key mismatch")
    day(row.get("date"))
    return row["event_id"]


def authoritative_event(row, registry, kind, require_venue=False):
    ev = event(row)
    require(ev in registry, f"{kind} event missing from registry")
    authority = registry[ev]
    require(all(k in row and k in authority and type(row[k]) is type(authority[k])
                and row[k] == authority[k] for k in EVENT_FIELDS),
            f"{kind} authoritative event metadata mismatch")
    for k in VENUE_FIELDS:
        if k in authority and (require_venue or k in row):
            require(k in row and row[k] == authority[k], f"{kind} authoritative venue mismatch")
    return ev


def authoritative_legacy_event(row, authority):
    require(isinstance(row, dict), "missing original classified row")
    require(row.get("Date") == authority["date"] and row.get("Sex") == authority["sex"]
            and int(row.get("Season", 0)) == authority["season"]
            and int(row.get("Race", 0)) == authority["race"]
            and row.get("Distance") == authority["discipline"],
            "classified legacy authoritative event metadata mismatch")
    for source, target in (("City", "city"), ("Country", "country")):
        if target in authority:
            require(row.get(source) == authority[target], "classified legacy authoritative venue mismatch")


def ratings(value):
    require(isinstance(value, dict) and set(value) == set(STREAMS), "incomplete rating streams")
    require(all(type(x) in {int, float} and math.isfinite(x)
                for x in value.values()), "nonfinite rating")
    return value


def parse_json(text):
    def unique(pairs):
        result = {}
        for key, value in pairs:
            require(key not in result, "duplicate JSON field")
            result[key] = value
        return result
    return json.loads(text, object_pairs_hook=unique,
                      parse_constant=lambda value: (_ for _ in ()).throw(FeatureStateError("nonfinite JSON constant")))


def cold_checkpoint(row):
    if row.get("last_event") is not None:
        return False
    effective = row.get("admission_effective_event")
    require(isinstance(effective, dict), "missing cold admission effective event")
    require(identity(row) == ("L", "fis-l-245736")
            and row.get("admission_provenance") == "declared_cold_start_not_recovered_prior"
            and row.get("admission_receipt_sha256") == "ca534ca62460f766833338051c45125ff1143dbd68479a91d47ba7fc98aaaf89"
            and event(effective) == "FIS:AL:race:131579:final:L"
            and effective.get("date") == "2026-11-14"
            and row.get("experience") == 0
            and all(value == 1300 for value in ratings(row.get("ratings")).values()),
            "unsupported/unbound cold checkpoint scope; no inferred prior")
    return True


def load_rows(path):
    if path.suffix == ".jsonl":
        return [parse_json(line) for line in path.read_text().splitlines() if line.strip()]
    return parse_json(path.read_text())


def read_bundle(manifest_path, archive_references=None, stream_histories=None, expected_manifest_sha256=None):
    manifest_path = Path(manifest_path)
    require(manifest_path.is_file() and not manifest_path.is_symlink(), "missing/unsafe bundle manifest")
    root = manifest_path.parent.resolve()
    manifest_bytes = manifest_path.read_bytes()
    manifest_sha256 = hashlib.sha256(manifest_bytes).hexdigest()
    if expected_manifest_sha256 is not None:
        require(isinstance(expected_manifest_sha256,str) and len(expected_manifest_sha256)==64
                and manifest_sha256==expected_manifest_sha256, "unbound/reused bundle manifest")
    m = parse_json(manifest_bytes.decode('utf-8'))
    m['_verified_manifest_sha256'] = manifest_sha256
    require(m.get("schema_version") == SCHEMA and isinstance(m.get("bundle_id"), str), "unsupported bundle schema/ID")
    require(m.get("generation_provenance") == "accepted_checkpoint_conditional_uncertified"
            and m.get("causal_prefix_certified") is False, "missing/contradictory rating provenance")
    require(isinstance(m.get("files"), dict) and REQUIRED <= m["files"].keys(), "incomplete bundle files")
    paths = {}
    for key, item in m["files"].items():
        require(isinstance(item, dict) and isinstance(item.get("path"), str), "invalid bundle file descriptor")
        rel = Path(item["path"])
        require(not rel.is_absolute() and ".." not in rel.parts, "unsafe bundle path")
        p = root / rel
        require(p.is_file() and not p.is_symlink() and p.resolve().is_relative_to(root), "unsafe/missing bundle member")
        require(digest(p) == item.get("sha256"), f"bundle byte hash mismatch: {key}")
        paths[key] = p
    rows = {k: load_rows(paths[k]) for k in ("observations", "rating_transitions", "classified_performance", "checkpoint", "latest_rating_state")}
    for key, values in rows.items():
        require(isinstance(values, list) and all(isinstance(v, dict) for v in values), "invalid bundle rowset")
        require(type(m["files"][key].get("rows")) is int and len(values) == m["files"][key]["rows"], "bundle row count mismatch")
    require(m.get("checkpoint_sha256") == m["files"]["checkpoint"]["sha256"], "checkpoint file binding mismatch")
    registry_value = load_rows(paths["event_registry"])
    require(isinstance(registry_value, (list, dict)), "malformed event registry")
    registry_rows = registry_value if isinstance(registry_value, list) else registry_value.get("events", [])
    require(isinstance(registry_rows, list) and all(isinstance(v, dict) for v in registry_rows), "malformed event registry rows")
    registry = {event(r): r for r in registry_rows}
    require(len(registry) == len(registry_rows) and bool(registry), "duplicate/empty event registry")
    obs = {}; source_members = set()
    for r in rows["observations"]:
        ev = authoritative_event(r, registry, "observation", require_venue=True)
        require(r.get("result_status") in STATUSES and type(r.get("elo_eligible")) is bool
                and r["elo_eligible"] == (r["result_status"] != "DNS1")
                and type(r.get("placing_points_eligible")) is bool
                and r["placing_points_eligible"] == (r["result_status"] == "FINISHED"), "unknown/inconsistent status eligibility")
        require(r.get("observation_sha256") == row_digest(r, "observation_sha256"), "observation row hash mismatch")
        require(isinstance(r.get("fis_code"), str) and r["fis_code"].isdigit(), "invalid FIS code namespace")
        source_id = r.get("fis_competitor_id")
        require(isinstance(source_id, str) and source_id.isdigit(), "invalid source competitor ID")
        require((ev, source_id) not in source_members, "duplicate source member")
        source_members.add((ev, source_id))
        ident = identity(r) if r.get("canonical_athlete_id") is not None else (r["sex"], "source-only:"+source_id)
        require(r.get("canonical_athlete_id") is not None or not r["elo_eligible"], "unresolved eligible member")
        key = ev, ident
        require(key not in obs, "duplicate observation event/athlete")
        place = r.get("official_place")
        require((type(place) is int and place > 0) if r["placing_points_eligible"] else place is None,
                "terminal status must not acquire official Place")
        obs[key] = r
    if __package__:
        from . import alpine_reconciliation_authority as recon_api
    else:
        import alpine_reconciliation_authority as recon_api
    reconciliation = None
    if any(k in paths for k in recon_api.FILES) or recon_api.requires_context(rows["observations"]):
        try:
            reconciliation = recon_api.ReconciliationAuthority(paths, rows['observations'])
            mapping = load_rows(paths['identity_map'])
            require(isinstance(mapping, list), 'reconciliation identity map must be a rowset')
            matched = [r for r in mapping if r.get('sex') == recon_api.SOURCE['sex']
                       and r.get('fis_competitor_id') == recon_api.SOURCE['fis_competitor_id']]
            require(len(matched) == 1 and all(matched[0].get(k) == v for k,v in recon_api.SOURCE.items())
                    and matched[0].get('canonical_athlete_id') == recon_api.IDENTITY[1]
                    and not any((r.get('sex'),r.get('canonical_athlete_id')) == ('L','fis-l-245736') for r in mapping),
                    'reconciliation identity map binding mismatch')
            m['_identity_reconciliation_receipt'] = reconciliation.receipt
        except recon_api.ReconciliationError as exc:
            raise FeatureStateError(str(exc)) from exc
    # Route from both trusted domain and declared evidence; stripping archive
    # tags/files must not downgrade a known no-primary-state ID to observed.
    if __package__:
        from .alpine_archive_authority import ArchiveAuthority, ArchiveAuthorityError, CLOSED_ARCHIVE_IDS
    else:
        from alpine_archive_authority import ArchiveAuthority, ArchiveAuthorityError, CLOSED_ARCHIVE_IDS
    archive = None
    if any(identity(r) in CLOSED_ARCHIVE_IDS or r.get("admission_kind") == "reviewed_archive_reference_init"
           or r.get("admission_provenance") == "declared_reference_initialization_not_recovered_prior"
           or "archive_reference_authority" in r for r in rows["checkpoint"]) or "archive_init_policy" in paths:
        try:
            archive = ArchiveAuthority(paths, archive_references)
            archive.validate_observations(rows["observations"])
        except ArchiveAuthorityError as exc:
            raise FeatureStateError(str(exc)) from exc
        for sex, path in archive.reference_paths.items():
            paths["archive_reference_source_" + sex] = path
        m["_archive_authority_receipt"] = archive.receipt
    if __package__:
        from . import alpine_stream_authority as stream_api
    else:
        import alpine_stream_authority as stream_api
    require(all("checkpoint_representation" not in r or r["checkpoint_representation"] == stream_api.REPRESENTATION for r in rows["checkpoint"]),
            "unsupported checkpoint representation requires separate consumer review")
    stream = None
    if (any(any(k in r for k in stream_api.IMMUTABLE) for r in rows["checkpoint"])
            or any(k in paths for k in stream_api.FILES) or any(k.startswith("checkpoint_selection_") for k in paths) or "state_coverage" in m
            or any(m.get("source_history_sha256", {}).get(s) == h for s, h in stream_api.HISTORY_SHA256.items())):
        try:
            stream = stream_api.StreamAuthority(paths, rows["observations"], stream_histories, m["files"].get("checkpoint_selection_proof", {}).get("sha256"), reconciliation=reconciliation)
        except (stream_api.StreamAuthorityError, ArchiveAuthorityError) as exc:
            raise FeatureStateError(str(exc)) from exc
    checkpoints = {}
    for r in rows["checkpoint"]:
        key = identity(r); ratings(r.get("ratings"))
        require(not any(k in r for k in stream_api.IMMUTABLE) or (stream is not None and key in stream.records),
                "stream provenance attached outside approved observed checkpoint domain")
        require(key not in checkpoints, "duplicate checkpoint athlete")
        require(type(r.get("experience")) is int and r["experience"] >= 0, "invalid checkpoint experience")
        require(r.get("state_sha256") == row_digest(r, "state_sha256"), "checkpoint row hash mismatch")
        if stream is not None and key in stream.records:
            try:
                stream.validate_checkpoint(r)
            except stream_api.StreamAuthorityError as exc:
                raise FeatureStateError(str(exc)) from exc
        elif key in CLOSED_ARCHIVE_IDS or r.get("admission_kind") == "reviewed_archive_reference_init" or r.get("admission_provenance") == "declared_reference_initialization_not_recovered_prior" or "archive_reference_authority" in r:
            require(archive is not None, "archive initializer authority unavailable")
            try:
                archive.validate_checkpoint(r, registry)
            except ArchiveAuthorityError as exc:
                raise FeatureStateError(str(exc)) from exc
        elif not cold_checkpoint(r):
            require(isinstance(r.get("last_event"), dict), "missing checkpoint event")
            day(r["last_event"].get("date"))
        checkpoints[key] = r
    if stream is not None:
        try:
            m["_state_coverage"] = stream.validate_scope(m, paths, rows["observations"], checkpoints)
        except stream_api.StreamAuthorityError as exc:
            raise FeatureStateError(str(exc)) from exc
        m["_stream_authority_receipt"] = stream.receipt
        for sex, spec in stream.histories.items():
            if isinstance(spec, str) or "path" in spec:
                paths["stream_history_source_" + sex] = Path(spec if isinstance(spec, str) else spec["path"])
    transitions = {}; by_athlete = {}; previous = dict(checkpoints)
    # Ordering is part of the receipt; never silently sort malformed input.
    last_order = {}
    for r in rows["rating_transitions"]:
        ev = authoritative_event(r, registry, "transition"); ident = identity(r); key = ev, ident
        require(key not in transitions and key in obs, "duplicate/unmatched rating transition")
        o = obs[key]
        require(o["elo_eligible"] and r.get("elo_eligible") is True and r.get("result_status") == o["result_status"], "DNS1/ineligible transition")
        require(r.get("transition_sha256") == row_digest(r, "transition_sha256"), "transition row hash mismatch")
        require(r.get("observation_sha256") == o["observation_sha256"], "transition observation binding mismatch")
        require(r.get("checkpoint_sha256") == m.get("checkpoint_sha256"), "transition checkpoint mismatch")
        require(r.get("fis_competitor_id") == o.get("fis_competitor_id")
                and r.get("fis_code") == o.get("fis_code"), "transition source identity mismatch")
        require(type(r.get("elo_order")) is int and r["elo_order"] > 0
                and r["elo_order"] == o.get("elo_order"), "transition rating order mismatch")
        active = r.get("active_streams")
        discipline = {"Slalom": "Slalom_Elo", "Giant Slalom": "Giant Slalom_Elo"}.get(r.get("discipline"))
        require(discipline is not None and isinstance(active, list) and len(active) == len(set(active))
                and set(active) == {"Elo", "Tech_Elo", discipline}, "incorrect active streams")
        ks = r.get("K_by_active_stream")
        require(isinstance(ks, dict) and set(ks) == set(active)
                and all(type(k) in {int, float} and math.isfinite(k) and 1 <= k <= 5 for k in ks.values()), "invalid K stream binding")
        require(r.get("K_receipt_sha256") == m["files"]["K_receipt"]["sha256"]
                and r.get("identity_map_sha256") == m["files"]["identity_map"]["sha256"]
                and r.get("code_sha256") == m.get("source_code_sha256"), "transition material receipt mismatch")
        for field in ("pre_ratings", "post_ratings"): ratings(r.get(field))
        require(all(r["pre_ratings"][s] == r["post_ratings"][s] for s in STREAMS if s not in active), "inactive stream changed")
        require(ident in previous, "missing admitted prior state; no implicit newcomer")
        predecessor = previous[ident]
        pre = predecessor["ratings"]
        predhash = predecessor["state_sha256"]
        require(r.get("predecessor_state_sha256") == predhash and r["pre_ratings"] == pre, "broken state predecessor")
        order = (day(r["date"]), r["event_id"])
        require(ident not in last_order or order > last_order[ident], "out-of-order athlete state")
        if predecessor.get("last_event") is None and predecessor.get("admission_kind") == "reviewed_archive_reference_init":
            require(archive is not None, "archive first-transition authority missing")
            try:
                archive.validate_first_transition(predecessor, r, registry)
            except ArchiveAuthorityError as exc:
                raise FeatureStateError(str(exc)) from exc
        elif cold_checkpoint(predecessor):
            effective = predecessor["admission_effective_event"]
            require(all(effective.get(k) == r.get(k) for k in ("event_id", "source_namespace", "source_event_id", "stage", "sex", "date", "season", "race", "discipline")), "cold checkpoint used outside effective first event")
        else:
            require(day(predecessor["last_event"]["date"]) < day(r["date"]), "same-date/late predecessor not supported")
        post_state = r.get("post_state")
        require(isinstance(post_state, dict) and identity(post_state) == ident, "missing/mismatched post-state")
        require(post_state.get("state_sha256") == row_digest(post_state, "state_sha256")
                and r.get("post_state_sha256") == post_state["state_sha256"], "post-state hash mismatch")
        if predecessor.get("admission_kind") == "reviewed_archive_reference_init":
            require(set(post_state) == set(predecessor), "archive post-state shape changed")
        if predecessor.get("checkpoint_representation") == stream_api.REPRESENTATION:
            mutable = {"ratings", "experience", "last_event", "last_stream_update_keys", "state_sha256"}
            require(set(post_state) == set(predecessor)
                    and all(canonical(post_state[k]) == canonical(v) for k,v in predecessor.items() if k not in mutable),
                    "stream state immutable source/origin provenance changed")
            require(canonical(post_state.get("last_stream_update_keys")) == canonical({s:ev if s in active else predecessor["last_stream_update_keys"][s] for s in STREAMS}),
                    "stream state update lineage changed")
        require(all(canonical(post_state.get(k)) == canonical(predecessor.get(k)) for k in
                    ("admission_receipt_sha256", "admission_effective_event", "admission_provenance", "admission_kind",
                     "admission_policy_record_sha256", "admission_proposal_record_sha256",
                     "admission_decision_record_sha256", "archive_reference_authority", "checkpoint_id",
                     "source_row_identity", "source_row_sha256", "rollover_operation_receipt")), "admission provenance changed")
        require(post_state.get("ratings") == r["post_ratings"]
                and isinstance(post_state.get("last_event"), dict)
                and all(post_state["last_event"].get(k) == registry[ev].get(k) for k in ("event_id", "source_namespace", "source_event_id", "stage", "sex", "date", "season", "race", "discipline")), "post-state event/ratings mismatch")
        require(type(r.get("pre_experience")) is int and type(r.get("post_experience")) is int
                and r["pre_experience"] == predecessor.get("experience")
                and r["post_experience"] == r["pre_experience"] + 1
                and post_state.get("experience") == r["post_experience"], "experience state mismatch")
        previous[ident] = post_state; last_order[ident] = order
        transitions[key] = r; by_athlete.setdefault(ident, []).append(r)
    require(set(transitions) == {k for k, r in obs.items() if r["elo_eligible"]}, "incomplete eligible rating field")
    classified = {}
    for r in rows["classified_performance"]:
        ev = authoritative_event(r, registry, "classified"); ident = identity(r); key = ev, ident
        require(key not in classified and key in obs and obs[key]["placing_points_eligible"], "duplicate/terminal performance label")
        require(key in transitions and r.get("rating_transition_sha256") == transitions[key]["transition_sha256"]
                and r.get("observation_sha256") == obs[key]["observation_sha256"], "performance transition binding mismatch")
        require(r.get("pre_ratings") == transitions[key]["pre_ratings"] and r.get("post_ratings") == transitions[key]["post_ratings"], "performance used wrong event rating state")
        legacy = r.get("legacy_row")
        require(isinstance(legacy, dict) and str(legacy.get("ID")) == ident[1] and str(legacy.get("Sex")) == ident[0]
                and int(legacy.get("Place", 0)) == obs[key]["official_place"], "classified identity/place mismatch")
        authoritative_legacy_event(legacy, registry[ev])
        classified[key] = r
    require(set(classified) == {k for k, r in obs.items() if r["placing_points_eligible"]}, "incomplete classified label projection")
    # Latest is a convenience artifact, not a historical lookup source.
    latest = {}
    for r in rows["latest_rating_state"]:
        ident = identity(r); ratings(r.get("ratings"))
        require(ident not in latest and r.get("state_sha256") == row_digest(r, "state_sha256"), "invalid latest state")
        expected = previous.get(ident)
        require(expected is not None and r == expected, "latest state disagreement")
        latest[ident] = r
    require(set(latest) == set(previous), "incomplete latest state coverage")
    return m, paths, checkpoints, by_athlete, classified


def prepare(manifest_path, cutoff, output, expected_manifest_sha256, archive_references=None, stream_histories=None):
    require(isinstance(expected_manifest_sha256, str) and len(expected_manifest_sha256) == 64,
            "unbound/reused bundle manifest")
    cutoff = day(cutoff)
    m, paths, checkpoint, transitions, classified = read_bundle(manifest_path, archive_references, stream_histories, expected_manifest_sha256)
    output = Path(output)
    require(not output.exists(), "prepared output already exists")
    # Fully validate CSV label/state joins before creating outputs.
    histories = {}; counts = {}; suffix = {}
    for sex, gender in (("M", "men"), ("L", "ladies")):
        with paths[f"{gender}_classified_history"].open(newline="", encoding="utf-8-sig") as handle:
            reader = csv.DictReader(handle); fields = reader.fieldnames; records = list(reader)
        require(fields and records and len(fields) == len(set(fields)) and "ID" in fields and "Place" in fields, "empty/malformed classified history")
        require(type(m["files"][f"{gender}_classified_history"].get("rows")) is int
                and len(records) == m["files"][f"{gender}_classified_history"]["rows"], "classified CSV row count mismatch")
        expected = {(r["season"], r["race"], ident[1]): r for (ev, ident), r in classified.items() if ident[0] == sex}
        seen = set(); selected = []
        repaired_seasons = {k[0] for k in expected}
        for r in records:
            require(r.get("Sex") == sex and r.get("ID"), "mixed/missing history identity")
            d = day(r.get("Date")); s = int(r["Season"]); race = int(r["Race"])
            if r.get("Event") != "Offseason":
                require(float(r.get("Place", "nan")).is_integer() and int(r["Place"]) > 0, "history is not a classified performance view")
                if s in repaired_seasons:
                    key = s, race, r["ID"]
                    require(key in expected and key not in seen, "expanded/duplicate/missing performance label")
                    t = expected[key]; seen.add(key)
                    require(r["Place"] == str(t["legacy_row"]["Place"]), "official Place changed")
                    for col in ("Date", "Sex", "ID", "Season", "Race", "Distance", "City", "Country", "Points"):
                        if col in t["legacy_row"]:
                            require(str(r.get(col)) == str(t["legacy_row"][col]), f"performance label changed: {col}")
                    for stream in STREAMS:
                        require(float(r[PREVIOUS[stream]]) == t["pre_ratings"][stream]
                                and float(r[stream]) == t["post_ratings"][stream], "training ratings not from own event transition")
            if d < cutoff:
                selected.append(r)
        require(seen == set(expected), "missing classified CSV suffix")
        histories[gender] = (fields, selected); counts[gender] = len(selected)
    states = []
    for ident, cp in checkpoint.items():
        chosen = cp if cp.get("last_event") is not None and day(cp["last_event"]["date"]) < cutoff else None
        for t in transitions.get(ident, []):
            if day(t["date"]) < cutoff:
                chosen = t["post_state"]
        if chosen:
            last = chosen.get("last_event", chosen)
            states.append({"Sex":ident[0], "ID":ident[1], "state_date":last["date"],
                           "state_event_id":last.get("event_id", ""),
                           **chosen.get("ratings", chosen.get("post_ratings"))})
    require(not output.resolve().is_relative_to(Path(manifest_path).parent.resolve()), "prepared output must be outside immutable bundle")
    output.mkdir(parents=True)
    for gender, (fields, records) in histories.items():
        with (output/f"{gender}_chrono.csv").open("w", newline="") as handle:
            w=csv.DictWriter(handle,fields);w.writeheader();w.writerows(records)
    with (output/"inference-state.csv").open("w",newline="") as handle:
        w=csv.DictWriter(handle,["Sex","ID","state_date","state_event_id",*STREAMS]);w.writeheader();w.writerows(states)
    receipt={"schema_version":"nordicnumbers.alpine-feature-inputs/v1", "mode":"state-v1", "bundle_id":m["bundle_id"],
             "adapter_sha256":digest(Path(__file__)), "bundle_manifest_sha256":m["_verified_manifest_sha256"],"cutoff_exclusive":str(cutoff),
             "training_normalization":"classified-event pre-state / classified-event maximum per stream",
             "inference_normalization":"strictly prior post-state / selected inference field maximum per stream",
             "rating_generation_provenance":m["generation_provenance"],"causal_prefix_certified":False,
             "archive_initializer_authority":m.get("_archive_authority_receipt"),
             **({"identity_reconciliation_authority":m["_identity_reconciliation_receipt"]} if "_identity_reconciliation_receipt" in m else {}),
             "stream_checkpoint_authority":m.get("_stream_authority_receipt"), "state_coverage":m.get("_state_coverage"),
             "training_rows":counts,"state_rows":len(states),
             "historical_event_ids":sorted({ev for ev, ident in classified}),
             "files":{n:{"path":str((output/n).resolve()),"sha256":digest(output/n)} for n in ("men_chrono.csv","ladies_chrono.csv","inference-state.csv")}}
    (output/"receipt.json").write_text(json.dumps(receipt,indent=2)+"\n")
    return receipt


def main():
    p=argparse.ArgumentParser();p.add_argument("--bundle",required=True);p.add_argument("--cutoff",required=True);p.add_argument("--output",required=True);p.add_argument("--bundle-sha256",required=True)
    args=p.parse_args()
    print(json.dumps(prepare(args.bundle,args.cutoff,args.output,args.bundle_sha256)))


if __name__ == "__main__":
    main()
