"""Exact current source-identity resolution, separate from prediction readiness.

Only fixed source-controlled resources are read. No histories, URLs, authority
paths, external decision labels, dynamic modules, features or states are loaded.
"""

from __future__ import annotations

import copy
import hashlib
import json
from datetime import date
from pathlib import Path

METHOD = "reviewed_source_scoped_identity_v1"
CONTEXT_METHOD = "bounded_contextual_internal_roster_identity_v1"
DECISIONS_SHA256 = "a4dc9bdb8ab4f8ee8f9dd82461ebc2eb70449bad3ab364b3e8bab6dd0cd4049b"
CONTEXT_SHA256 = "1e5a9acbf8c59240e598c6d7b4cd5d9a278139476ba71ebd428101cfc778652a"
NAMESPACE = "legacy_cross_country_canonical_id"


class SourceCurationError(ValueError):
    pass


def _hash(raw):
    return hashlib.sha256(raw).hexdigest()


def _canonical(value):
    return json.dumps(
        value,
        sort_keys=True,
        separators=(",", ":"),
        ensure_ascii=False,
        allow_nan=False,
    ).encode()


def _pairs(values):
    out = {}
    for key, value in values:
        if key in out:
            raise SourceCurationError("duplicate source resource field")
        out[key] = value
    return out


def _load(name, expected):
    # Fixed sibling resource, not a path supplied by any authority document.
    raw = Path(__file__).with_name(name).read_bytes()
    if len(raw) > 256 * 1024 or _hash(raw) != expected:
        raise SourceCurationError("fixed curation resource digest/size")
    return json.loads(
        raw.decode("utf8"),
        object_pairs_hook=_pairs,
        parse_constant=lambda _: (_ for _ in ()).throw(
            SourceCurationError("nonfinite")
        ),
    )


DAVOS_SHA256 = "9660220660fcd526328f0e2655404ec46062b856de921fb19209199d40fd86b2"


def _davos_bindings():
    resource = _load("cross_country_davos_source_identity_20261212.json", DAVOS_SHA256)
    if (resource.get("logical_date") != "2026-12-12" or resource.get("authority_kind") != "root_source_corrob"
            or len(resource.get("entries", [])) != 7):
        raise SourceCurationError("Davos fixed resource scope mismatch")
    result = []
    seen = set()
    for entry in resource["entries"]:
        record, identity = entry["record"], entry["identity"]
        claim = record["source_claim"]
        key = (claim["sex_context"]["value"], identity["canonical_athlete_id"])
        if (key in seen or _hash(_canonical(record)) != entry["decision_object_sha256"]
                or record["canonical_id_proposed_for_current_scope"] != key[1]
                or identity["sex"] != key[0] or identity["namespace"] != NAMESPACE
                or record["authority_kind"] != "root_source_corrob"
                or record["root_review_sha256"] != resource["root_review_sha256"]
                or claim["event_scope"]["logical_date"] != "2026-12-12"
                or claim["event_scope"]["venue"] != "Davos"
                or any(record[x] is not False for x in ("historical_merge", "prediction_history_permission", "new_state_permission", "global_alias_permission"))):
            raise SourceCurationError("Davos fixed decision/identity binding mismatch")
        seen.add(key)
        witnesses = [w for w in record["native_witnesses"] if w["fis_competitor_id"] == identity["fis_competitor_id"]
                     and w["fis_code"] == identity["fis_code"] and w["sex"] == key[0] and w["nation"] == identity["nation"]]
        metadata = [w["witness_row"]["metadata"] for w in record["canonical_evidence_rows"] if w["ID"] == key[1]]
        if len(witnesses) != 1 or len(metadata) != 1 or metadata[0]["Sex"] != key[0]:
            raise SourceCurationError("Davos native/canonical witnesses are not unique")
        result.append({"record":record, "identity":identity, "canonical_name":metadata[0]["Skier"],
            "canonical_nation":metadata[0]["Nation"], "method":METHOD,
            "decision_object_sha256":entry["decision_object_sha256"],
            "authority_kind":"root_source_corrob", "decisions_sha256":DAVOS_SHA256,
            "prediction_disposition":record["prediction_disposition"], "completeness":None})
    return result


def bindings(logical_date=None):
    if logical_date == date(2026, 12, 12):
        return _davos_bindings()
    if logical_date not in (None, date(2026, 12, 4)):
        return []
    proposals = _load(
        "cross_country_source_identity_proposals.json",
        "66d6df0e28f963710bdd7e45ac51c229fa2a3113cda6ae43efebe08f3c68f471",
    )
    decisions = _load("cross_country_source_identity_decisions.json", DECISIONS_SHA256)
    by_case = {record["case_id"]: record for record in decisions["cases"]}
    result = []
    for entry in proposals["entries"]:
        record = by_case[entry["case_id"]]
        # Authenticate the exact decision body before deriving key/kind/native
        # fields. A digest label attached to a substituted ID is never accepted.
        if _hash(_canonical(record)) != entry["review"]["decision_object_sha256"]:
            raise SourceCurationError("decision content mismatch")
        identity = entry["identity"]
        if (
            record["canonical_id_proposed_for_current_scope"]
            != identity["canonical_athlete_id"]
        ):
            raise SourceCurationError("decision canonical key mismatch")
        natives = record["native_witnesses"]
        if record.get("authority_update"):
            natives = [
                x
                for x in natives
                if x["fis_competitor_id"]
                == record["authority_update"]["selected_native_profile"]
                and x["fis_code"] == record["authority_update"]["selected_fis_code"]
            ]
        matching = [
            x
            for x in natives
            if x["fis_competitor_id"] == identity["fis_competitor_id"]
            and x["fis_code"] == identity["fis_code"]
            and x["sex"] == entry["scope"]["sex"]
            and x["nation"] == identity["nation"]
        ]
        if len(matching) != 1:
            raise SourceCurationError("decision native binding conflict")
        evidence = [
            x["witness_row"]["metadata"]
            for x in record["canonical_evidence_rows"]
            if x["ID"] == identity["canonical_athlete_id"]
        ]
        names = {x["Skier"] for x in evidence}
        nations = {x["Nation"] for x in evidence}
        if len(names) != 1 or len(nations) != 1:
            raise SourceCurationError("nonunique canonical metadata")
        result.append(
            {
                "record": record,
                "identity": identity,
                "canonical_name": next(iter(names)),
                "canonical_nation": next(iter(nations)),
                "method": METHOD,
                "decision_object_sha256": entry["review"]["decision_object_sha256"],
                "authority_kind": "explicit_user_pairing"
                if record.get("authority_update")
                else "reviewed_source_scoped_curation",
                "completeness": None,
            }
        )
    context = _load("cross_country_matli_contextual_proposal.json", CONTEXT_SHA256)
    rule = context["contract.json"]
    rows = context["matli-candidate-projection.json"]
    receipt = context["matli-decision-receipt.json"]
    decision = by_case[
        next(
            x["case_id"]
            for x in decisions["cases"]
            if x["raw_literal"] == "Gabriele Matli"
        )
    ]

    def original_bytes(value):
        return (
            json.dumps(
                value, sort_keys=True, ensure_ascii=False, indent=2, allow_nan=False
            )
            + "\n"
        ).encode()

    if (
        _hash(original_bytes(rule))
        != "9324a05cefa4fb230901e0816129c44aaffa63e3cc73ce58498006ba8e1afe36"
        or _hash(original_bytes(rows))
        != "c4e3e751359b18fdaf62dfd6e80b07413564efe1a8ae15ad69cbe9c4651c4a0e"
        or len(rows) != 10
    ):
        raise SourceCurationError("context rule/projection digest")
    # Recompute the bounded criterion on the pinned projection. No broader
    # name-OR-ID/wrong-sex contradiction universe is claimed or imported.
    candidates = {}
    qualified = set()
    for row in rows:
        if (
            row["namespace"] != NAMESPACE
            or row["domain"] not in rule["candidate_domains"]
            or row["sex"] != "M"
            or row["name"] not in rule["name_representations"]
            or row["nation"] not in rule["nation_relations"]
            or row["conflict"] is not False
        ):
            raise SourceCurationError("retained context contradiction")
        when = date.fromisoformat(row["date"])
        if (
            when.isoformat() != row["date"]
            or type(row["season"]) is not str
            or len(row["season"]) != 4
            or not row["season"].isdigit()
        ):
            raise SourceCurationError("context date/season")
        key = (row["namespace"], row["sex"], row["id"])
        candidates.setdefault(key, []).append(row["locator"])
        if (
            when < date(2026, 12, 4)
            and row["season"] in ["2026", "2027"]
            and row["event"] == "World Cup"
        ):
            qualified.add(key)
    selected = receipt["result"]["selected"]
    if qualified != {(NAMESPACE, "M", "3290955")} or selected != [
        NAMESPACE,
        "M",
        "3290955",
    ]:
        raise SourceCurationError("context cardinality differs")
    native = rule["native_tuple"]
    result.append(
        {
            "record": decision,
            "identity": {
                "canonical_namespace": NAMESPACE,
                "canonical_athlete_id": "3290955",
                "source_namespace": "FIS:CC",
                "fis_competitor_id": native["profile"],
                "fis_code": native["code"],
                "nation": "ITA",
            },
            "canonical_name": "MATLI Gabriele",
            "canonical_nation": "ITA",
            "method": CONTEXT_METHOD,
            "decision_object_sha256": _hash(_canonical(decision)),
            "authority_kind": "contextual_internal_roster_match_not_historical_crosswalk",
            "completeness": rule["completeness"],
        }
    )
    return result


def _proof(binding):
    record = binding["record"]
    return {
        "schema_version": "nordicnumbers.xc-source-identity-curation/v1",
        "phase": "source_identity_resolution_only",
        "authority_kind": binding["authority_kind"],
        "decisions_sha256": binding.get("decisions_sha256", DECISIONS_SHA256),
        "decision_object_sha256": binding["decision_object_sha256"],
        "identity": binding["identity"],
        "raw_literal": record["raw_literal"],
        "source_status_id": record["source_claim"]["status_id"],
        "context_sha256": CONTEXT_SHA256
        if binding["method"] == CONTEXT_METHOD
        else None,
        "completeness": binding["completeness"],
        "residual_unknowns": [
            "retained retrieval skipped wrong-sex rows and does not cover all unreviewed-name rows under3290955; no contradiction asserted only for retained ten"
        ]
        if binding["method"] == CONTEXT_METHOD
        else [],
        "historical_merge": False,
        "prediction_history_permission": False,
        "feature_readiness": None,
        "price_ledger_join": None,
    }


def match_source(loaded, *, item, by_status, line, sex, logical_date, athletes):
    for binding in loaded:
        record = binding["record"]
        claim = record["source_claim"]
        if logical_date.isoformat() != claim["event_scope"].get("logical_date", "2026-12-04"):
            continue
        if item.get("status_id") != claim["status_id"] or line != record["raw_literal"]:
            continue
        if (
            item.get("source_url") != claim["url"]
            or item.get("published_at") != claim["published_at"]
            or item.get("description_html")
            != claim["raw_and_normalized_pointers"]["description_html"]
        ):
            raise SourceCurationError("curated source text/time/URL conflict")
        source_parent = claim["raw_and_normalized_pointers"].get(
            "raw_parent_replying_to"
        )
        expected_parent = source_parent["status"] if source_parent else ""
        if item.get("self_reply_to_status_id") != expected_parent:
            raise SourceCurationError("curated source parent link conflict")
        for parent in claim["raw_and_normalized_pointers"]["parent_context"]:
            actual = by_status.get(parent["status_id"])
            if not actual or any(
                actual.get(k) != parent[k]
                for k in ("source_url", "published_at", "description_html")
            ):
                raise SourceCurationError("curated source parent context conflict")
        key = (
            claim["sex_context"]["value"],
            binding["identity"]["canonical_athlete_id"],
        )
        if sex is not None and sex != key[0]:
            raise SourceCurationError("curated source sex conflict")
        expected = {
            "athlete_id": key[1],
            "name": binding["canonical_name"],
            "nation": binding["canonical_nation"],
        }
        actual = athletes.get(key)
        if actual is not None and not isinstance(actual, dict):
            actual = {name: getattr(actual, name) for name in expected}
        if actual is not None and actual != expected:
            raise SourceCurationError(
                "current canonical metadata contradicts curated source"
            )
        # An identity object is not a career row or prediction-history member.
        return key[0], expected, binding["method"], copy.deepcopy(_proof(binding))
    return None


def check_claim(loaded, candidate):
    binding = next(
        (
            b
            for b in loaded
            if b["method"] == candidate.get("identity_match_method")
            and b["identity"]["canonical_athlete_id"]
            == candidate.get("canonical_athlete_id")
            and b["record"]["source_claim"]["sex_context"]["value"]
            == candidate.get("sex")
            and b["record"]["source_claim"]["url"] == candidate.get("source_url")
            and b["record"]["source_claim"]["published_at"]
            == candidate.get("observed_at")
            and b["record"]["raw_literal"] == candidate.get("evidence_text")
        ),
        None,
    )
    if (
        binding is None
        or candidate.get("canonical_name") != binding["canonical_name"]
        or candidate.get("source_identity_curation") != _proof(binding)
    ):
        raise SourceCurationError("claim source/identity authority body mismatch")
    return binding


def is_scoped_claim(loaded, candidate):
    return any(
        b["record"]["raw_literal"] == candidate.get("evidence_text")
        and b["record"]["source_claim"]["url"] == candidate.get("source_url")
        for b in loaded
    )


def candidate_rows(document):
    if type(document) is not dict or type(document.get("candidates")) is not list:
        raise SourceCurationError("candidate container must contain a rows array")
    if any(type(row) is not dict for row in document["candidates"]):
        raise SourceCurationError("candidate rows must be objects")
    return document["candidates"]


def feed_rows(document):
    if type(document) is not dict or type(document.get("items")) is not list:
        raise SourceCurationError("feed container must contain an items array")
    found = {}
    for row in document["items"]:
        if (
            type(row) is not dict
            or type(row.get("status_id")) is not str
            or not row["status_id"].isdigit()
        ):
            raise SourceCurationError("feed rows require native string status IDs")
        if row["status_id"] in found:
            raise SourceCurationError("duplicate feed status ID")
        if any(
            type(row.get(field)) is not str
            for field in ["source_url", "published_at", "description_html"]
        ):
            raise SourceCurationError("feed source fields must be strings")
        found[row["status_id"]] = row
    return found


def replay_curations(loaded, candidates, feed, logical_date):
    rows = candidate_rows(candidates)
    by_status = feed_rows(feed)
    count = 0
    for row in rows:
        if row.get("identity_match_method") not in {
            METHOD,
            CONTEXT_METHOD,
        } and not is_scoped_claim(loaded, row):
            continue
        binding = check_claim(loaded, row)
        item = by_status.get(binding["record"]["source_claim"]["status_id"])
        if item is None:
            raise SourceCurationError("curated source status missing")
        matched = match_source(
            loaded,
            item=item,
            by_status=by_status,
            line=row["evidence_text"],
            sex=row["sex"],
            logical_date=logical_date,
            athletes={},
        )
        if matched is None or matched[3] != row["source_identity_curation"]:
            raise SourceCurationError("curated source claim replay mismatch")
        count += 1
    return count


def _claim_signature(row, status_field):
    if type(row) is not dict:
        raise SourceCurationError("claim rows must be objects")
    fields = [
        "sex",
        "canonical_athlete_id",
        "canonical_name",
        "source_url",
        "observed_at",
        "identity_match_method",
        status_field,
    ]
    if any(type(row.get(field)) is not str or not row[field] for field in fields):
        raise SourceCurationError(
            "claim key/status/source fields must be nonempty strings"
        )
    if row["sex"] not in {"M", "L"} or row[status_field] not in {
        "confirmed",
        "excluded",
    }:
        raise SourceCurationError("invalid claim sex/status")
    races = row.get("race_ids")
    if (
        type(races) is not list
        or not races
        or any(type(v) is not str or (v != "*" and not v.isdigit()) for v in races)
        or len(set(races)) != len(races)
        or ("*" in races and len(races) != 1)
    ):
        raise SourceCurationError("invalid claim event array")
    return tuple(row[field] for field in fields) + (tuple(races),)


def validate_overlay(loaded, candidates, announced, *, eligible_keys=None):
    """Bind the actual final consumed rows to complete candidate transformations."""
    rows = candidate_rows(candidates)
    if type(announced) is not dict or type(announced.get("entries")) is not list:
        raise SourceCurationError("announced container must contain an entries array")
    expected = {}
    for candidate in rows:
        signature = _claim_signature(candidate, "suggested_status")
        if signature in expected:
            raise SourceCurationError("duplicate candidate claim")
        expected[signature] = candidate
    supplied = set()
    for entry in announced["entries"]:
        signature = _claim_signature(entry, "status")
        if signature in supplied or signature not in expected:
            raise SourceCurationError(
                "announced claim is duplicate, extra or substituted"
            )
        supplied.add(signature)
        candidate = expected[signature]
        curated = candidate.get("identity_match_method") in {
            METHOD,
            CONTEXT_METHOD,
        } or is_scoped_claim(loaded, candidate)
        if curated:
            binding = check_claim(loaded, candidate)
            # The promoter may add native fields; derive exact permitted values
            # from immutable decision contents, never an entry's own digest label.
            check_claim(loaded, {**entry, "evidence_text": candidate["evidence_text"]})
            native = binding["identity"]
            expected_native = {
                "prediction_athlete_id": "fis:" + native["fis_competitor_id"],
                "fis_competitor_id": native["fis_competitor_id"],
                "fis_code": native["fis_code"],
            }
            if any(
                type(entry.get(k)) is not str or entry[k] != v
                for k, v in expected_native.items()
            ):
                raise SourceCurationError(
                    "announced native namespace fields differ from curated identity"
                )
            if entry.get("canonical_nation") != binding["canonical_nation"]:
                raise SourceCurationError("announced canonical nation mismatch")
        elif entry.get("source_identity_curation") is not None:
            raise SourceCurationError("unbound curation proof on generic announced row")
    missing = set(expected) - supplied
    if missing:
        if eligible_keys is None:
            raise SourceCurationError("announced roster omits complete candidate claims")
        omitted = {}
        for row in announced.get("unresolved", []):
            if row.get("kind") == "candidate_not_automatically_eligible":
                ident = row.get("candidate_id")
                if ident in omitted:
                    raise SourceCurationError("duplicate omitted candidate claim")
                omitted[ident] = row
        if set(omitted) != {expected[k]["candidate_id"] for k in missing}:
            raise SourceCurationError("omitted claim partition is incomplete or extra")
        for signature in missing:
            candidate = expected[signature]
            row = omitted[candidate["candidate_id"]]
            curated = candidate.get("identity_match_method") in {METHOD, CONTEXT_METHOD} or is_scoped_claim(loaded, candidate)
            binding = check_claim(loaded, candidate) if curated else None
            allowed_curated = binding is not None and binding.get("prediction_disposition") == "known_identity_no_accepted_prediction_history"
            expected_reason = ("resolved source identity lacks supplied prediction chronology or validated ledger route"
                               if allowed_curated else "candidate is not present in accepted prediction history")
            if ((not allowed_curated and candidate.get("identity_match_method") != "exact_full_history_name_tokens")
                    or candidate.get("confidence") != "high"
                    or (curated and not allowed_curated)
                    or (candidate["sex"], candidate["canonical_athlete_id"]) in eligible_keys
                    or row.get("reason") != expected_reason
                    or _claim_signature(row, "suggested_status") != signature
                    or row.get("evidence_text") != candidate.get("evidence_text")):
                raise SourceCurationError("omitted claim lacks independently verified normal ineligibility")
    return len(supplied)


def claim_partition(candidates, announced):
    """Summarize source claims without turning an omission into a DNS/zero."""
    count = len(candidate_rows(candidates))
    accepted = len(announced["entries"])
    omissions = [row for row in announced.get("unresolved", [])
                 if row.get("kind") == "candidate_not_automatically_eligible"]
    exceptions = [row for row in candidates.get("review_exceptions", [])
                  if row.get("relevance") != "informational"]
    return {"candidate_claims": count, "accepted_entries": accepted,
            "certified_no_prediction_history_omissions": len(omissions),
            "omission_claims": omissions, "true_unresolved_claims": exceptions,
            "true_unresolved_count": len(exceptions),
            "candidate_partition_complete": count == accepted + len(omissions),
            "global_field_completeness_certified": False}


SOURCE_INSPECTION_SCHEMA = 'nordicnumbers.xc-announced-identity-inspection/v1'
SOURCE_INSPECTION_PHASE = 'participation_identity_inspection'
SOURCE_INSPECTION_PERMISSIONS = {name:False for name in (
    'rating_generation','feature_preparation','model','prices','optimizer','publication','email')}


def inspection_markers():
    return {'participation_only':True,'phase':SOURCE_INSPECTION_PHASE,
            'permissions':dict(SOURCE_INSPECTION_PERMISSIONS)}


def validate_inspection_markers(document, participation_only):
    if type(participation_only) is not bool or type(document) is not dict:
        raise SourceCurationError('inspection phase requires an explicit boolean')
    marker_keys={'participation_only','phase','permissions'}
    if not participation_only:
        if marker_keys & set(document):
            raise SourceCurationError('full forecast cannot consume source-inspection payload')
        if document.get('schema_version')==SOURCE_INSPECTION_SCHEMA:
            raise SourceCurationError('source-inspection schema cannot confer forecast permission')
        return
    if (document.get('participation_only') is not True
            or document.get('phase')!=SOURCE_INSPECTION_PHASE):
        raise SourceCurationError('missing source-inspection phase binding')
    if document.get('schema_version')==SOURCE_INSPECTION_SCHEMA:
        allowed={'schema_version','status','logical_date','publication','automation','entries','unresolved',
                 'participation_only','phase','permissions','eligibility_holds'}
        if set(document)!=allowed or type(document.get('eligibility_holds')) is not list:
            raise SourceCurationError('closed source-inspection document fields')
        if document.get('status')!='source_inspection':
            raise SourceCurationError('invalid inspection document status')
        if type(document.get('entries')) is not list or any(type(row) is not dict or 'rating_eligibility' in row for row in document['entries']):
            raise SourceCurationError('inspection rows cannot confer prediction rating eligibility')
    permissions=document.get('permissions')
    if (type(permissions) is not dict or set(permissions)!=set(SOURCE_INSPECTION_PERMISSIONS)
            or any(type(value) is not bool or value is not False for value in permissions.values())):
        raise SourceCurationError('inspection permissions must be closed boolean FALSE values')


def decode_identity_document(raw):
    if type(raw) is not bytes or len(raw)>4*1024*1024:
        raise SourceCurationError('identity document snapshot bound/type')
    value=json.loads(raw.decode('utf8'),object_pairs_hook=_pairs,
                     parse_constant=lambda _: (_ for _ in ()).throw(SourceCurationError('nonfinite')))
    if type(value) is not dict:raise SourceCurationError('identity document must be an object')
    return value


def validate_inspection_announcement(document, participation_only):
    if participation_only is True and (type(document) is not dict or document.get('schema_version')!=SOURCE_INSPECTION_SCHEMA):
        raise SourceCurationError('inspection requires the exact source-inspection announcement schema')
    validate_inspection_markers(document,participation_only)
