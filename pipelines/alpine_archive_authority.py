"""Closed archive-reference initialization authority; no state initialization.

Only the reviewed root decision's exact bytes are trusted by the production
consumer. Facts are loaded independently of checkpoint hash claims. This module
validates supplied state and metadata; it never allocates IDs or computes Elo.
"""
from __future__ import annotations

import hashlib
import io
import json
import math
from pathlib import Path

ROOT_POLICY_SHA256 = "9253859da66d87ce588be9bdfb44247b4e6578fe5ae55e9b14735fa0f5922f5f"
CLOSED_ARCHIVE_IDS = frozenset({
    ('L', '5189'),
    ('L', '5212'),
    ('L', '5490'),
    ('L', '5895'),
    ('L', '5945'),
    ('L', '5954'),
    ('L', '6162'),
    ('L', '6226'),
    ('L', '6416'),
    ('M', '2550'),
    ('M', '5347'),
    ('M', '5478'),
    ('M', '5521'),
    ('M', '5565'),
    ('M', '5669'),
    ('M', '6335'),
    ('M', '6913'),
    ('M', '6914'),
    ('M', '6919'),
    ('M', '7042'),
    ('M', '7098'),
    ('M', '7114'),
    ('M', '7235'),
    ('M', '7896'),
    ('M', '8212'),
})
REFERENCE_SOURCE_SHA256 = {
    "M": "a005e87f15dbd4773a7f561d5f4237b607ac229d0c2aab514f0d6d31808505a9",
    "L": "14fc851d7bb39ea4e5f08c577fa3da20fd9fe2a75b42577245ed8355761ac9b3",
}
KIND = "reviewed_archive_reference_init"
PROVENANCE = "declared_reference_initialization_not_recovered_prior"
STREAMS = ("Elo", "Downhill_Elo", "Super G_Elo", "Giant Slalom_Elo", "Slalom_Elo",
           "Combined_Elo", "Tech_Elo", "Speed_Elo")
EVENT_FIELDS = ("event_id", "source_namespace", "source_event_id", "stage", "sex",
                "date", "season", "race", "discipline")
STATE_FIELDS = {"sex", "canonical_athlete_id", "ratings", "experience", "last_event", "admission_kind",
                "admission_provenance", "admission_effective_event", "admission_receipt_sha256",
                "admission_policy_record_sha256", "admission_proposal_record_sha256", "admission_decision_record_sha256",
                "archive_reference_authority", "last_stream_update_keys", "checkpoint_id", "source_row_identity",
                "source_row_sha256", "rollover_operation_receipt", "state_sha256"}
FILES = {"archive_init_policy", "archive_init_proposals", "archive_init_decisions",
         "archive_init_evidence", "archive_init_metadata"}


class ArchiveAuthorityError(ValueError):
    pass


def require(value, message):
    if not value:
        raise ArchiveAuthorityError(message)


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False,
                      allow_nan=False).encode("utf8")


def hash_value(value):
    return hashlib.sha256(canonical(value)).hexdigest()


def root_record_hash(value):
    # Issued root per-record references use the issuer's ASCII-escaped JSON;
    # bundle/state/metadata row hashes retain the separate UTF-8 contract.
    return hashlib.sha256(json.dumps(value, sort_keys=True, separators=(",", ":"),
                                    ensure_ascii=True, allow_nan=False).encode()).hexdigest()


def file_hash(path):
    h = hashlib.sha256()
    with Path(path).open("rb") as handle:
        for block in iter(lambda: handle.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def parse(data):
    def unique(pairs):
        result = {}
        for key, value in pairs:
            require(key not in result, "duplicate archive authority JSON key")
            result[key] = value
        return result
    return json.loads(data, object_pairs_hook=unique,
                      parse_constant=lambda value: (_ for _ in ()).throw(ArchiveAuthorityError("nonfinite authority JSON")))


def pinned_json(path, expected, label):
    data = Path(path).read_bytes()
    require(isinstance(expected, str) and len(expected) == 64 and hashlib.sha256(data).hexdigest() == expected,
            f"archive {label} external byte binding mismatch")
    return parse(data)


def key(row, id_field="canonical_athlete_id"):
    sex, ident = row.get("sex"), row.get(id_field)
    require(sex in {"M", "L"} and isinstance(ident, str) and ident and ident == ident.strip(),
            "invalid archive canonical identity")
    return sex, ident


def index(rows, id_field="canonical_athlete_id"):
    require(isinstance(rows, list) and all(isinstance(r, dict) for r in rows), "invalid archive authority records")
    result = {}
    for row in rows:
        k = key(row, id_field)
        require(k not in result, "duplicate archive authority identity")
        result[k] = row
    return result


def checked_initial_values(row):
    values = row.get("ratings")
    require(isinstance(values, dict) and set(values) == set(STREAMS)
            and all(type(v) in {int, float} and math.isfinite(v) and v == 1300 for v in values.values()),
            "archive provided initial values differ from reviewed eight-stream policy")
    require(type(row.get("experience")) is int and row["experience"] == 0,
            "archive scope experience must be exact integer zero")


def event_fields(value):
    require(isinstance(value, dict), "missing archive effective event")
    result = dict(value)
    if "event_id" not in result:
        result["event_id"] = f"FIS:AL:race:{result.get('source_event_id')}:final:{result.get('sex')}"
    require(all(k in result for k in EVENT_FIELDS), "incomplete archive effective event")
    return {k: result[k] for k in EVENT_FIELDS}


def authority_chain(paths):
    require(FILES <= paths.keys(), "missing archive authority byte files")
    policy = pinned_json(paths["archive_init_policy"], ROOT_POLICY_SHA256, "root policy")
    require(policy.get("schema_id") == "nordicnumbers.root-alpine-archive-prior-policy-decisions/v1"
            and policy.get("issuer") == "root"
            and policy.get("status") == "R1_R2_R3_R4_approved_for_reviewed_implementation_only"
            and policy.get("no_real_initialization_replay_or_publication_authorized") is True,
            "unsupported archive root policy domain")
    proposals = pinned_json(paths["archive_init_proposals"], policy.get("proposal_sha256"), "proposal")
    decisions = pinned_json(paths["archive_init_decisions"], policy.get("E_decisions_sha256"), "E decisions")
    evidence = pinned_json(paths["archive_init_evidence"], proposals.get("evidence_sha256"), "metadata evidence")
    records = index(policy.get("records")); proposed = index(proposals.get("records"))
    reviewed = index(decisions.get("records"), "canonical_id"); facts = index(evidence.get("records"))
    require(set(records) == set(proposed) == set(reviewed) == set(facts) == CLOSED_ARCHIVE_IDS, "archive authority identity coverage mismatch")
    for k, row in records.items():
        require(row.get("kind") == KIND and row.get("provenance") == PROVENANCE
                and row.get("prior_event") is None and row.get("last_event") is None,
                "archive authority is not declared reference initialization")
        require(row.get("proposal_record_sha256") == root_record_hash(proposed[k])
                and row.get("E_decision_record_sha256") == root_record_hash(reviewed[k]),
                "archive per-ID proposal/decision mismatch")
        require(row.get("source_identity_key") == proposed[k].get("source_identity_key") == facts[k].get("source_identity_key")
                and event_fields(row.get("effective_event")) == event_fields(proposed[k].get("first_own_eligible_event"))
                == event_fields(reviewed[k].get("first_eligible_event")) == event_fields(facts[k].get("first_own_eligible_event")),
                "archive authority source/effective-event mismatch")
        checked_initial_values(row)
    policy = dict(policy)
    policy["_verified_evidence_sha256"] = proposals["evidence_sha256"]
    return policy, records, proposed, reviewed, facts


def same(left, right):
    return canonical(left) == canonical(right)


def birthday(value):
    from datetime import date
    require(isinstance(value, str), "archive reference DOB is not text")
    try:
        return date.fromisoformat(value[:10]).isoformat()
    except ValueError as exc:
        raise ArchiveAuthorityError("invalid archive reference DOB") from exc


def reference_stream(spec):
    from contextlib import contextmanager
    import re
    import subprocess

    @contextmanager
    def opened():
        if isinstance(spec, (str, Path)):
            with Path(spec).open("rb") as handle:
                yield handle
            return
        require(isinstance(spec, dict), "invalid archive external reference source")
        if "git_repository" not in spec:
            require(set(spec) <= {"path", "sha256", "source_path"} and "path" in spec, "invalid archive file reference descriptor")
            with Path(spec["path"]).open("rb") as handle:
                yield handle
            return
        require(set(spec) <= {"git_repository", "git_revision", "source_path", "sha256"}
                and all(k in spec for k in ("git_repository", "git_revision", "source_path"))
                and isinstance(spec["git_revision"], str) and re.fullmatch(r"[a-f0-9]{40}", spec["git_revision"])
                and spec["source_path"] in ("elo/python/alpine/polars/excel365/all_men_scrape.csv", "elo/python/alpine/polars/excel365/all_ladies_scrape.csv"),
                "invalid archive Git reference descriptor")
        proc = subprocess.Popen(["git", "-C", str(Path(spec["git_repository"]).resolve()), "show",
                                 spec["git_revision"] + ":" + spec["source_path"]], stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        try:
            yield proc.stdout
            require(proc.wait() == 0, "cannot read archive reference Git object")
        finally:
            proc.stdout.close()
            if proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    proc.kill(); proc.wait()
            proc.stderr.close()
    return opened()


class _DigestingReference(io.RawIOBase):
    """Bounded adapter: hash exactly the bytes delivered to the CSV decoder.

    The caller owns the source descriptor. Closing this adapter never reopens
    the path or closes an unrelated descriptor; reference_stream owns cleanup.
    """
    def __init__(self, source):
        super().__init__()
        self.source = source
        self.digest = hashlib.sha256()
        self.at_eof = False

    def readable(self):
        return True

    def readinto(self, buffer):
        block = self.source.read(len(buffer))
        if not block:
            self.at_eof = True
            return 0
        self.digest.update(block)
        buffer[:len(block)] = block
        return len(block)


def reference_rows(paths, targets, limits):
    import csv
    require(set(limits) == set(targets) and all(type(v[1]) is int and v[1] > 0 for v in limits.values()),
            "archive reference row limits require trusted decision counts")
    result = {k: [] for k in targets}
    for sex in {k[0] for k in targets}:
        require(sex in paths, "external pinned archive reference source required")
        spec = paths[sex]
        if isinstance(spec, dict):
            require(spec.get("sha256", REFERENCE_SOURCE_SHA256[sex]) == REFERENCE_SOURCE_SHA256[sex], "archive claimed reference hash mismatch")
            expected_path = f"elo/python/alpine/polars/excel365/all_{'men' if sex == 'M' else 'ladies'}_scrape.csv"
            require(spec.get("source_path", expected_path) == expected_path, "archive reference sex/path mismatch")
        with reference_stream(spec) as binary:
            consumed = _DigestingReference(binary)
            text = io.TextIOWrapper(io.BufferedReader(consumed), encoding="utf-8-sig", newline="")
            try:
                reader = csv.DictReader(text)
                require(reader.fieldnames and len(reader.fieldnames) == len(set(reader.fieldnames))
                        and {"ID", "Sex", "Date", "Skier", "Nation", "Birthday"} <= set(reader.fieldnames),
                        "invalid archive reference header")
                for row in reader:
                    k = sex, row.get("ID")
                    if k not in targets:
                        continue
                    require(None not in row and row.get("Sex") == sex, "archive reference sex/width mismatch")
                    if row["Date"] >= limits[k][0]:
                        continue
                    # The same count was already required after parsing. Enforce
                    # its upper bound while reading, before unverified rows grow.
                    require(len(result[k]) < limits[k][1], "archive reference exceeds reviewed metadata row budget")
                    result[k].append({"line": reader.line_num, "full_row_sha256": hash_value(row), "row": row})
                require(consumed.at_eof and consumed.digest.hexdigest() == REFERENCE_SOURCE_SHA256[sex],
                        "archive external reference source bytes changed")
            finally:
                text.close()
    return result


class ArchiveAuthority:
    def __init__(self, paths, references=None):
        import os
        from collections import Counter
        policy, self.records, proposed, reviewed, facts = authority_chain(paths)
        mp = Path(paths["archive_init_metadata"])
        metadata_bytes = mp.read_bytes()
        metadata = [parse(line) for line in metadata_bytes.splitlines() if line.strip()] if mp.suffix == ".jsonl" else parse(metadata_bytes)
        if isinstance(metadata, dict):
            require(metadata.get("schema_version") == "nordicnumbers.alpine-archive-init-metadata/v1", "unknown archive metadata schema")
            metadata = metadata.get("records")
        self.metadata = index(metadata)
        require(bool(self.metadata) and self.metadata.keys() <= self.records.keys(), "unlisted archive metadata identity")
        if references is None:
            config = os.environ.get("NORDIC_ALPINE_ARCHIVE_REFERENCES", "")
            references = parse(Path(config).read_bytes()) if config else {
                s: os.environ.get(f"NORDIC_ALPINE_ARCHIVE_{g}_REFERENCE", "") for s, g in (("M", "MEN"), ("L", "LADIES"))}
        require(isinstance(references, dict), "archive external reference mapping required")
        self.references = {}
        for sex in {k[0] for k in self.metadata}:
            spec = references.get(sex)
            if isinstance(spec, (str, Path)) and str(spec):
                self.references[sex] = str(Path(spec).resolve())
            elif isinstance(spec, dict):
                normalized = dict(spec)
                for field in ("path", "git_repository"):
                    if field in normalized:
                        require(isinstance(normalized[field], (str, Path)), "archive reference path must be text")
                        normalized[field] = str(Path(normalized[field]).resolve())
                self.references[sex] = normalized
        self.reference_paths = {s: Path(v) for s, v in self.references.items() if isinstance(v, (str, Path))}
        raw = reference_rows(self.references, self.metadata,
                             {k: (self.records[k]["effective_event"]["date"], reviewed[k]["earlier_reference_rows"])
                              for k in self.metadata})
        self.facts = facts
        for k, item in self.metadata.items():
            record = self.records[k]; prop = proposed[k]; decision = reviewed[k]; fact = facts[k]
            effective = record["effective_event"]
            earlier = [r for r in raw[k] if r["row"]["Date"] < effective["date"]]
            require(earlier and len(earlier) == decision.get("earlier_reference_rows"), "archive earlier reference coverage mismatch")
            groups = dict(Counter(birthday(r["row"]["Birthday"]) for r in earlier))
            require(same(groups, decision.get("reference_DOB_groups"))
                    and sorted(groups) == prop.get("all_reference_birthday_values"), "archive raw DOB groups changed")
            selected = max(earlier, key=lambda r: r["row"]["Date"])
            require(sum(r["row"]["Date"] == selected["row"]["Date"] for r in earlier) == 1, "ambiguous archive selected reference")
            ref = record.get("reference_metadata")
            expected_ref = {"path": prop["reference_seed_path"], "line": selected["line"],
                            "full_row_sha256": selected["full_row_sha256"], "date": selected["row"]["Date"], "not_prior_rating_event": True}
            require(same(ref, expected_ref) and selected["line"] == prop.get("reference_seed_line")
                    == decision.get("selected_reference_line") and selected["full_row_sha256"] == prop.get("reference_seed_full_row_sha256"),
                    "archive selected raw reference binding mismatch")
            require(selected["row"]["Skier"] == prop.get("accepted_canonical_name")
                    and selected["row"]["Nation"] == prop.get("accepted_canonical_nation"), "archive reference metadata changed")
            known = fact.get("official_biography", {})
            bio = {"official_name": known.get("name"), "fis_code": fact.get("fis_code"),
                   "official_nation_code": known.get("nation_code"), "sex": k[0],
                   "official_birthdate_iso": known.get("birthdate_iso"),
                   "official_birth_year": known.get("birth_year"), "official_birthdate_precision": known.get("precision")}
            case = record.get("policy_case")
            if case == "R1":
                require(decision.get("recommendation") == "R1_reference_domain_policy_with_conditions"
                        and prop.get("mechanical_current_domain") == "pass" and len(groups) == 1, "archive R1 domain mismatch")
                subset = earlier
            elif case == "R2":
                require(k == ("L", "5945") and decision.get("recommendation") == "R2_three_official_DOB_subset_exception"
                        and bio["official_birthdate_iso"] == "2006-11-15", "archive R2 exception scope mismatch")
                subset = [r for r in earlier if birthday(r["row"]["Birthday"]) == bio["official_birthdate_iso"]]
                require(len(earlier) == 7 and len(subset) == 3, "archive R2 must preserve seven rows/exact three-row metadata subset")
            elif case == "R3":
                require(k == ("L", "6226") and decision.get("recommendation") == "R3_official_DOB_state_only_exception"
                        and bio["official_birthdate_iso"] == "2007-06-26", "archive R3 exception scope mismatch")
                subset = [r for r in earlier if birthday(r["row"]["Birthday"]) == bio["official_birthdate_iso"]]
                require(len(earlier) == 6 and not subset, "archive R3 must preserve six conflicting rows without a fabricated matching reference")
            else:
                raise ArchiveAuthorityError("unknown archive policy case")
            conditions = record.get("metadata_conditions_to_preserve")
            require(same(conditions, decision.get("metadata_flags")) and same(conditions, fact.get("metadata_flags")), "archive metadata qualifications changed")
            expected = {"sex": k[0], "canonical_athlete_id": k[1], "source_identity_key": record["source_identity_key"],
                        "policy_case": case, "effective_event": event_fields(effective), "policy_sha256": ROOT_POLICY_SHA256,
                        "policy_record_sha256": root_record_hash(record), "proposal_sha256": policy["proposal_sha256"],
                        "proposal_record_sha256": root_record_hash(prop), "decisions_sha256": policy["E_decisions_sha256"],
                        "decision_record_sha256": root_record_hash(decision), "evidence_sha256": policy["_verified_evidence_sha256"],
                        "reference_source_sha256": REFERENCE_SOURCE_SHA256[k[0]], "selected_reference_line": selected["line"],
                        "selected_reference_full_row_sha256": selected["full_row_sha256"], "raw_reference_rows": earlier,
                        "raw_reference_rowset_sha256": hash_value(earlier), "eligible_metadata_subset": subset,
                        "eligible_metadata_subset_sha256": hash_value(subset), "eligible_metadata_subset_count": len(subset),
                        "official_biography": bio, "official_biography_sha256": known.get("sha256"), "metadata_conditions": conditions}
            require(same(item, expected), "archive descriptor differs from independently loaded policy/reference/bio authority")
        self.receipt = {"kind": KIND, "consumer_source_sha256": file_hash(Path(__file__)), "policy_sha256": ROOT_POLICY_SHA256,
                        "authority_files": {"archive_init_policy": ROOT_POLICY_SHA256,
                                            "archive_init_proposals": policy["proposal_sha256"],
                                            "archive_init_decisions": policy["E_decisions_sha256"],
                                            "archive_init_evidence": policy["_verified_evidence_sha256"],
                                            "archive_init_metadata": hashlib.sha256(metadata_bytes).hexdigest()},
                        "reference_source_sha256": {s: REFERENCE_SOURCE_SHA256[s] for s in self.references},
                        "reference_source_bindings": {s: {"source": str(v) if isinstance(v, Path) else v, "sha256": REFERENCE_SOURCE_SHA256[s]} for s, v in self.references.items()},
                        "metadata_records": len(self.metadata),
                        "biography_authority": "root-pinned independently reviewed evidence fields/body digest; raw biography parsing belongs to producer review"}

    def validate_observations(self, observations):
        # A source identity cannot evade its first-event boundary by changing
        # canonical IDs between events while keeping self-consistent row hashes.
        sources = {(k[0], r["source_identity_key"].split(":")[-1]): k for k, r in self.records.items()}
        own = {k: [] for k in self.metadata}
        for row in observations:
            source = row.get("sex"), row.get("fis_competitor_id")
            canonical_key = row.get("sex"), row.get("canonical_athlete_id")
            if source in sources:
                expected = sources[source]
                require(row.get("fis_code") == self.facts[expected].get("fis_code")
                        and (row.get("canonical_athlete_id") == expected[1]
                             or (not row.get("elo_eligible") and row.get("canonical_athlete_id") is None)),
                        "archive source identity changes canonical binding across observations")
                if row.get("elo_eligible") and expected in own:
                    own[expected].append(row)
            if canonical_key in self.records:
                require(source in sources and sources[source] == canonical_key, "archive canonical ID used by unbound source identity")
        for k, rows in own.items():
            require(rows, "archive initializer has no own eligible observation")
            first = min(rows, key=lambda r: (r["date"], r["race"], r["event_id"]))
            require(same({f: first.get(f) for f in EVENT_FIELDS}, event_fields(self.records[k]["effective_event"])),
                    "archive effective event is not first own eligible observation")

    def validate_checkpoint(self, row, registry):
        k = key(row)
        require(set(row) == STATE_FIELDS, "unsupported archive checkpoint fields")
        require({"last_event", "source_row_identity", "source_row_sha256", "admission_kind", "admission_provenance",
                 "admission_receipt_sha256", "admission_effective_event", "admission_policy_record_sha256",
                 "admission_proposal_record_sha256", "admission_decision_record_sha256", "archive_reference_authority"} <= row.keys(),
                "incomplete explicit archive checkpoint declaration")
        require(k in self.metadata, "unlisted archive checkpoint identity")
        record = self.records[k]; meta = self.metadata[k]
        require(row.get("admission_kind") == KIND and row.get("admission_provenance") == PROVENANCE
                and row.get("last_event") is None and row.get("source_row_identity") is None
                and row.get("source_row_sha256") is None, "archive declaration must not invent a prior event or row")
        checked_initial_values(row)
        require(same(row.get("last_stream_update_keys"), {s: None for s in STREAMS})
                and row.get("checkpoint_id") == "archive-declared:" + root_record_hash(record)
                and same(row.get("rollover_operation_receipt"), {"operation": "none_declared_reference_scope_init"}),
                "archive checkpoint invents stream history or a transform")
        require(row.get("admission_receipt_sha256") == ROOT_POLICY_SHA256
                and row.get("admission_policy_record_sha256") == root_record_hash(record)
                and row.get("admission_proposal_record_sha256") == record["proposal_record_sha256"]
                and row.get("admission_decision_record_sha256") == record["E_decision_record_sha256"], "archive checkpoint authority record mismatch")
        require(same(row.get("archive_reference_authority"), meta)
                and same(row.get("admission_effective_event"), event_fields(record["effective_event"])), "archive checkpoint metadata/effective event mismatch")
        ev = event_fields(record["effective_event"])
        require(ev["event_id"] in registry and all(type(ev[f]) is type(registry[ev["event_id"]].get(f))
                and ev[f] == registry[ev["event_id"]].get(f) for f in EVENT_FIELDS)
                and registry[ev["event_id"]].get("source_sha256") == record["effective_event"]["source_body_sha256"],
                "archive effective source event/body authority mismatch")

    def validate_first_transition(self, before, transition, registry):
        self.validate_checkpoint(before, registry)
        k = key(before); record = self.records[k]
        require(same({f: transition.get(f) for f in EVENT_FIELDS}, event_fields(record["effective_event"]))
                and transition.get("fis_competitor_id") == record["source_identity_key"].split(":")[-1]
                and transition.get("fis_code") == self.facts[k].get("fis_code"), "archive first transition is not its exact bound own event/identity")
