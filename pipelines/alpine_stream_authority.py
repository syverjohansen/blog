"""Read-only authority for scoped Alpine mixed-provenance checkpoints.

No initializer, replay, rating update or model entry point. Provided checkpoint
values are checked only on demand; loading source metadata creates no vectors.
"""
from __future__ import annotations

from collections import Counter
from contextlib import contextmanager
import csv
import hashlib
import math
import os
from pathlib import Path
import re
import subprocess

if __package__:
    from . import alpine_archive_authority as a
else:
    import alpine_archive_authority as a

POLICY_SHA256 = "17f22aabfe3f1c05a3432bfe3fbd21d822783450786fd46d71c943c75f59f06c"
SELECTION_REQUIRED_POLICIES = frozenset({POLICY_SHA256})
SCOPE_SHA256 = "1ce54c718899d875db67fb30b6d9557e36cd93d76f79746cef5d970c75ef1895"
HISTORY_SHA256 = {"M": "3574cb4f12ff19fd16a5493ba43a433d7b76d851079a26b686f4165a3f625558",
                  "L": "bd77f212566c16d38fd4f15149a744c24cb1a212585315fc243a7a1e170c0657"}
RULE_SHA256 = "6b186b9f586762ac5757247b8746566d284e2ef91fe843ca215c01452173aed7"
REPRESENTATION = "reviewed_stream_cells/v1"
OBSERVED = "observed_accepted_finite_cell"
DECLARED = "declared_legacy_blank_BASE"
ROLLOVER = "delayed_previous_season_offseason_from_Pelo_once"
DIRECT = "identity_from_latest_Elo"
STREAMS = {"Elo": None, "Downhill_Elo": {"Downhill"}, "Super G_Elo": {"Super G"},
           "Giant Slalom_Elo": {"Giant Slalom"}, "Slalom_Elo": {"Slalom"},
           "Combined_Elo": {"Combined"}, "Tech_Elo": {"Slalom", "Giant Slalom"},
           "Speed_Elo": {"Downhill", "Super G"}}
PREVIOUS = {s: s.replace("Elo", "Pelo") for s in STREAMS}
FILES = {"stream_checkpoint_policy", "stream_checkpoint_proposal", "stream_checkpoint_evidence",
         "stream_checkpoint_metadata", "checkpoint_scope_policy", "state_coverage"}
IMMUTABLE = ("checkpoint_representation", "stream_checkpoint_policy_sha256", "stream_checkpoint_record_sha256",
             "stream_checkpoint_metadata", "stream_cell_provenance")


class StreamAuthorityError(ValueError):
    pass


def require(ok, message):
    if not ok:
        raise StreamAuthorityError(message)


def integer(value):
    require(isinstance(value, str) and re.fullmatch(r"[0-9]+", value) is not None, "invalid stream source integer")
    require(str(int(value)) == value, "noncanonical stream source integer")
    return int(value)


def cell_status(value):
    if not isinstance(value, str):
        return "missing"
    if not value.strip():
        return "blank"
    try:
        return "finite" if math.isfinite(float(value)) else "nonfinite"
    except ValueError:
        return "malformed"


def order(row):
    return row["Date"], integer(row["Season"]), integer(row["Race"])


def source_path(sex):
    return f"elo/python/alpine/polars/excel365/{'men' if sex == 'M' else 'ladies'}_chrono.csv"


def source_record(row, line, revision, path, column=None):
    result = {"revision": revision, "source_path": path, "csv_line": line,
              "full_row_sha256": a.hash_value(row), "date": row["Date"], "season": integer(row["Season"]),
              "race": integer(row["Race"]), "event": row["Event"], "discipline": row["Distance"]}
    if column is not None:
        result.update(column=column, raw_value=row.get(column), cell_status=cell_status(row.get(column)))
    return result


@contextmanager
def history_stream(spec, sex, revision):
    """Open one exact external source; the consumer hashes what CSV consumes."""
    if isinstance(spec, (str, Path)):
        with Path(spec).open("rb") as handle:
            yield handle
        return
    require(isinstance(spec, dict) and spec.get("sha256") == HISTORY_SHA256[sex], "stream external history binding missing")
    if "git_repository" not in spec:
        require(set(spec) <= {"path", "sha256", "source_path"} and "path" in spec
                and spec.get("source_path", source_path(sex)) == source_path(sex), "invalid stream file descriptor")
        with Path(spec["path"]).open("rb") as handle:
            yield handle
        return
    require(set(spec) == {"git_repository", "git_revision", "source_path", "sha256"}
            and isinstance(spec["git_revision"], str) and re.fullmatch(r"[a-f0-9]{40}", spec["git_revision"])
            and spec["git_revision"] == revision and spec["source_path"] == source_path(sex), "invalid stream Git descriptor")
    proc = subprocess.Popen(["git", "-C", str(Path(spec["git_repository"]).resolve()), "show",
                             spec["git_revision"] + ":" + spec["source_path"]], stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    try:
        yield proc.stdout
        require(proc.wait() == 0, "cannot read stream history Git object")
    finally:
        proc.stdout.close()
        if proc.poll() is None:
            proc.terminate()
            try:
                proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                proc.kill(); proc.wait()
        proc.stderr.close()


def index_records(value, label):
    require(isinstance(value, list) and all(isinstance(r, dict) for r in value), f"invalid stream {label} records")
    indexed = {a.key(r): r for r in value}
    require(len(indexed) == len(value), f"duplicate stream {label} identity")
    return indexed


class StreamAuthority:
    def __init__(self, paths, observations, histories=None, selection_proof_sha256=None, reconciliation=None):
        require(FILES <= paths.keys(), "missing stream/scope authority files")
        self.reconciliation = reconciliation
        if reconciliation is not None:
            if __package__:
                from . import alpine_reconciliation_authority as recon
            else:
                import alpine_reconciliation_authority as recon
            require(isinstance(reconciliation, recon.ReconciliationAuthority)
                    and reconciliation.receipt['policy_sha256'] == recon.R_SHA,
                    'expanded stream requires independently verified reconciliation')
            self.policy_sha256, self.scope_sha256 = recon.S_SHA, recon.C_SHA
        else:
            self.policy_sha256, self.scope_sha256 = POLICY_SHA256, SCOPE_SHA256
        policy = a.pinned_json(paths["stream_checkpoint_policy"], self.policy_sha256, "stream policy")
        self.scope = a.pinned_json(paths["checkpoint_scope_policy"], self.scope_sha256, "checkpoint scope")
        evidence = a.pinned_json(paths["stream_checkpoint_evidence"], policy["evidence_sha256"], "stream evidence")
        proposal = a.pinned_json(paths["stream_checkpoint_proposal"], policy["proposal_sha256"], "stream proposal")
        require(policy.get("schema_id") == ("nordicnumbers.root-alpine-stream-checkpoint-policy/v2" if reconciliation else "nordicnumbers.root-alpine-stream-checkpoint-policy/v1")
                and policy.get("issuer") == "root" and policy.get("status") == "approved_for_reviewed_implementation_only"
                and all(policy.get(k) is False for k in ("real_checkpoint_vectors_generated", "real_rating_initialization_or_replay_authorized", "production_activation_authorized")),
                "wrong stream policy role")
        self.revision = policy["accepted_revision"]
        require(self.revision == evidence["source_revision"] == (proposal["stream_evidence_extension"]["selected_row"]["revision"] if reconciliation else proposal["scope"]["accepted_revision"]), "stream source vintage mismatch")
        self.records = index_records(policy["records"], "policy")
        self.evidence = index_records(evidence["records"], "evidence")
        if reconciliation is not None:
            base = reconciliation.control_json('base_stream_control:policy')
            original = index_records(base['records'], 'original247')
            require(set(self.records) == set(original) | {recon.IDENTITY}
                    and all(a.same(self.records[k], original[k]) for k in original)
                    and set(self.evidence) == set(original), 'expanded stream changed base247 authority')
            require(policy['base_authority_spec']['policy']['sha256'] == POLICY_SHA256
                    and policy['identity_reconciliation_policy']['sha256'] == recon.R_SHA
                    and a.same(proposal, reconciliation.metadata), 'expanded stream reconciliation tuple mismatch')
            self.evidence[recon.IDENTITY] = reconciliation.metadata['stream_evidence_extension']
        require(set(self.records) == set(self.evidence) and self.records, "stream authority keyset mismatch")
        meta_bytes = paths["stream_checkpoint_metadata"].read_bytes()
        metadata = a.parse(meta_bytes)
        require(metadata.get("schema_version") == "nordicnumbers.alpine-stream-checkpoint-metadata/v1", "unknown stream metadata schema")
        self.metadata = index_records(metadata["records"], "metadata")
        require(set(self.metadata) == set(self.records), "stream metadata keyset mismatch")
        if histories is None:
            text = os.environ.get("NORDIC_ALPINE_STREAM_HISTORIES")
            histories = a.parse(text.encode()) if text else {}
        require(isinstance(histories, dict) and set(histories) == {"M", "L"}, "external pinned M/L stream histories required")
        self.histories = {}
        for sex, spec in histories.items():
            if isinstance(spec, (str, Path)):
                spec = str(Path(spec).resolve())
            else:
                require(isinstance(spec, dict), "invalid stream history source")
                spec = dict(spec)
                for k in ("path", "git_repository"):
                    if k in spec:
                        spec[k] = str(Path(spec[k]).resolve())
            self.histories[sex] = spec
        self.own = {k: [] for k in self.records}
        for r in observations:
            key = (r["sex"], r.get("canonical_athlete_id"))
            if key in self.own and r["elo_eligible"]:
                self.own[key].append(r)
        require(all(self.own.values()), "stream authority identity absent from eligible field")
        if __package__:
            from . import alpine_selection_authority as selection_api
        else:
            import alpine_selection_authority as selection_api
        self.selection = None
        if any(k.startswith('checkpoint_selection_') for k in paths):
            try:
                self.selection = selection_api.SelectionAuthority(paths, policy, self.revision, STREAMS, source_record, integer, source_path, HISTORY_SHA256, selection_proof_sha256, reconciliation=reconciliation)
            except selection_api.SelectionAuthorityError as exc:
                raise StreamAuthorityError(str(exc)) from exc
        # fa19 is required for this exact root17f production scope; historical
        # synthetic/ordinary unscoped interfaces keep their old strict contract.
        require(self.selection is not None or (reconciliation is None and POLICY_SHA256 not in SELECTION_REQUIRED_POLICIES),
                'root17f checkpoint requires fa19 selection authority')
        try:
            self.sources, self.prefix_hashes = self.scan_histories()
            selection_receipt = self.selection.finish() if self.selection is not None else None
        except selection_api.SelectionAuthorityError as exc:
            raise StreamAuthorityError(str(exc)) from exc
        counts = Counter()
        for key, approved in self.records.items():
            ev = self.evidence[key]; src = self.sources[key]; row = src["row"]
            integer(row["Exp"])
            require(approved["identity_evidence_record_sha256"] == a.hash_value(ev)
                    and a.same(approved["selected_row"], ev["selected_row"])
                    and a.same(approved["selected_row"], source_record(row, src["line"], self.revision, source_path(key[0])))
                    and approved.get("preserve_original_experience_and_identity_metadata") is True, "stream selected source authority mismatch")
            require(row["Date"] < min(r["date"] for r in self.own[key]), "stream checkpoint source not before first own event")
            occurrences = [{k: r[k] for k in ("source_event_id", "date", "discipline", "source_sha256")} for r in self.own[key]]
            require(a.same(occurrences, ev["own_scope_occurrences"]), "stream own field/source evidence changed")
            transform = ROLLOVER if row["Event"] == "Offseason" and integer(row["Season"]) == 2026 else DIRECT
            require(approved["transform"] == transform and ev["legacy_rollover_branch"] is (transform == ROLLOVER), "stream transform authority mismatch")
            pc = {c["stream"]: c for c in approved["cells"]}; ec = {c["stream"]: c for c in ev["cells"]}
            require(len(pc) == len(approved["cells"]) == len(ec) == len(ev["cells"]) == 8 and set(pc) == set(ec) == set(STREAMS), "incomplete stream cell authority")
            cells = {}
            for stream in STREAMS:
                col = PREVIOUS[stream] if transform == ROLLOVER else stream
                raw = row.get(col); status = cell_status(raw)
                require(status in {"finite", "blank"}, "malformed/nonfinite/missing selected stream cell")
                proof = ec[stream]; stats = src["stats"][stream]; ap = pc[stream]
                selected_cell = source_record(row, src["line"], self.revision, source_path(key[0]), col)
                if reconciliation is not None and key == recon.IDENTITY:
                    require(proof.get('selected_cell_encoding') == 'source_text_sha256_no_value/v1', 'unknown extension cell encoding')
                    selected_cell['raw_value_sha256'] = hashlib.sha256(selected_cell.pop('raw_value').encode('utf8')).hexdigest()
                require(a.same(proof["selected_cell"], selected_cell)
                        and ap["source_column"] == col and ap["source_row_sha256"] == a.hash_value(row)
                        and ap["source_cell_evidence_sha256"] == a.hash_value(proof), "stream raw cell authority mismatch")
                require(type(proof["earlier_finite_same_column_count"]) is int
                        and proof["earlier_finite_same_column_count"] == stats[col]
                        and type(proof["earlier_finite_either_column_count"]) is int
                        and proof["earlier_finite_either_column_count"] == stats[stream] + stats[PREVIOUS[stream]]
                        and type(proof["accepted_stream_participation_rows"]) is int
                        and proof["accepted_stream_participation_rows"] == stats["updates"]
                        and a.same(proof["latest_accepted_stream_participation"], stats["last"])
                        and proof["never_observed_stream_participation_in_primary_prefix"] is (stats["updates"] == 0), "stream earlier finite/participation proof mismatch")
                if status == "blank":
                    require(stats[stream] + stats[PREVIOUS[stream]] == 0 and stats["updates"] == 0, "blank stream has earlier finite/participation; no forwardfill")
                tag = OBSERVED if status == "finite" else DECLARED
                require(ap["approved_origin_tag"] == tag and ap["actual_value_or_state_generated"] is False, "stream origin authority mismatch")
                counts[status] += 1
                cells[stream] = {"origin_tag": tag, "source_column": col, "source_cell_evidence_sha256": a.hash_value(proof),
                                 "source_row_sha256": a.hash_value(row), "raw_value": raw, "transform": transform,
                                 "transform_applied_once": False, "derived_value_status": "pending_released_transform",
                                 "last_accepted_prefix_stream_update": stats["last"],
                                 "earlier_finite_either_column_count": stats[stream] + stats[PREVIOUS[stream]],
                                 "accepted_stream_participation_rows": stats["updates"]}
            expected = {"sex": key[0], "canonical_athlete_id": key[1], "representation": REPRESENTATION,
                        "policy_sha256": self.policy_sha256, "policy_record_sha256": a.root_record_hash(approved),
                        "evidence_sha256": policy["evidence_sha256"], "identity_evidence_record_sha256": a.hash_value(ev),
                        "source_history_sha256": HISTORY_SHA256[key[0]], "source_rule_sha256": RULE_SHA256,
                        "selected_row": approved["selected_row"], "selected_raw_record_sha256": src["raw_sha256"],
                        "source_experience": row["Exp"], "transform": transform, "cells": cells}
            require(a.same(self.metadata[key], expected), "stream descriptor differs from independently consumed source/authority")
        require(a.same(dict(counts), policy["counts"]), "stream authority cell counts mismatch")
        self.receipt = {"schema_version": "nordicnumbers.alpine-stream-consumer-authority/v1", "policy_sha256": self.policy_sha256,
                        "scope_policy_sha256": self.scope_sha256, "source_revision": self.revision,
                        "source_history_sha256": HISTORY_SHA256, "source_rule_sha256": RULE_SHA256,
                        "history_bindings": self.histories, "prefix_bytes_sha256": self.prefix_hashes,
                        "metadata_sha256": hashlib.sha256(meta_bytes).hexdigest(), "evidence_sha256": policy["evidence_sha256"],
                        "proposal_sha256": policy["proposal_sha256"], "identities": len(self.records), "cell_counts": dict(counts),
                        "consumer_sha256": a.file_hash(Path(__file__)), "causal_prefix_certified": False,
                        "selection_authority": selection_receipt}

    def scan_histories(self):
        sources = {}; prefixes = {}
        for sex in ("M", "L"):
            target = {k: v for k, v in self.records.items() if k[0] == sex}
            stats = {k: {s: {s: 0, PREVIOUS[s]: 0, "updates": 0, "last": None} for s in STREAMS} for k in target}
            selected_counts = Counter(); last_orders = {}; prefix = hashlib.sha256()
            with history_stream(self.histories[sex], sex, self.revision) as binary:
                h = hashlib.sha256(); raw_record = []
                def lines():
                    for b in binary:
                        h.update(b); raw_record.append(b)
                        yield b.decode("utf-8-sig")
                reader = csv.DictReader(lines()); fields = reader.fieldnames
                require(fields and len(set(fields)) == len(fields) and {"ID", "Sex", "Date", "Season", "Race", "Event", "Distance", "Exp", *STREAMS, *PREVIOUS.values()} <= set(fields), "invalid stream history header")
                prefix.update(b"".join(raw_record)); raw_record.clear()
                while True:
                    record_line = reader.line_num + 1
                    try:
                        row = next(reader)
                    except StopIteration:
                        break
                    raw = b"".join(raw_record); raw_record.clear()
                    require(None not in row and all(v is not None for v in row.values()) and row["Sex"] == sex, "malformed stream history row")
                    if integer(row["Season"]) >= 2027:
                        continue
                    prefix.update(raw)
                    if self.selection is not None:
                        self.selection.observe(sex, row, record_line, raw)
                    key = sex, row["ID"]
                    if key not in target:
                        continue
                    p = target[key]["selected_row"]; o = order(row); expected_order = p["date"], p["season"], p["race"]
                    last_orders[key] = max(last_orders.get(key, o), o)
                    if o == expected_order:
                        selected_counts[key] += 1
                        sources[key] = {"row": row, "line": record_line, "raw_sha256": hashlib.sha256(raw).hexdigest(), "stats": stats[key]}
                    for stream, disciplines in STREAMS.items():
                        st = stats[key][stream]
                        if o < expected_order:
                            for col in (stream, PREVIOUS[stream]):
                                kind = cell_status(row.get(col))
                                require(kind in {"finite", "blank"}, "malformed/nonfinite earlier stream cell")
                                st[col] += kind == "finite"
                        if row["Event"] != "Offseason" and (disciplines is None or row["Distance"] in disciplines):
                            st["updates"] += 1
                            candidate = source_record(row, record_line, self.revision, source_path(sex))
                            if st["last"] is None or (o, record_line) > ((st["last"]["date"], st["last"]["season"], st["last"]["race"]), st["last"]["csv_line"]):
                                st["last"] = candidate
                require(h.hexdigest() == HISTORY_SHA256[sex], "stream consumed history bytes changed")
            for key, p in target.items():
                require(selected_counts[key] == 1 and self.evidence[key]["selected_row_identical_order_count"] == 1
                        and last_orders.get(key) == (p["selected_row"]["date"], p["selected_row"]["season"], p["selected_row"]["race"]), "stream latest checkpoint ambiguous/missing/outdated")
            prefixes[sex] = prefix.hexdigest()
        return sources, prefixes

    def validate_checkpoint(self, state):
        require(set(state) == {"sex","canonical_athlete_id","ratings","experience","last_event","last_stream_update_keys","checkpoint_id","source_row_identity","source_row_sha256","rollover_operation_receipt","admission_receipt_sha256","state_sha256",*IMMUTABLE}, "unexpected stream checkpoint fields")
        key = a.key(state)
        require(key in self.records, "unapproved stream checkpoint identity")
        d = self.metadata[key]; source = self.sources[key]; row = source["row"]
        require(state.get("checkpoint_representation") == REPRESENTATION
                and state.get("stream_checkpoint_policy_sha256") == self.policy_sha256
                and state.get("stream_checkpoint_record_sha256") == d["policy_record_sha256"]
                and a.same(state.get("stream_checkpoint_metadata"), d), "stream checkpoint authority metadata changed")
        require(type(state.get("experience")) is int and state["experience"] == integer(row["Exp"]), "stream checkpoint experience changed")
        identity = {"history_sha256": HISTORY_SHA256[key[0]], "line": source["line"]}
        prior = {"event_id": f"accepted-history:{HISTORY_SHA256[key[0]]}:line:{source['line']}", "source_namespace": "accepted-history",
                 "source_event_id": f"{HISTORY_SHA256[key[0]]}:line:{source['line']}", "stage": "checkpoint", "sex": key[0],
                 "date": row["Date"], "season": integer(row["Season"]), "race": integer(row["Race"]), "discipline": row["Distance"]}
        require(a.same(state.get("source_row_identity"), identity) and state.get("source_row_sha256") == source["raw_sha256"]
                and state.get("checkpoint_id") == a.hash_value({"sex":key[0],"source_history_sha256":HISTORY_SHA256[key[0]],"cutoff":"Season<2027"}) and a.same(state.get("last_event"), prior)
                and state.get("admission_receipt_sha256") is None, "stream checkpoint source/date/identity changed")
        expected_provenance = {}
        require(set(state.get("ratings", {})) == set(STREAMS), "stream provided state fields incomplete")
        for stream, c in d["cells"].items():
            # Verification only: never write or apply this transform to input state.
            provided = state["ratings"][stream]
            raw = float(c["raw_value"]) if c["origin_tag"] == OBSERVED else 1300.0
            expected = raw * .85 + 1300.0 * .15 if d["transform"] == ROLLOVER else raw
            require(type(provided) in (int, float) and math.isfinite(provided) and provided == expected, "stream provided value differs from once-only source transform")
            expected_provenance[stream] = {**c, "transform_applied_once": True,
                                           "derived_value_status": "transformed_observed_finite" if c["origin_tag"] == OBSERVED else "transformed_declared_BASE"}
        require(a.same(state.get("stream_cell_provenance"), expected_provenance), "stream checkpoint origin/transform/update provenance changed")
        updates = {s: c["last_accepted_prefix_stream_update"]["csv_line"] if c["last_accepted_prefix_stream_update"] else None for s, c in d["cells"].items()}
        rollover = {"operation": "reviewed_mixed_source_transform", "transform": d["transform"], "applied_once": True,
                    "source_rule_sha256": RULE_SHA256, "source_event": row["Event"], "source_season": integer(row["Season"]),
                    "all_stream_inputs_observed": all(c["origin_tag"] == OBSERVED for c in d["cells"].values())}
        require(a.same(state.get("last_stream_update_keys"), updates) and a.same(state.get("rollover_operation_receipt"), rollover), "stream checkpoint lineage/rollover changed")

    def validate_scope(self, manifest, paths, observations, checkpoints):
        p = self.scope
        require(p.get("schema_id") == ("nordicnumbers.root-alpine-repair-checkpoint-scope/v2" if self.reconciliation else "nordicnumbers.root-alpine-repair-checkpoint-scope/v1") and p.get("issuer") == "root"
                and p.get("status") == "approved_for_reviewed_implementation_only" and p.get("real_checkpoint_or_replay_execution_authorized") is False,
                "wrong checkpoint scope authority")
        categories = [set(index_records(p[name], name)) for name in ("required_existing_checkpoint_keys", "archive_initialization_keys", "newcomer_initialization_keys")]
        observed, archive, new = categories
        require(observed == set(self.records) and not(observed & archive or observed & new or archive & new), "checkpoint scope categories mismatch")
        expected_hashes = {"existing_checkpoint_policy_sha256": self.policy_sha256, "archive_prior_policy_sha256": a.ROOT_POLICY_SHA256 if archive else None,
                           "sole_newcomer_policy_sha256": "ca534ca62460f766833338051c45125ff1143dbd68479a91d47ba7fc98aaaf89" if new else None}
        if self.reconciliation:
            expected_hashes['identity_reconciliation_policy_sha256'] = self.reconciliation.receipt['policy_sha256']
            require(not new, 'replacement context cannot reuse cold token authority')
        require(a.same(p["authorities"], expected_hashes), "checkpoint category authority mismatch")
        all_keys = observed | archive | new
        require(set(checkpoints) == all_keys, "checkpoint scope lacks/expands exact eligible field")
        for key in archive:
            require(checkpoints[key].get("admission_kind") == a.KIND and checkpoints[key].get("last_event") is None, "archive scope category changed")
        for key in new:
            require(checkpoints[key].get("admission_provenance") == "declared_cold_start_not_recovered_prior" and checkpoints[key].get("last_event") is None, "newcomer scope category changed")
        eligible = [r for r in observations if r["elo_eligible"]]
        members = [{k:r[k] for k in ("event_id", "sex", "canonical_athlete_id")} for r in eligible]
        require(type(p["expected_eligible_rows"]) is int and type(p["expected_unique_keys"]) is int
                and len(eligible) == p["expected_eligible_rows"] and len(all_keys) == p["expected_unique_keys"]
                and {a.key(r) for r in eligible} == all_keys
                and len({(r["event_id"], *a.key(r)) for r in eligible}) == len(eligible), "complete eligible field scope mismatch")
        expected = {"schema_version":"nordicnumbers.alpine-checkpoint-coverage/v1", "kind":"complete_repair_eligible_field",
                    "scope_policy_sha256":self.scope_sha256, "eligible_rows":len(eligible), "canonical_keys":len(all_keys),
                    "observed_checkpoint_keys":len(observed), "archive_initialization_keys":len(archive), "newcomer_initialization_keys":len(new),
                    "covered_keys":[{"sex":s,"canonical_athlete_id":cid} for s,cid in sorted(all_keys)],
                    "eligible_field_sha256":a.hash_value(sorted(members,key=lambda r:(r["event_id"],r["sex"],r["canonical_athlete_id"]))),
                    "canonical_keys_sha256":a.hash_value([{"sex":s,"canonical_athlete_id":cid} for s,cid in sorted(all_keys)]),
                    "full_historical_pool_coverage":False,"future_uncovered_identity_policy":"reject_no_fallback"}
        require(a.same(manifest.get("state_coverage"),expected) and a.same(a.parse(paths["state_coverage"].read_bytes()),expected), "saved state coverage differs from exact field authority")
        require(a.same(manifest.get("source_history_sha256"), HISTORY_SHA256)
                and a.same(manifest.get("prefix_bytes_sha256"), self.prefix_hashes), "stream source/prefix manifest binding mismatch")
        # The compatibility view must retain EVERY original pre2027 record byte,
        # even for historical identities not selected for checkpoint generation.
        for sex, gender in (("M","men"),("L","ladies")):
            with paths[gender+"_classified_history"].open("rb") as binary:
                raw=[];h=hashlib.sha256()
                def lines():
                    for b in binary:
                        raw.append(b);yield b.decode("utf-8-sig")
                reader=csv.DictReader(lines());reader.fieldnames;h.update(b"".join(raw));raw.clear();suffix_started=False
                for row in reader:
                    b=b"".join(raw);raw.clear()
                    if integer(row["Season"])<2027:
                        require(not suffix_started,"compatibility prefix must precede repaired suffix")
                        h.update(b)
                    else:suffix_started=True
                require(h.hexdigest()==self.prefix_hashes[sex],"compatibility prefix changed/removed unrelated historical rows")
        self.receipt["state_coverage"] = expected
        return expected
