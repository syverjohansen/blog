"""Fictional authority/state fixtures from actual Ski producer declarations.

Production trust anchors are never configurable through an execute flag. Tests
patch module constants only inside temporary fictional fixtures; no real state,
reference catalog, identity, model or publication is touched.
"""
import copy
import contextlib
import io
import csv
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from datetime import date
from pathlib import Path
from unittest.mock import patch

from pipelines import alpine_archive_authority as a
from pipelines import alpine_feature_state as f

FIXTURE = Path(__file__).parent / "fixtures/alpine_archive_init"


class ArchiveConsumerTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        shutil.copytree(FIXTURE, self.root / "fixture")
        self.authority = self.root / "fixture/authority"
        self.config = json.loads((self.authority / "fixture.json").read_text())
        self.paths = {k: self.authority / v for k, v in self.config["authority_files"].items()}
        self.refs = {"L": self.authority / self.config["reference_files"]["L"]["path"]}
        self.states = json.loads((self.authority / "provided-states.json").read_text())
        self.registry = json.loads((self.authority / "registry.json").read_text())
        p = patch.object(a, "ROOT_POLICY_SHA256", self.config["policy_sha256"])
        q = patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": self.config["reference_files"]["L"]["sha256"]})
        r = patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset(a.key(x) for x in self.states))
        p.start(); q.start(); r.start(); self.addCleanup(p.stop); self.addCleanup(q.stop); self.addCleanup(r.stop)

    def load(self):
        return a.ArchiveAuthority(self.paths, self.refs)

    def state(self, case):
        return next(s for s in self.states if s["archive_reference_authority"]["policy_case"] == case)

    def rewrite_metadata(self, mutate):
        path = self.paths["archive_init_metadata"]
        value = json.loads(path.read_text()); mutate(value["records"])
        path.write_text(json.dumps(value, ensure_ascii=False))

    def test_retained_fictional_producer_payloads_are_exact_bytes(self):
        manifest = json.loads((self.root / "fixture/fixture-hashes.json").read_text())
        self.assertEqual(36, len(manifest["files"]))
        for name, expected in manifest["files"].items():
            with self.subTest(name=name):
                self.assertEqual(expected, a.file_hash(self.root / "fixture" / name))

    def test_actual_producer_declarations_all_R1_R2_R3_authority(self):
        authority = self.load()
        for state in self.states:
            authority.validate_checkpoint(state, self.registry)
            k = a.key(state); meta = authority.metadata[k]
            transition = {**state["admission_effective_event"], "fis_competitor_id": authority.records[k]["source_identity_key"].split(":")[-1], "fis_code": authority.facts[k]["fis_code"]}
            authority.validate_first_transition(state, transition, self.registry)
            self.assertIsNone(state["last_event"])
            self.assertEqual(0, state["experience"])
        self.assertEqual([1, 3, 0], [s["archive_reference_authority"]["eligible_metadata_subset_count"] for s in self.states])
        self.assertEqual([1, 7, 6], [len(s["archive_reference_authority"]["raw_reference_rows"]) for s in self.states])
        self.assertEqual(a.file_hash(self.refs["L"]), self.config["reference_files"]["L"]["sha256"])

    def test_authority_files_actual_bytes_not_claims(self):
        for key in ("archive_init_policy", "archive_init_proposals", "archive_init_decisions", "archive_init_evidence"):
            with self.subTest(key=key):
                original = self.paths[key].read_bytes()
                self.paths[key].write_bytes(original + b" ")
                with self.assertRaisesRegex(a.ArchiveAuthorityError, "byte binding"):
                    self.load()
                self.paths[key].write_bytes(original)

    def test_root_ASCII_hash_distinct_from_bundle_UTF8(self):
        row = {"name": "Synthetic É"}
        self.assertNotEqual(a.root_record_hash(row), a.hash_value(row))
        self.load()  # The actual producer fixture binds the root ASCII form.

    def test_no_generic_null_checkpoint_or_Nikolina_policy_reuse(self):
        authority = self.load()
        for field, value in (("canonical_athlete_id", "unlisted"), ("admission_kind", "declared_newcomer"),
                             ("admission_receipt_sha256", "ca534ca62460f766833338051c45125ff1143dbd68479a91d47ba7fc98aaaf89"),
                             ("admission_provenance", "recovered_historical_Elo"),
                             ("last_event", {"date": "2026-01-01"})):
            with self.subTest(field=field):
                state = copy.deepcopy(self.states[0]); state[field] = value
                with self.assertRaises(a.ArchiveAuthorityError):
                    authority.validate_checkpoint(state, self.registry)

    def test_all_eight_provided_streams_and_exact_scope_experience(self):
        authority = self.load()
        for case in ("R1", "R2", "R3"):
            for field, value in (("experience", 99), ("experience", 0.0), ("experience", False),
                                 ("ratings", {s: True for s in a.STREAMS}),
                                 ("ratings", {s: float("nan") for s in a.STREAMS}),
                                 ("ratings", {s: 1301 for s in a.STREAMS}),
                                 ("ratings", {s: 1300 for s in a.STREAMS[:-1]})):
                with self.subTest(case=case, field=field, value=str(value)):
                    state = copy.deepcopy(self.state(case)); state[field] = value
                    with self.assertRaises(a.ArchiveAuthorityError):
                        authority.validate_checkpoint(state, self.registry)

    def test_no_extra_DOB_prior_event_stream_history_or_transform(self):
        authority = self.load()
        for field, value in (("Birthday", "invented-DOB"), ("source_row_identity", {"date": "2026-01-01"}),
                             ("last_stream_update_keys", {s: "invented-prior-event" for s in a.STREAMS}),
                             ("rollover_operation_receipt", {"operation": "discount-again"}), ("checkpoint_id", "observed-row")):
            with self.subTest(field=field):
                state = copy.deepcopy(self.states[0]); state[field] = value
                with self.assertRaises(a.ArchiveAuthorityError): authority.validate_checkpoint(state, self.registry)

    def test_wrong_effective_event_and_first_transition_reject(self):
        authority = self.load()
        for state in self.states:
            bad = copy.deepcopy(state); bad["admission_effective_event"]["date"] = "2026-11-13"
            with self.assertRaises(a.ArchiveAuthorityError): authority.validate_checkpoint(bad, self.registry)
            k = a.key(state)
            transition = {**state["admission_effective_event"], "fis_competitor_id": authority.records[k]["source_identity_key"].split(":")[-1], "fis_code": authority.facts[k]["fis_code"]}
            for field, value in (("date", "2026-11-13"), ("source_event_id", "999"), ("fis_competitor_id", "unlisted")):
                with self.subTest(case=k, field=field):
                    with self.assertRaises(a.ArchiveAuthorityError): authority.validate_first_transition(state, {**transition, field: value}, self.registry)

    def test_source_identity_cannot_retag_an_earlier_own_observation(self):
        authority = self.load(); observations = []
        for state in self.states:
            k = a.key(state)
            observations.append({**state["admission_effective_event"], "canonical_athlete_id": k[1],
                                 "fis_competitor_id": authority.records[k]["source_identity_key"].split(":")[-1],
                                 "fis_code": authority.facts[k]["fis_code"], "elo_eligible": True})
        authority.validate_observations(observations)
        earlier = {**observations[0], "date": "2026-11-13", "event_id": "FIS:AL:race:999:final:L", "source_event_id": "999"}
        for changed in ({**earlier, "canonical_athlete_id": "other"}, {**earlier, "fis_competitor_id": "other-source"}, earlier):
            with self.assertRaises(a.ArchiveAuthorityError): authority.validate_observations(observations + [changed])

    def test_metadata_DOB_cannot_be_rehashed_away(self):
        self.rewrite_metadata(lambda records: records[1]["official_biography"].update(official_birthdate_iso="2002-01-21"))
        with self.assertRaisesRegex(a.ArchiveAuthorityError, "descriptor differs"):
            self.load()

    def test_raw_reference_source_requires_actual_pinned_bytes(self):
        self.refs["L"].write_text(self.refs["L"].read_text().replace("2006-11-15", "2002-01-21", 1))
        self.rewrite_metadata(lambda records: [r.update(reference_source_sha256=a.file_hash(self.refs["L"])) for r in records])
        with self.assertRaisesRegex(a.ArchiveAuthorityError, "reference source bytes"):
            self.load()

    def changed_R2_reference(self):
        original = self.refs["L"].read_bytes()
        table = list(csv.DictReader(io.StringIO(original.decode())))
        target = next(r for r in table if r["ID"] == "5945" and r["Birthday"].startswith("2002"))
        target["Exp"] = "100"
        out = io.StringIO(newline="")
        writer = csv.DictWriter(out, fieldnames=list(table[0]), lineterminator="\r\n")
        writer.writeheader(); writer.writerows(table)
        def change(records):
            record = next(r for r in records if r["canonical_athlete_id"] == "5945")
            row = next(r for r in record["raw_reference_rows"] if r["row"]["Date"] == target["Date"] and r["row"]["Birthday"] == target["Birthday"])
            self.assertNotEqual(row["line"], record["selected_reference_line"])
            row["row"] = target; row["full_row_sha256"] = a.hash_value(target)
            record["raw_reference_rowset_sha256"] = a.hash_value(record["raw_reference_rows"])
        self.rewrite_metadata(change)
        return original, out.getvalue().encode()

    def test_reviewer_second_open_replacement_cannot_accept_unpinned_metadata(self):
        original, modified = self.changed_R2_reference()
        real_open = a.reference_stream
        opens = []
        def switching(spec):
            opens.append(spec)
            if len(opens) == 2:
                self.refs["L"].write_bytes(modified)
            return real_open(spec)
        with patch.object(a, "reference_stream", side_effect=switching):
            with self.assertRaisesRegex(a.ArchiveAuthorityError, "descriptor differs"):
                self.load()
        self.assertEqual(1, len(opens))
        self.assertEqual(original, self.refs["L"].read_bytes())
        self.assertEqual(self.config["policy_sha256"], a.file_hash(self.paths["archive_init_policy"]))

    def test_consumed_inplace_replacement_bytes_reject_even_with_rehashed_metadata(self):
        original, modified = self.changed_R2_reference()
        class ChangingStream(io.BytesIO):
            def read(inner, n=-1):
                if inner.tell() >= 32:
                    pos = inner.tell(); inner.seek(0); inner.write(modified); inner.truncate(); inner.seek(pos)
                return super(ChangingStream, inner).read(min(n, 32))
        @contextlib.contextmanager
        def changing(spec):
            with ChangingStream(original) as stream:
                yield stream
        with patch.object(a, "reference_stream", side_effect=changing) as opened:
            with self.assertRaisesRegex(a.ArchiveAuthorityError, "reference source bytes changed"):
                self.load()
        self.assertEqual(1, opened.call_count)

    def test_valid_FILE_single_consumed_stream(self):
        with patch.object(a, "reference_stream", wraps=a.reference_stream) as opened:
            authority = self.load()
        self.assertEqual(1, opened.call_count)
        self.assertEqual(self.config["reference_files"]["L"]["sha256"], authority.receipt["reference_source_sha256"]["L"])

    def test_changed_ignored_tail_rejects_before_prepare_output(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"
        reference = self.root / "fixture/producer-reference.csv"
        # Ignored rows are also part of the pinned source, including after the
        # last relevant record. No extra target or authority changes required.
        table = list(csv.DictReader(io.StringIO(reference.read_text())))
        extra = dict(table[0]); extra["ID"] = "not-in-scope"
        out = io.StringIO(newline=""); writer = csv.DictWriter(out, fieldnames=list(extra), lineterminator="\r\n")
        writer.writerow(extra)
        @contextlib.contextmanager
        def changed(spec):
            with io.BytesIO(reference.read_bytes() + out.getvalue().encode()) as stream:
                yield stream
        output = self.root / "changed-reference-reject"
        with patch.object(a, "ROOT_POLICY_SHA256", config["policy_sha256"]), patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": config["reference_sha256"]}), patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset({("L", "4")})), patch.object(a, "reference_stream", side_effect=changed):
            with self.assertRaisesRegex(f.FeatureStateError, "reference source bytes changed"):
                f.prepare(manifest, "2026-12-01", output, config["manifest_sha256"], {"L": reference})
        self.assertFalse(output.exists())

    def test_R2_subset_preserves_exact_three_of_seven(self):
        def change(records):
            row = records[1]
            row["eligible_metadata_subset"] = row["raw_reference_rows"][:3]
            row["eligible_metadata_subset_sha256"] = a.hash_value(row["eligible_metadata_subset"])
        self.rewrite_metadata(change)
        with self.assertRaisesRegex(a.ArchiveAuthorityError, "descriptor differs"):
            self.load()

    def test_R3_cannot_invent_matching_reference(self):
        def change(records):
            row = records[2]
            row["eligible_metadata_subset"] = row["raw_reference_rows"][:1]
            row["eligible_metadata_subset_count"] = 1
            row["eligible_metadata_subset_sha256"] = a.hash_value(row["eligible_metadata_subset"])
        self.rewrite_metadata(change)
        with self.assertRaisesRegex(a.ArchiveAuthorityError, "descriptor differs"):
            self.load()

    def test_type_flags_metadata_conditions_reference_line_and_body_binding(self):
        authority = self.load()
        for case in ("R1", "R2", "R3"):
            for field, value in (("selected_reference_line", True), ("official_biography_sha256", "0"*64),
                                 ("policy_record_sha256", "0"*64), ("metadata_conditions", []),
                                 ("eligible_metadata_subset_count", False)):
                if case == "R1" and field == "metadata_conditions": continue
                with self.subTest(case=case, field=field):
                    state = copy.deepcopy(self.state(case)); state["archive_reference_authority"][field] = value
                    with self.assertRaises(a.ArchiveAuthorityError): authority.validate_checkpoint(state, self.registry)
        registry = copy.deepcopy(self.registry)
        registry[next(iter(registry))]["source_sha256"] = "0"*64
        with self.assertRaises(a.ArchiveAuthorityError): authority.validate_checkpoint(self.states[0], registry)

    def test_missing_external_reference_or_authority_bytes_reject(self):
        with self.assertRaises(a.ArchiveAuthorityError): a.ArchiveAuthority(self.paths, {})
        paths = dict(self.paths); paths.pop("archive_init_decisions")
        with self.assertRaises(a.ArchiveAuthorityError): a.ArchiveAuthority(paths, self.refs)

    def test_immutable_Git_reference_reader_same_authority_no_catalog_copy(self):
        repo = self.root / "git-reference"; repo.mkdir()
        source = repo / "elo/python/alpine/polars/excel365/all_ladies_scrape.csv"
        source.parent.mkdir(parents=True); shutil.copyfile(self.refs["L"], source)
        subprocess.run(["git", "init", "--quiet"], cwd=repo, check=True)
        subprocess.run(["git", "add", "."], cwd=repo, check=True)
        subprocess.run(["git", "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgsign=false", "commit", "--quiet", "-m", "fictional reference"], cwd=repo, check=True)
        revision = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=repo, text=True).strip()
        ref = {"git_repository": str(repo), "git_revision": revision,
               "source_path": "elo/python/alpine/polars/excel365/all_ladies_scrape.csv",
               "sha256": self.config["reference_files"]["L"]["sha256"]}
        with patch.object(a, "reference_stream", wraps=a.reference_stream) as opened:
            authority = a.ArchiveAuthority(self.paths, {"L": ref})
        self.assertEqual(1, opened.call_count)
        self.assertEqual(3, len(authority.metadata))
        self.assertEqual(revision, authority.receipt["reference_source_bindings"]["L"]["source"]["git_revision"])
        with self.assertRaises(a.ArchiveAuthorityError): a.ArchiveAuthority(self.paths, {"L": {**ref, "source_path": "unexpected"}})

    def test_production_CLI_has_no_fixture_trust_override(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"
        out = self.root / "production-reject"
        proc = subprocess.run([sys.executable, str(Path(f.__file__)), "--bundle", str(manifest),
                               "--bundle-sha256", config["manifest_sha256"], "--cutoff", "2026-12-01", "--output", str(out)],
                              capture_output=True, text=True, timeout=20)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("archive root policy external byte binding mismatch", proc.stderr)
        self.assertFalse(out.exists())

    def test_rehashed_poststate_cannot_change_immutable_archive_qualification(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"; m = json.loads(manifest.read_text())
        def rows(name): return [json.loads(x) for x in (manifest.parent / m["files"][name]["path"]).read_text().splitlines()]
        transitions = rows("rating_transitions"); latest = rows("latest_rating_state")
        t = next(x for x in transitions if x["post_state"].get("admission_kind") == a.KIND)
        t["post_state"]["archive_reference_authority"]["eligible_metadata_subset_count"] = True
        t["post_state"]["state_sha256"] = f.row_digest(t["post_state"], "state_sha256")
        t["post_state_sha256"] = t["post_state"]["state_sha256"]; t["transition_sha256"] = f.row_digest(t, "transition_sha256")
        latest = [t["post_state"] if (x["sex"], x["canonical_athlete_id"]) == (t["sex"], t["canonical_athlete_id"]) else x for x in latest]
        for name, data in (("rating_transitions", transitions), ("latest_rating_state", latest)):
            path = manifest.parent / m["files"][name]["path"]; path.write_bytes(b"".join(f.canonical(x)+b"\n" for x in data)); m["files"][name]["sha256"] = f.digest(path)
        manifest.write_bytes(f.canonical(m))
        with patch.object(a, "ROOT_POLICY_SHA256", config["policy_sha256"]), patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": config["reference_sha256"]}), patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset({("L", "4")})):
            with self.assertRaisesRegex(f.FeatureStateError, "admission provenance changed"):
                f.prepare(manifest, "2026-12-01", self.root / "bad-post", f.digest(manifest), {"L": self.root / "fixture/producer-reference.csv"})
        self.assertFalse((self.root / "bad-post").exists())

    def test_stripping_tags_and_authority_files_cannot_downgrade_known_archive_ID(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"; m = json.loads(manifest.read_text())
        path = manifest.parent / m["files"]["checkpoint"]["path"]
        rows = [json.loads(x) for x in path.read_text().splitlines()]
        cp = next(x for x in rows if x.get("admission_kind") == a.KIND)
        for field in list(cp):
            if field.startswith("admission_") or field == "archive_reference_authority": cp.pop(field)
        cp["last_event"] = {"date": "2026-05-01", "event_id": "invented-observed-row"}
        cp["state_sha256"] = f.row_digest(cp, "state_sha256")
        path.write_bytes(b"".join(f.canonical(x)+b"\n" for x in rows))
        m["files"]["checkpoint"]["sha256"] = f.digest(path); m["checkpoint_sha256"] = f.digest(path)
        for field in list(m["files"]):
            if field.startswith("archive_init_"): m["files"].pop(field)
        manifest.write_bytes(f.canonical(m))
        with patch.object(a, "ROOT_POLICY_SHA256", config["policy_sha256"]), patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": config["reference_sha256"]}), patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset({("L", "4")})):
            with self.assertRaisesRegex(f.FeatureStateError, "missing archive authority byte files"):
                f.prepare(manifest, "2026-12-01", self.root / "downgrade", f.digest(manifest), {"L": self.root / "fixture/producer-reference.csv"})
        self.assertFalse((self.root / "downgrade").exists())

    def test_unknown_future_checkpoint_representation_is_not_silently_observed(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"; m = json.loads(manifest.read_text())
        path = manifest.parent / m["files"]["checkpoint"]["path"]
        rows = [json.loads(x) for x in path.read_text().splitlines()]
        rows[0]["checkpoint_representation"] = "unreviewed-future-representation"
        rows[0]["state_sha256"] = f.row_digest(rows[0], "state_sha256")
        path.write_bytes(b"".join(f.canonical(x)+b"\n" for x in rows))
        m["files"]["checkpoint"]["sha256"] = f.digest(path); m["checkpoint_sha256"] = f.digest(path)
        manifest.write_bytes(f.canonical(m))
        with patch.object(a, "ROOT_POLICY_SHA256", config["policy_sha256"]), patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": config["reference_sha256"]}), patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset({("L", "4")})):
            with self.assertRaisesRegex(f.FeatureStateError, "unsupported checkpoint representation"):
                f.prepare(manifest, "2026-12-01", self.root / "unsupported", f.digest(manifest), {"L": self.root / "fixture/producer-reference.csv"})
        self.assertFalse((self.root / "unsupported").exists())

    def test_actual_complete_producer_bundle_to_consumer_prep_no_model(self):
        config = json.loads((self.root / "fixture/producer-fixture.json").read_text())
        manifest = self.root / "fixture/producer-v2/manifest.json"
        reference = self.root / "fixture/producer-reference.csv"
        self.assertEqual(config["manifest_sha256"], f.digest(manifest))
        with patch.object(a, "ROOT_POLICY_SHA256", config["policy_sha256"]), patch.dict(a.REFERENCE_SOURCE_SHA256, {"L": config["reference_sha256"]}), patch.object(a, "CLOSED_ARCHIVE_IDS", frozenset({("L", "4")})):
            result = f.prepare(manifest, "2026-12-01", self.root / "prepared", config["manifest_sha256"], {"L": reference})
            self.assertEqual({"men": 16, "ladies": 13}, result["training_rows"])
            self.assertEqual(8, result["state_rows"])
            self.assertEqual(1, result["archive_initializer_authority"]["metadata_records"])
            with Path(result["files"]["ladies_chrono.csv"]["path"]).open() as h: history = list(csv.DictReader(h))
            self.assertNotIn("4", [r["ID"] for r in history])
            checkpoints = [json.loads(x) for x in (manifest.parent / "checkpoint.jsonl").read_text().splitlines()]
            archive = next(x for x in checkpoints if x.get("admission_kind") == a.KIND)
            effective = date.fromisoformat(archive["admission_effective_event"]["date"])
            earlier = f.prepare(manifest, str(effective), self.root / "earlier", config["manifest_sha256"], {"L": reference})
            with Path(earlier["files"]["inference-state.csv"]["path"]).open() as h: states = list(csv.DictReader(h))
            self.assertNotIn((archive["sex"], archive["canonical_athlete_id"]), [(r["Sex"], r["ID"]) for r in states])
            self.assertIsNone(archive["last_event"])


if __name__ == "__main__":
    unittest.main()
