"""Source-derived field partitions; no histories, R or external services."""
import copy
import csv
import hashlib
import io
import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from nc_source_evidence_fixtures import official_row, attach_sources
from test_nordic_combined_prediction_shadow import build_runtime, build_normalized_startlists, runner, DATE
from pipelines.nordic_combined_prediction_shadow import run_shadow, PredictionShadowError


class NordicCombinedSourceEvidenceTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory(); self.addCleanup(temporary.cleanup); self.root = Path(temporary.name)

    def inputs(self, *, teams=False):
        blog, ski = build_runtime(self.root, all_categories=teams)
        candidates, path = build_normalized_startlists(self.root, ski, all_categories=teams)
        report = json.loads(path.read_text())
        if not teams:
            pairs = [official_row("men", 1, 1, 1, name="One"), official_row("men", 1, 2, 2, name="Two", nation="GER"),
                     official_row("men", 1, 999, None, name="Unknown")]
            for row, mapped in pairs:
                row["source_url"] = "https://fis.example/1"
                if mapped is not None: mapped["source_url"] = row["source_url"]
            attach_sources(path.parent, report, pairs)
        return blog, ski, candidates, path, report

    def execute(self, inputs, report, *, successful=False):
        blog, ski, candidates, path, _ = inputs
        path.write_text(json.dumps(report))
        return run_shadow(blog_root=blog, ski_root=ski, output_root=self.root / "output", logical_date=DATE,
                          run_id="source-proof", n_simulations=1, random_seed=1, blog_commit="a"*40, ski_commit="b"*40,
                          startlist_root=candidates, startlist_report=path,
                          command_runner=runner() if successful else lambda *a, **k: self.fail("generation must not run"))

    def test_review_mutations_reject_before_generation(self):
        inputs = self.inputs()
        for mode in ("wrong_event", "modeled_omitted", "inflated"):
            # A distinct output run root per subcase avoids retrying a failed run.
            with self.subTest(mode=mode), tempfile.TemporaryDirectory() as output:
                report = copy.deepcopy(inputs[-1])
                if mode == "wrong_event":
                    report["coverage"][0].update(sex="L", event_kind="team", race="999")
                    report["omissions"][0].update(sex="L", event_kind="team", race="999")
                elif mode == "modeled_omitted":
                    report["omissions"][0].update(fis_competitor_id="1", fis_code="700001", fis_name="One")
                else:
                    report["omissions"] *= 20; report["entrant_rows"] = 22
                    report["coverage"][0].update(official_rows=22, omitted_rows=20, coverage_ratio=2/22)
                inputs[3].write_text(json.dumps(report))
                with self.assertRaisesRegex(PredictionShadowError, "source evidence"):
                    run_shadow(blog_root=inputs[0], ski_root=inputs[1], output_root=Path(output), logical_date=DATE,
                               run_id=mode, n_simulations=1, random_seed=1, blog_commit="a"*40, ski_commit="b"*40,
                               startlist_root=inputs[2], startlist_report=inputs[3],
                               command_runner=lambda *a, **k: self.fail("generation must not run"))

    def test_unknown_native_without_optional_code_remains_an_omission(self):
        inputs = self.inputs(); report = inputs[-1]
        unknown = official_row("men", 1, 999, None, name="Unknown")
        unknown[0]["fis_code"] = ""
        pairs = [official_row("men", 1, 1, 1, name="One"), official_row("men", 1, 2, 2, name="Two", nation="GER"), unknown]
        for row, mapped in pairs:
            row["source_url"] = "https://fis.example/1"
            if mapped is not None: mapped["source_url"] = row["source_url"]
        attach_sources(inputs[3].parent, report, pairs)
        saved_path = self.execute(inputs, report, successful=True)
        saved = json.loads(saved_path.read_text())
        self.assertEqual(saved["status"], "passed")
        self.assertEqual(saved["identity_omissions"][0]["fis_code"], "")
        self.assertEqual(saved["identity_omissions"][0]["prediction_status"], "unknown")

    def test_reconciled_source_event_must_match_accepted_plan(self):
        inputs = self.inputs(); report = inputs[-1]
        pairs = [official_row("men", 999, 1, 1, name="One"), official_row("men", 999, 2, 2, name="Two", nation="GER"),
                 official_row("men", 999, 999, None, name="Unknown")]
        for row, mapped in pairs:
            row["source_url"] = "https://fis.example/1"
            if mapped is not None: mapped["source_url"] = row["source_url"]
        attach_sources(inputs[3].parent, report, pairs)
        with self.assertRaisesRegex(PredictionShadowError, "event metadata"):
            self.execute(inputs, report)

    def test_rehashed_duplicate_official_member_is_rejected(self):
        inputs = self.inputs(); report = inputs[-1]
        first = official_row("men", 1, 1, 1, name="One")
        pairs = [first, copy.deepcopy(first), official_row("men", 1, 2, 2, name="Two", nation="GER")]
        for row, mapped in pairs:
            row["source_url"] = "https://fis.example/1"
            if mapped is not None: mapped["source_url"] = row["source_url"]
        attach_sources(inputs[3].parent, report, pairs)
        with self.assertRaisesRegex(PredictionShadowError, "duplicate official"):
            self.execute(inputs, report)

    def test_rehashed_candidate_team_cannot_change_members(self):
        inputs = self.inputs(teams=True); report = inputs[-1]
        metadata = report["outputs"]["men_team"]; path = inputs[3].parent / metadata["file"]
        with path.open(newline="") as handle:
            reader = csv.DictReader(handle); fields = reader.fieldnames; rows = list(reader)
        rows[0]["Member_2_ID"] = "99999"
        with path.open("w", newline="") as handle:
            writer = csv.DictWriter(handle, fieldnames=fields); writer.writeheader(); writer.writerows(rows)
        metadata["sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
        with self.assertRaisesRegex(PredictionShadowError, "team membership"):
            self.execute(inputs, report)

    def test_rehashed_raw_team_group_is_not_a_valid_mapped_partition(self):
        inputs = self.inputs(teams=True); report = inputs[-1]
        acquired = inputs[3].parent / report["source_evidence"]["acquired"]["file"]
        with acquired.open(newline="") as handle:
            reader = csv.DictReader(handle); fields = reader.fieldnames; rows = list(reader)
        next(r for r in rows if r["sex"]=="M" and r["event_kind"]=="team")["team_name"] = "Foreign group"
        out = io.StringIO(newline=""); writer = csv.DictWriter(out, fieldnames=fields, lineterminator="\n")
        writer.writeheader(); writer.writerows(rows); data = out.getvalue().encode(); acquired.write_bytes(data)
        digest = hashlib.sha256(data).hexdigest(); report["input_sha256"] = digest
        report["source_evidence"]["acquired"].update(bytes=len(data), sha256=digest)
        acquisition = inputs[3].parent / report["source_evidence"]["acquisition"]["file"]
        document = json.loads(acquisition.read_text()); document["startlists_sha256"] = digest
        data = json.dumps(document).encode(); acquisition.write_bytes(data)
        report["source_evidence"]["acquisition"].update(bytes=len(data), sha256=hashlib.sha256(data).hexdigest())
        with self.assertRaisesRegex(PredictionShadowError, "team membership"):
            self.execute(inputs, report)

    def test_saved_sources_use_the_consumed_snapshot_not_a_second_open(self):
        inputs = self.inputs(); report = inputs[-1]
        source = inputs[3].parent / report["source_evidence"]["acquired"]["file"]
        original = source.read_bytes(); read_bytes = Path.read_bytes; reads = []
        def read(path):
            data = read_bytes(path)
            if path.resolve() == source.resolve():
                reads.append(path); path.write_bytes(b"replaced after consumed snapshot\n")
            return data
        with patch.object(Path, "read_bytes", read):
            saved_path = self.execute(inputs, report, successful=True)
        saved = json.loads(saved_path.read_text())
        binding = next(r for r in saved["startlist_source_evidence"] if r["role"]=="acquired")
        self.assertEqual(len(reads), 1)
        self.assertEqual((saved_path.parents[1] / binding["file"]).read_bytes(), original)
        self.assertEqual(saved["status"], "passed")
