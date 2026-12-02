import base64
import json
import shutil
import tempfile
import unittest
from datetime import datetime, timedelta, timezone
from pathlib import Path
from unittest.mock import patch

from pipelines import weekly_recap_recovery as recovery
from pipelines import weekly_recap_inputs as material
from pipelines.weekly_recap_publication import ARTIFACT_TYPES, WeeklyRecapError


class RecoveryTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        today = datetime.now(timezone.utc).date()
        self.day = today - timedelta(days=today.weekday())
        self.report = {"logical_date": str(self.day), "histories": [
            {"sport": "alpine", "gender": gender, "source_sha256": "a" * 64,
             "rows": 10, "latest_result_date": str(self.day - timedelta(days=1)),
             "cutoff": str(self.day - timedelta(days=1))}
            for gender in recovery.GENDERS]}
        self.input = self.root / "input.json"
        self.input.write_text(json.dumps(self.report))
        self.source = self.root / "source"
        self.source.mkdir()
        (self.source / "input-report.json").write_text(json.dumps(self.report))
        for gender in recovery.GENDERS:
            for kind in ARTIFACT_TYPES:
                path = self.source / "alpine" / f"{gender}_{kind}.json"
                path.parent.mkdir(exist_ok=True)
                path.write_text(json.dumps({"headers": ["Skier", "Score"], "rows": [["Athlete", 1234.5]]}))
        self.run = {"repository": {"full_name": "owner/blog"},
                    "head_repository": {"full_name": "owner/blog"},
                    "path": ".github/workflows/weekly-recap.yml", "event": "workflow_dispatch",
                    "status": "completed", "head_sha": "a" * 40, "run_attempt": 1}
        self.prepared = self.root / "prepared"
        self.ski = self.root / "ski-code"
        for name in ("men_chrono.csv", "ladies_chrono.csv", "men_standings.csv", "ladies_standings.csv", "races.csv", "elevation.csv", "fis_identity_aliases.csv"):
            p = self.prepared / "alpine" / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text("fixture," + name + "\n")
        for name in ("standings_contract.py", "alpine/polars/standings_scrape.py"):
            p = self.ski / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text("# fixture derivation\n")
        self.environment = {"R": {"R": "4.5.1", "packages": {"mgcv": "fixture"}}, "python": "3.12.fixture"}
        self.runtime_patch = patch.object(material, "runtime_environment", side_effect=lambda: self.environment)
        self.runtime_patch.start()
        self.addCleanup(self.runtime_patch.stop)
        self.blog = recovery.ROOT
        self.producer = {"repo": "owner/blog", "run_id": "123", "run_attempt": "1", "blog_revision": "a"*40, "ski_revision": "b"*40, "ski_repo": "syverjohansen/ski", "mode": "generation"}
        self.record()
        material.seal_inputs(input_report=self.input, data_root=self.source, producer=self.producer, **self.binding_args())
        shutil.copyfile(self.input, self.source / "input-report.json")
        self.record()
        self.step = {"name": "Generate and validate per-sport recap artifacts", "conclusion": "success"}
        self.github_patch = patch.object(recovery, "github", side_effect=self.api)
        self.github_patch.start()
        self.addCleanup(self.github_patch.stop)
        self.download_patch = patch.object(recovery, "download", side_effect=self.download)
        self.download_patch.start()
        self.addCleanup(self.download_patch.stop)

    def binding_args(self):
        return dict(blog_root=self.blog, ski_root=self.ski, prepared_root=self.prepared, logical_date=self.day, sports=("alpine",))

    def record(self):
        material.record_inputs(input_report=self.input, producer=self.producer, **self.binding_args())
        self.report = json.loads(self.input.read_text())

    def api(self, endpoint):
        if "/contents/" in endpoint:
            path = endpoint.split("/contents/", 1)[1].split("?", 1)[0]
            root = self.ski if endpoint.startswith("repos/syverjohansen/ski/") else recovery.ROOT
            if root == self.ski:
                path = path.removeprefix("elo/python/")
            return {"content": base64.b64encode((root / path).read_bytes()).decode()}
        if "/jobs?" in endpoint:
            return {"jobs": [{"steps": [self.step]}]}
        return self.run

    def download(self, repo, run_id, day, destination):
        shutil.copytree(self.source, destination / "weekly-recap-json")

    def recover(self):
        return recovery.recover(repo="owner/blog", run_id="123", logical_date=self.day,
                                sports=("alpine",), data_root=self.root / "output", input_report=self.input,
                                prepared_root=self.prepared, ski_root=self.ski, blog_root=self.blog)

    def assert_rejected(self, message):
        with self.assertRaisesRegex(WeeklyRecapError, message):
            self.recover()
        self.assertFalse((self.root / "output").exists())

    def test_cancelled_render_with_successful_models_recovers_all_six_files(self):
        self.run["conclusion"] = "cancelled"
        result = self.recover()
        self.assertEqual(len(result["artifact_sha256"]), 6)
        self.assertEqual(result["source_run_id"], "123")
        self.assertTrue((self.root / "output/recovery-report.json").is_file())

    def test_failed_generation_rejected(self):
        self.step["conclusion"] = "failure"
        self.assert_rejected("did not complete")

    def test_fork_rejected(self):
        self.run["head_repository"] = {"full_name": "fork/blog"}
        self.assert_rejected("trusted")

    def test_changed_model_rejected(self):
        original = self.api
        def changed(endpoint):
            if "/contents/content/post/alpine/drafts/race-recap2.R?" in endpoint:
                return {"content": base64.b64encode(b"old model").decode()}
            return original(endpoint)
        with patch.object(recovery, "github", side_effect=changed):
            self.assert_rejected("changed since")

    def test_changed_history_rejected(self):
        self.report["histories"][0]["source_sha256"] = "b" * 64
        self.input.write_text(json.dumps(self.report))
        self.assert_rejected("histories changed")

    def test_missing_gender_rejected(self):
        self.report["histories"].pop()
        self.input.write_text(json.dumps(self.report))
        self.assert_rejected("coverage")

    def test_incomplete_artifacts_rejected_before_any_copy(self):
        (self.source / "alpine/ladies_magic_numbers.json").unlink()
        self.assert_rejected("cannot read")

    def test_nonfinite_scores_rejected(self):
        (self.source / "alpine/ladies_magic_numbers.json").write_text(
            json.dumps({"headers": ["Score"], "rows": [[float("nan")]]}))
        self.assert_rejected("nonfinite")

    def test_old_week_rejected(self):
        with self.assertRaisesRegex(WeeklyRecapError, "current UTC week"):
            recovery.recover(repo="owner/blog", run_id="123", logical_date=self.day - timedelta(days=7),
                             sports=("alpine",), data_root=self.root / "output", input_report=self.input,
                                prepared_root=self.prepared, ski_root=self.ski, blog_root=self.blog)

    def test_calendar_and_standings_changes_reject_before_any_payload_copy(self):
        for name in ("races.csv", "men_standings.csv", "ladies_standings.csv", "fis_identity_aliases.csv", "elevation.csv"):
            with self.subTest(name=name):
                p = self.prepared / "alpine" / name
                original = p.read_bytes()
                p.write_bytes(original + b"changed\n")
                self.record()
                self.assert_rejected("material inputs changed")
                p.write_bytes(original)
                self.record()

    def test_missing_actual_input_or_legacy_or_unsealed_receipt_rejects(self):
        p = self.prepared / "alpine/races.csv"
        old = p.read_bytes()
        p.unlink()
        self.assert_rejected("missing/unsafe material input")
        p.write_bytes(old)
        source = self.source / "input-report.json"
        original = source.read_text()
        for remove in ("model_inputs", "seal"):
            value = json.loads(original)
            if remove == "model_inputs":value.pop(remove)
            else:value["model_inputs"][remove] = None
            source.write_text(json.dumps(value))
            self.assert_rejected("material input receipt missing|unsealed")
        source.write_text(original)

    def test_environment_code_and_source_lineage_changes_reject(self):
        self.environment["R"]["packages"]["mgcv"] = "changed"
        self.record()
        self.assert_rejected("material inputs changed")
        self.environment["R"]["packages"]["mgcv"] = "fixture"
        self.record()
        p = self.ski / "alpine/polars/standings_scrape.py"
        p.write_text("# changed standings derivation\n")
        self.record()
        self.assert_rejected("material inputs changed")
        p.write_text("# fixture derivation\n")
        self.record()
        source = self.source / "input-report.json"
        value = json.loads(source.read_text())
        value["model_inputs"]["producer"]["run_id"] = "other"
        source.write_text(json.dumps(value))
        self.assert_rejected("producer lineage")

    def test_mutated_output_rejects_even_when_scores_remain_finite(self):
        p = self.source / "alpine/men_magic_numbers.json"
        value = json.loads(p.read_text());value["rows"][0][1] += 1
        p.write_text(json.dumps(value))
        self.assert_rejected("payload hashes differ")

    def test_render_only_plan_changes_are_not_model_changes(self):
        text = (recovery.ROOT / ".github/workflows/weekly-recap.yml").read_text()
        changed = text.replace("hugo --minify", "hugo --minify --quiet")
        self.assertEqual(material.generation_plan(text), material.generation_plan(changed))
        self.assertNotEqual(material.generation_plan(text), material.generation_plan(text.replace('r-version: "4.5.1"','r-version: "4.5.2"')))

    def test_actual_prepare_report_and_recovery_bind_changed_calendar(self):
        from pipelines.weekly_recap_publication import prepare_recap_histories
        source_data = self.root / "accepted/alpine/polars/excel365"
        source_data.mkdir(parents=True)
        for gender in recovery.GENDERS:
            (source_data / f"{gender}_chrono.csv").write_text(
                f"Date,Event,ID,Place\n{self.day-timedelta(days=1)},World Cup,1,1\n")
        calendar = source_data / "races.csv"
        def prepare(count, suffix):
            calendar.write_text("Date,Sex,Championship,Distance\n" + f"{self.day:%m/%d/%Y},M,0,Downhill\n"*count)
            self.prepared = self.root / suffix
            prepare_recap_histories(self.root / "accepted", self.day, ("alpine",), self.input, self.prepared)
            for gender in recovery.GENDERS:
                (self.prepared / "alpine" / f"{gender}_standings.csv").write_text("fixture standings\n")
            return self.input.read_bytes()
        before = prepare(1, "before")
        self.record()
        material.seal_inputs(input_report=self.input, data_root=self.source, producer=self.producer, **self.binding_args())
        shutil.copyfile(self.input, self.source / "input-report.json")
        after = prepare(2, "after")
        self.assertNotEqual(before, after)
        self.record()
        self.assert_rejected("material inputs changed")

    def test_inputs_mutated_during_generation_cannot_be_sealed(self):
        (self.prepared / "alpine/men_standings.csv").write_text("changed during generation\n")
        with self.assertRaisesRegex(WeeklyRecapError, "changed during generation"):
            material.seal_inputs(input_report=self.input, data_root=self.source, producer=self.producer, **self.binding_args())
        self.assertIsNone(json.loads(self.input.read_text())["model_inputs"]["seal"])

    def test_missing_material_receipt_fields_cannot_be_retrospectively_filled(self):
        source = self.source / "input-report.json"
        original = source.read_text()
        for field in ("bindings", "bindings_sha256", "producer"):
            value = json.loads(original)
            value["model_inputs"].pop(field)
            source.write_text(json.dumps(value))
            self.assert_rejected("receipt|producer lineage")
        source.write_text(original)

    def test_actual_parameter_helper_and_converter_changes_reject(self):
        blog = self.root / "comparison-blog"
        for name in (*material.MODEL_FILES, ".github/workflows/weekly-recap.yml"):
            p = blog / name;p.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(recovery.ROOT / name, p)
        self.blog = blog
        for name in ("content/post/shared/sport_params.R", "content/post/shared/recap_history.R", "static/python/excel_to_hugo_multiple_sheets.py", "pipelines/alpine_stream_authority.py", "pipelines/alpine_selection_authority.py"):
            with self.subTest(name=name):
                p = blog / name;original = p.read_bytes();p.write_bytes(original + b"\n# changed\n")
                self.record()
                self.assert_rejected("material inputs changed")
                p.write_bytes(original);self.record()

    def test_reject_preserves_existing_destination(self):
        output = self.root / "output";output.mkdir()
        (output / "existing.json").write_text("original destination\n")
        before = {p.name: p.read_bytes() for p in output.iterdir()}
        (self.prepared / "alpine/races.csv").write_text("changed calendar\n")
        with self.assertRaises(WeeklyRecapError):self.recover()
        self.assertEqual(before, {p.name: p.read_bytes() for p in output.iterdir()})

    def test_recovered_run_cannot_claim_original_model_generation(self):
        p = self.source / "input-report.json";value = json.loads(p.read_text())
        value["model_inputs"]["producer"]["mode"] = "comparison"
        p.write_text(json.dumps(value))
        self.assert_rejected("producer lineage")

    @unittest.skipUnless(shutil.which("Rscript"), "Metadata-only R check; no model execution")
    def test_runtime_receipt_inspects_versions_and_options_without_model_or_draw(self):
        self.runtime_patch.stop()
        with patch.object(material.importlib.metadata, "version", return_value="fixture"):
            receipt = material.runtime_environment()
        self.assertIsInstance(receipt["R"]["R"], str)
        self.assertIn("jsonlite", receipt["R"]["packages"])
        self.assertIn("rng_kind", receipt["R"])
        self.assertIn("options", receipt["R"])
