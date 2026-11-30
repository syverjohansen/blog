import base64
import json
import shutil
import tempfile
import unittest
from datetime import datetime, timedelta, timezone
from pathlib import Path
from unittest.mock import patch

from pipelines import weekly_recap_recovery as recovery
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
                    "status": "completed", "head_sha": "a" * 40}
        self.step = {"name": "Generate and validate per-sport recap artifacts", "conclusion": "success"}
        self.github_patch = patch.object(recovery, "github", side_effect=self.api)
        self.github_patch.start()
        self.addCleanup(self.github_patch.stop)
        self.download_patch = patch.object(recovery, "download", side_effect=self.download)
        self.download_patch.start()
        self.addCleanup(self.download_patch.stop)

    def api(self, endpoint):
        if "/contents/" in endpoint:
            path = endpoint.split("/contents/", 1)[1].split("?", 1)[0]
            return {"content": base64.b64encode((recovery.ROOT / path).read_bytes()).decode()}
        if "/jobs?" in endpoint:
            return {"jobs": [{"steps": [self.step]}]}
        return self.run

    def download(self, repo, run_id, day, destination):
        shutil.copytree(self.source, destination / "weekly-recap-json")

    def recover(self):
        return recovery.recover(repo="owner/blog", run_id="123", logical_date=self.day,
                                sports=("alpine",), data_root=self.root / "output", input_report=self.input)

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
        with patch.object(recovery, "MODEL_FILES", ("model.R",)):
            (self.root / "model.R").write_text("changed")
            with patch.object(recovery, "github", side_effect=lambda endpoint: (
                {"content": base64.b64encode(b"old").decode()} if "/contents/" in endpoint else self.api(endpoint))):
                with self.assertRaisesRegex(WeeklyRecapError, "changed since"):
                    recovery.recover(repo="owner/blog", run_id="123", logical_date=self.day,
                                     sports=("alpine",), data_root=self.root / "output",
                                     input_report=self.input, blog_root=self.root)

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
                             sports=("alpine",), data_root=self.root / "output", input_report=self.input)
