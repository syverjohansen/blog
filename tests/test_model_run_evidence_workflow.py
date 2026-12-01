"""Actual capture workflow context validation and checkout-independent bootstrap."""
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/xc-model-capture.yml"
ACTIONLINT = os.environ.get("ACTIONLINT") or shutil.which("actionlint")


class CaptureWorkflowContextTests(unittest.TestCase):
    @unittest.skipUnless(ACTIONLINT, "Dedicated evidence CI requires pinned actionlint")
    def test_actual_workflow_contexts_and_original_job_env_regression(self):
        text = WORKFLOW.read_text()
        # Analyze the real file and its expression contexts, not just YAML syntax.
        good = subprocess.run(
            [ACTIONLINT, "-shellcheck=", "-pyflakes=", str(WORKFLOW)],
            capture_output=True, text=True, check=False,
        )
        self.assertEqual(good.returncode, 0, good.stdout + good.stderr)
        # Reintroduce the exact rejected job-level expression into this file.
        original = text.replace(
            "    env:\n", "    env:\n      CAPTURE_WORK: ${{ runner.temp }}/xc-capture\n", 1
        )
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "capture.yml"
            path.write_text(original)
            bad = subprocess.run(
                [ACTIONLINT, "-shellcheck=", "-pyflakes=", str(path)],
                capture_output=True, text=True, check=False,
            )
        self.assertNotEqual(bad.returncode, 0)
        self.assertIn('context "runner" is not allowed here', bad.stdout + bad.stderr)

    def test_actual_bootstrap_persists_work_before_checkout_and_retains_failure(self):
        workflow = yaml.safe_load(WORKFLOW.read_text())
        job = workflow["jobs"]["capture-only"]
        self.assertNotIn("CAPTURE_WORK", job["env"])
        steps = job["steps"]
        bootstrap = steps[0]
        self.assertIn("RUNNER_TEMP", bootstrap["run"])
        self.assertIn("GITHUB_ENV", bootstrap["run"])
        first_checkout = next(i for i, s in enumerate(steps) if s.get("uses", "").startswith("actions/checkout"))
        self.assertGreater(first_checkout, 1)
        self.assertEqual(steps[1]["if"], "always()")
        self.assertEqual(steps[1]["with"]["path"], "${{ runner.temp }}/xc-capture/upload/public/")
        retention = next(s for s in steps if s.get("name", "").startswith("Encrypt raw evidence"))
        self.assertEqual(retention["if"], "always()")
        self.assertEqual(steps[-1]["if"], "always()")
        self.assertEqual(steps[-1]["with"]["path"], "${{ runner.temp }}/xc-capture/upload/")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            runner_temp = root / "runner temp with spaces"
            runner_temp.mkdir()
            environment = root / "step.env"
            environment.touch()
            cwd = root / "no-checkout"
            cwd.mkdir()
            env = dict(os.environ, RUNNER_TEMP=str(runner_temp), GITHUB_ENV=str(environment), CAPTURE_RUN_ID="context-fixture")
            env.pop("CAPTURE_WORK", None)
            subprocess.run(["bash", "-e", "-c", bootstrap["run"]], cwd=cwd, env=env, capture_output=True, text=True, check=True)
            # Simulate the runner applying GITHUB_ENV to the next step.
            exported = dict(line.split("=", 1) for line in environment.read_text().splitlines())
            self.assertEqual(exported, {"CAPTURE_WORK": str(runner_temp / "xc-capture")})
            env.update(exported)
            work = runner_temp / "xc-capture"
            pending = json.loads((work / "upload/public/bootstrap.json").read_text())
            self.assertEqual(pending["status"], "pending_unverified_capture")
            self.assertEqual(pending["plan_scope"], "requested_not_verified")
            self.assertIsNone(pending["independent_retention"])
            self.assertTrue((work / "private/bootstrap-ledger.json").exists())
            self.assertFalse((cwd / "blog").exists())
            # Exact always-retention shell after a checkout failure, without code/deps.
            subprocess.run(["bash", "-e", "-c", retention["run"]], cwd=cwd, env=env, capture_output=True, text=True, check=True)
            failure = json.loads((work / "upload/public/failure.json").read_text())
            self.assertEqual(failure["status"], "failed_before_encrypted_retention")
            self.assertFalse(failure["private_evidence_uploaded"])
            self.assertTrue(failure["publication_disabled"])
            self.assertIsNone(failure["independent_retention"])
            self.assertEqual({p.name for p in (work / "upload/public").iterdir()}, {"bootstrap.json", "failure.json"})
            self.assertTrue((work / "private/bootstrap-ledger.json").exists())
