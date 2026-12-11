"""Exercise the hosted opt-in shell command without dispatching or running models."""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/ski-jumping-prediction-shadow.yml"
MANUAL_GATE = (
    "${{ github.event_name == 'workflow_dispatch' && inputs.project_teams == true }}"
)


class ProjectedDispatchTests(unittest.TestCase):
    def setUp(self):
        self.workflow = yaml.safe_load(WORKFLOW.read_text())
        # YAML 1.1 treats the GitHub Actions key `on` as a boolean.
        self.triggers = self.workflow.get("on", self.workflow.get(True))
        self.steps = self.workflow["jobs"]["shadow"]["steps"]
        self.runner = next(
            step for step in self.steps if step.get("id") == "run_shadow"
        )

    def test_projection_is_an_explicit_default_false_manual_boolean(self):
        inputs = self.triggers["workflow_dispatch"]["inputs"]
        self.assertEqual(inputs["project_teams"]["type"], "boolean")
        self.assertIs(inputs["project_teams"]["default"], False)
        self.assertIs(inputs["project_teams"]["required"], True)
        self.assertEqual(self.runner["env"]["PROJECT_TEAMS_INPUT"], MANUAL_GATE)
        self.assertEqual(
            self.triggers["schedule"], [{"cron": "17 5,11,17,23 * 1-3,11-12 *"}]
        )
        self.assertEqual(inputs["n_simulations"]["default"], 250)
        self.assertEqual(inputs["random_seed"]["default"], 20260210)
        self.assertEqual(inputs["ski_ref"]["default"], "main")
        self.assertIs(inputs["publish_predictions"]["default"], False)

    def test_only_opted_in_manual_command_adds_projection_flag(self):
        for event, opt_in in (
            ("workflow_dispatch", False),
            ("workflow_dispatch", True),
            ("schedule", False),
            ("schedule", True),
        ):
            with (
                self.subTest(event=event, opt_in=opt_in),
                tempfile.TemporaryDirectory() as directory,
            ):
                root = Path(directory)
                log = root / "args.json"
                stub = root / "python3"
                stub.write_text(
                    f"#!{sys.executable}\nimport json, os, sys\n"
                    "from pathlib import Path\n"
                    'Path(os.environ["ARGV_LOG"]).write_text(json.dumps(sys.argv[1:]))\n'
                )
                stub.chmod(0o755)
                env = {
                    **os.environ,
                    "PATH": str(root) + os.pathsep + os.environ["PATH"],
                    "ARGV_LOG": str(log),
                    "PROJECT_TEAMS_INPUT": str(
                        event == "workflow_dispatch" and opt_in
                    ).lower(),
                    "GITHUB_WORKSPACE": "/tmp/work space",
                    "SHADOW_ROOT": "/tmp/shadow space",
                    "LOGICAL_DATE": "2026-12-11",
                    "RUN_ID": "test-run",
                    "N_SIMULATIONS": "250",
                    "RANDOM_SEED": "20260210",
                    "BLOG_SHA": "a" * 40,
                    "SKI_SHA": "b" * 40,
                }
                subprocess.run(
                    ["bash", "-eu", "-c", self.runner["run"]],
                    env=env,
                    check=True,
                    capture_output=True,
                    text=True,
                )
                args = json.loads(log.read_text())
                expected = [
                    "-m",
                    "pipelines.skijump_event_predictions",
                    "run",
                    "--blog-root",
                    "/tmp/work space",
                    "--ski-root",
                    "/tmp/work space/external/ski",
                    "--output-root",
                    "/tmp/shadow space/events-run",
                    "--logical-date",
                    "2026-12-11",
                    "--run-id",
                    "test-run",
                    "--n-simulations",
                    "250",
                    "--random-seed",
                    "20260210",
                    "--blog-commit",
                    "a" * 40,
                    "--ski-commit",
                    "b" * 40,
                ]
                if event == "workflow_dispatch" and opt_in:
                    expected.append("--project-teams")
                self.assertEqual(args, expected)

    def test_both_runtime_checkouts_package_the_projection_proof_module(self):
        shadow_checkout = next(
            step
            for step in self.steps
            if step["name"] == "Check out bounded blog runtime"
        )
        paths = shadow_checkout["with"]["sparse-checkout"].splitlines()
        self.assertIn("/pipelines/skijump_projected_teams.py", paths)
        self.assertIn("/pipelines/site_athletes.py", paths)
        publish_steps = self.workflow["jobs"]["publish"]["steps"]
        publication = next(
            step
            for step in publish_steps
            if step["name"] == "Check out pinned publication runtime"
        )
        self.assertEqual(publication["with"]["ref"], "${{ github.sha }}")
        self.assertIn("pipelines", publication["with"]["sparse-checkout"].splitlines())
        # Import proof validation from each actual checkout selection, outside the source tree.
        for selected in (paths, ["/pipelines/"]):
            with (
                self.subTest(selected=selected),
                tempfile.TemporaryDirectory() as directory,
            ):
                root = Path(directory)
                for relative in selected:
                    relative = relative.strip().lstrip("/")
                    if not relative.startswith("pipelines/"):
                        continue
                    source, target = ROOT / relative, root / relative
                    target.parent.mkdir(parents=True, exist_ok=True)
                    if source.is_dir():
                        shutil.copytree(
                            source, target, ignore=shutil.ignore_patterns("__pycache__")
                        )
                    else:
                        shutil.copyfile(source, target)
                subprocess.run(
                    [
                        sys.executable,
                        "-c",
                        "from pipelines.skijump_projected_teams import validate_projection, validate_projection_histories; "
                        "from pipelines.skijump_prediction_publication import prepare_publication; "
                        "from pipelines.skijump_event_predictions import run_events",
                    ],
                    cwd=root,
                    env={**os.environ, "PYTHONPATH": ""},
                    check=True,
                    capture_output=True,
                    text=True,
                )


if __name__ == "__main__":
    unittest.main()
