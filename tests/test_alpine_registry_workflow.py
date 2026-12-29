"""Actual normal Alpine workflow wiring; source-only, no dispatcher or data IO."""

from pathlib import Path
import json, os, subprocess, tempfile, unittest
import yaml

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/alpine-site-data-update.yml"


class AlpineRegistryWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = WORKFLOW.read_text()
        cls.doc = yaml.load(cls.text, Loader=yaml.BaseLoader)
        cls.steps = cls.doc["jobs"]["update"]["steps"]
        cls.by_name = {s.get("name"): s for s in cls.steps}

    def test_explicit_default_off_uses_actual_shared_queue_not_alias_store(self):
        self.assertEqual(
            self.doc["on"]["workflow_dispatch"]["inputs"]["registry_intake"]["default"],
            "false",
        )
        step = (
            self.by_name["Build isolated results candidate"]["run"]
            if "Build isolated results candidate" in self.by_name
            else next(
                s["run"] for s in self.steps if s.get("id") == "results_candidate"
            )
        )
        self.assertIn(
            'if [[ "${{ inputs.registry_intake || false }}" == "true" ]]', step
        )
        self.assertIn(
            "participation_args+=(--registry-queue ../../ski/polars/identity_review_queue.json)",
            step,
        )

    def test_sparse_includes_shared_cli_and_native_fixture_closure(self):
        checkout = next(
            s
            for s in self.steps
            if s.get("with", {}).get("repository") == "syverjohansen/ski"
        )
        paths = checkout["with"]["sparse-checkout"].splitlines()
        for name in [
            "athlete_identity_queue.py",
            "athlete_registry_tools.py",
            "cross_country_athlete_registry.py",
            "cross_country_prediction_sources.py",
            "identity_review_queue.json",
        ]:
            self.assertIn("/elo/python/ski/polars/" + name, paths)
        self.assertIn("/elo/python/alpine/polars/", paths)

    def test_full_transaction_publication_then_final_receipt(self):
        names = [
            "Read results candidate status",
            "Stage durable raw observations and identity queue",
            "Stage validated results candidate",
            "Validate and publish accepted ski data",
            "Finalize published registry and rating coverage",
            "Retain accepted Alpine per-event result evidence",
        ]
        positions = [
            next(i for i, s in enumerate(self.steps) if s.get("name") == n)
            for n in names
        ]
        self.assertEqual(positions, sorted(positions))
        publisher = self.by_name["Validate and publish accepted ski data"]["run"]
        self.assertIn('"$RESULTS_STATUS" == "identity_pending"', publisher)
        self.assertIn("elo/python/ski/polars/identity_review_queue.json", publisher)
        self.assertIn('alpine_registry_queue.py" publish', publisher)
        guarded, separator, legacy = publisher.split(
            'if [[ -f "$source" ]]; then', 1
        )[1].partition("\n  else\n")
        self.assertTrue(separator, "parsed YAML must retain the explicit legacy branch")
        self.assertNotIn("pull --rebase", guarded)
        self.assertIn("pull --rebase", legacy)
        self.assertIn('--expected-report-sha256 "$expected"', guarded)
        self.assertIn(
            '--raw-application "$result/registry-raw-application.json"',
            self.by_name["Finalize published registry and rating coverage"]["run"],
        )

    def test_pending_season_close_and_combined_forecast_stay_explicit(self):
        close = self.by_name["Build and stage guarded season close"]["run"]
        self.assertIn("steps.candidate.outputs.rating_pending", close)
        trigger = self.by_name["Trigger today's prediction workflow"]["if"]
        self.assertNotIn("rating_pending", trigger)
        self.assertIn("inputs.run_predictions == true", trigger)
        scope = self.by_name["Bind component-specific prediction holds"]
        self.assertIn("inputs.run_predictions == true", scope["if"])
        self.assertIn("python3 -m pipelines.alpine_prediction_scope", scope["run"])
        self.assertIn("--normal-report", scope["run"])
        self.assertIn("-f rating_scope_json=", self.by_name["Trigger today's prediction workflow"]["run"])
        target = (ROOT / ".github/workflows/alpine-production-shadow.yml").read_text()
        self.assertIn("--rating-ledger", target)
        self.assertIn("--rating-scope-json", target)

    def test_legacy_report_artifact_member_root_stays_unchanged(self):
        upload = self.by_name["Upload result-update evidence"]["with"]
        self.assertEqual(
            upload["name"],
            "alpine-daily-pipeline-${{ steps.parameters.outputs.as_of }}-${{ github.run_id }}",
        )
        paths = upload["path"].splitlines()
        self.assertIn("${{ steps.parameters.outputs.results_root }}/report.json", paths)
        self.assertIn(
            "${{ steps.parameters.outputs.results_root }}/registry-publication.json",
            paths,
        )
        self.assertNotIn("${{ runner.temp }}/registry-publication.json", paths)

    def test_real_raw_stage_shell_skips_legacy_and_propagates_failure(self):
        source = self.by_name["Stage durable raw observations and identity queue"][
            "run"
        ]
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            result = root / "result"
            result.mkdir()
            source = source.replace(
                "${{ steps.parameters.outputs.results_root }}", str(result)
            )
            (result / "report.json").write_text("{}")
            # Legacy/default-off route has no intake file: no new helper invocation.
            p = subprocess.run(
                ["bash", "-e", "-o", "pipefail", "-c", source],
                cwd=root,
                capture_output=True,
                text=True,
            )
            self.assertEqual(p.returncode, 0, p.stderr)
            target = result / "participation/registry-intake/report.json"
            target.parent.mkdir(parents=True)
            target.write_text("{}")
            (result / "report.json").write_text(
                json.dumps({"registry_intake_sha256": "1" * 64})
            )
            # An actual helper failure is never replaced with fabricated success.
            p = subprocess.run(
                ["bash", "-e", "-o", "pipefail", "-c", source],
                cwd=root,
                capture_output=True,
                text=True,
            )
            self.assertNotEqual(p.returncode, 0)

    def test_real_pending_output_counts_events_not_only_rating_rows(self):
        source = self.by_name["Read results candidate status"]["run"]
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            child = root / "participation/registry-intake/report.json"
            child.parent.mkdir(parents=True)
            child.write_text(
                json.dumps(
                    {
                        "canonical_rating": {
                            "withheld_events": 1,
                            "withheld_input_rows": 0,
                        }
                    }
                )
            )
            (root / "report.json").write_text(
                json.dumps(
                    {
                        "status": "identity_pending",
                        "registry_intake": "participation/registry-intake/report.json",
                    }
                )
            )
            output = root / "output"
            summary = root / "summary"
            env = dict(
                os.environ, GITHUB_OUTPUT=str(output), GITHUB_STEP_SUMMARY=str(summary)
            )
            p = subprocess.run(
                [
                    "bash",
                    "-e",
                    "-o",
                    "pipefail",
                    "-c",
                    source.replace(
                        "${{ steps.parameters.outputs.results_root }}", str(root)
                    ),
                ],
                env=env,
                capture_output=True,
                text=True,
            )
            self.assertEqual(p.returncode, 0, p.stderr)
            self.assertIn("rating_pending=true", output.read_text())


if __name__ == "__main__":
    unittest.main()
