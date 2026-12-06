import unittest
import json
import os
import subprocess
import sys
import tempfile
import textwrap
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/cross-country-individual-predictions.yml"
SIMULATION = ROOT / "content/post/cross-country/drafts/race-picks-simulation.R"


class CrossCountryIndividualWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WORKFLOW.read_text(encoding="utf-8")
        cls.simulation = SIMULATION.read_text(encoding="utf-8")

    def test_bootstrap_exports_roots_without_checkout_or_runner_job_context(self):
        job_env = self.source.split("    env:\n",1)[1].split("    steps:",1)[0]
        self.assertNotIn("runner.", job_env)
        code = self.source.split("python3 - <<'PYPREFLIGHT'\n",1)[1].split("          PYPREFLIGHT",1)[0]
        code = textwrap.dedent(code)
        with tempfile.TemporaryDirectory(prefix="xc-bootstrap-") as directory:
            root=Path(directory);runner=root/"runner temp with spaces";runner.mkdir()
            cwd=root/"empty checkout";cwd.mkdir();env_file=root/"step.env";outputs=root/"outputs"
            environment=dict(os.environ,RUNNER_TEMP=str(runner),GITHUB_ENV=str(env_file),
                             GITHUB_OUTPUT=str(outputs),MODEL_EVIDENCE_RUN_ID="synthetic:1:1")
            for key in ("NORDIC_MODEL_EVIDENCE_ROOT","NORDIC_PREDICTION_OUTPUT_ROOT","NORDIC_LOG_ROOT"):
                environment.pop(key,None)
            subprocess.run([sys.executable,"-I","-B","-c",code],cwd=cwd,
                           env=environment,capture_output=True,text=True,check=True)
            exported=dict(line.split("=",1) for line in env_file.read_text().splitlines())
            self.assertEqual(exported,{
                "NORDIC_MODEL_EVIDENCE_ROOT":str(runner/"cross-country-model-evidence"),
                "NORDIC_PREDICTION_OUTPUT_ROOT":str(runner/"cross-country-individual-predictions"),
                "NORDIC_LOG_ROOT":str(runner/"cross-country-individual-logs"),
                "NORDIC_DAILY_FIELD_ROOT":str(runner/"cross-country-daily-field"),
                "NORDIC_DAILY_STRICT_FIELD":"true",
            })
            for name,path in exported.items():
                if name=="NORDIC_DAILY_STRICT_FIELD":continue
                if name=="NORDIC_DAILY_FIELD_ROOT":self.assertFalse(Path(path).exists())
                else:self.assertTrue(Path(path).is_dir())
            ledger=json.loads((Path(exported["NORDIC_MODEL_EVIDENCE_ROOT"])/"attempt-ledger.json").read_text())
            self.assertEqual(ledger["state"],"pending_source_resolution")
            self.assertEqual(ledger["plan_scope"],"unknown")
            self.assertFalse(ledger["export_ready"])
            self.assertTrue((Path(exported["NORDIC_MODEL_EVIDENCE_ROOT"])/"artifact-index.json").is_file())
            self.assertFalse((cwd/"blog").exists())
            self.assertIn("logical_date=",outputs.read_text())
            # A subsequent source/checkout failure does not remove the bootstrap.
            failed=subprocess.run([sys.executable,"-c","raise SystemExit(1)"],cwd=cwd,env=environment)
            self.assertEqual(failed.returncode,1)
            self.assertEqual(json.loads((Path(exported["NORDIC_MODEL_EVIDENCE_ROOT"])/"attempt-ledger.json").read_text()),ledger)

    def test_workflow_is_dispatched_and_github_hosted(self) -> None:
        trigger = self.source.split("on:\n", 1)[1].split("\npermissions:", 1)[0]
        self.assertNotIn("workflow_run:", trigger)
        self.assertNotIn("schedule:", trigger)
        self.assertIn("workflow_dispatch:", trigger)
        self.assertIn("runs-on: ubuntu-latest", self.source)
        self.assertNotIn("self-hosted", self.source)

    def test_quiet_days_skip_expensive_runtime(self) -> None:
        condition = "if: steps.detect.outputs.has_individual_event == 'true'"
        self.assertGreaterEqual(self.source.count(condition), 12)
        detection = self.source.index("name: Detect today's individual events")
        blog_checkout = self.source.index("name: Check out blog main")
        setup_r = self.source.index("r-lib/actions/setup-r@v2")
        self.assertLess(detection, blog_checkout)
        self.assertLess(detection, setup_r)
        self.assertIn(condition, self.source[blog_checkout:setup_r])

    def test_output_roots_are_initialized_before_github_env_is_reloaded(self) -> None:
        parameters = self.source.split("name: Resolve logical date", 1)[1].split(
            "- name: Detect today's individual events", 1
        )[0]
        # The first stdlib preflight derives and exports roots before source
        # resolution or a checkout can fail; job-level runner is invalid.
        for variable in ("NORDIC_PREDICTION_OUTPUT_ROOT", "NORDIC_LOG_ROOT"):
            self.assertIn(variable, parameters)
        self.assertIn("mkdir(parents=True,exist_ok=True)", parameters)
        self.assertIn("bootstrap-receipt.json", parameters)
        self.assertLess(
            self.source.index("id: parameters"), self.source.index("id: source")
        )
        self.assertLess(
            self.source.index("Initialize durable eligible-attempt plan"),
            self.source.index("Check out packaged cross-country runtime"),
        )
        self.assertIn('Path(os.environ["RUNNER_TEMP"])', parameters)
        self.assertIn("GITHUB_ENV", parameters)

    def test_python_runtime_is_pinned_before_system_install(self) -> None:
        setup = self.source.index("actions/setup-python@v5")
        install = self.source.index("uv pip install --system")
        self.assertLess(setup, install)
        self.assertIn('python-version: "3.12"', self.source[setup:install])

    def test_current_elo_inputs_and_startlists_precede_simulation(self) -> None:
        prepare = self.source.index("cross_country_individual_publication prepare")
        startlist = self.source.index("cross_country_daily_startlists.py")
        simulation = self.source.index("race-picks-simulation.R")
        conversion = self.source.index("excel_to_hugo_multiple_sheets.py")
        self.assertLess(prepare, startlist)
        self.assertLess(startlist, simulation)
        self.assertLess(simulation, conversion)
        self.assertIn(
            'f"{gender}_chrono_pred.csv"',
            (ROOT / "pipelines/cross_country_individual_publication.py").read_text(
                encoding="utf-8"
            ),
        )

    def test_validation_and_narrow_publication_precede_combined_dispatch(self) -> None:
        build = self.source.index("cross_country_individual_publication build")
        publication = self.source.index("python3 -m pipelines.artifact_publication_retry")
        dispatch = self.source.index("gh workflow run combined-race-picks.yml")
        self.assertLess(build, publication)
        self.assertLess(publication, dispatch)
        self.assertIn(
            '--receipt "$NORDIC_PUBLICATION_RECEIPT" --receipt-sha256 "$NORDIC_PUBLICATION_RECEIPT_SHA256"',
            self.source[publication:dispatch],
        )
        self.assertIn('"data/cross-country/drafts/race-picks/$DATE_KEY"', self.source)
        self.assertIn(
            '"race-picks/fragments/$DATE_KEY/cross-country-individual.md"',
            self.source,
        )
        self.assertNotIn("git add .", self.source)
        self.assertNotIn("--force", self.source)

    def test_runtime_source_is_immutable_invoked_workflow_commit(self):
        # Execute the actual source resolver shell with only a local gh stand-in.
        start = self.source.index('          ski_sha=$(gh api')
        code = textwrap.dedent(self.source[start:self.source.index('      - name:', start)])
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory);gh=root/'gh';calls=root/'calls';output=root/'output'
            gh.write_text('#!/bin/sh\nprintf "%s\\n" "$*" >> "$CALLS"\ncase "$*" in *syverjohansen/ski/commits/*) printf "%s\\n" "'+'b'*40+'";; *) exit 97;; esac\n')
            gh.chmod(0o700)
            environment=dict(os.environ,PATH=str(root)+os.pathsep+os.environ['PATH'],GITHUB_SHA='a'*40,SKI_REF='fixture-ref',GITHUB_OUTPUT=str(output),CALLS=str(calls))
            result=subprocess.run(['bash','-e','-c',code],env=environment,cwd=root,capture_output=True,text=True)
            self.assertEqual(result.returncode,0,result.stderr)
            self.assertEqual(dict(line.split('=',1) for line in output.read_text().splitlines()),{'ski_sha':'b'*40,'blog_sha':'a'*40})
            self.assertNotIn('syverjohansen/blog',calls.read_text())
        self.assertIn('ref: ${{ steps.source.outputs.blog_sha }}',self.source)
        self.assertIn('cross_country_individual_publication.py?ref=${{ steps.source.outputs.blog_sha }}',self.source)
        self.assertIn('BLOG_REVISION: ${{ steps.source.outputs.blog_sha }}',self.source)

    def test_cross_repository_sources_are_exact_and_evidence_is_retained(self) -> None:
        self.assertIn("repos/syverjohansen/ski/commits/$SKI_REF", self.source)
        self.assertIn("ref: ${{ steps.source.outputs.ski_sha }}", self.source)
        self.assertIn("ref: ${{ steps.source.outputs.blog_sha }}", self.source)
        self.assertIn("Ski source: $SKI_SHA", self.source)
        self.assertIn("actions/upload-artifact@v4", self.source)
        self.assertIn("retention-days: 14", self.source)
        self.assertEqual(self.source.count("fetch-depth: 1"), 2)

    def test_simulation_uses_hosted_paths_and_preserves_fallback_startlists(
        self,
    ) -> None:
        for variable in (
            "NORDIC_BLOG_ROOT",
            "NORDIC_SKI_DATA_ROOT",
            "NORDIC_TEAM_DATA_ROOT",
            "NORDIC_PREDICTION_OUTPUT_ROOT",
            "NORDIC_LOG_ROOT",
            "NORDIC_LOGICAL_DATE",
        ):
            self.assertIn(variable, self.simulation)
        self.assertIn("No published FIS startlist", self.simulation)
        self.assertIn("fallback athletes", self.simulation)


if __name__ == "__main__":
    unittest.main()
