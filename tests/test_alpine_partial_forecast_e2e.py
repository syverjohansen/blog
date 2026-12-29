"""Normal real-code slice; only provider HTTP/email/deployment are offline.

Dedicated CI supplies ALPINE_PARTIAL_SKI_SOURCE at the reviewed Ski revision.
The full runner, Parquet snapshot/reload, two GAM fits, sampling, XLSX writer,
converter, Hugo smoke, publication consumer and review collector are real.
"""
from datetime import date
import copy
import csv
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

from pipelines.alpine_shadow_runner import run_shadow, ShadowRunnerError
from pipelines.alpine_prediction_scope import normal_scope
from pipelines.alpine_publication_candidate import prepare_candidate
from pipelines.alpine_prediction_coverage import validate_field_output
from pipelines.alpine_prediction_quality import validate_identity_report
from pipelines.test_pipeline import PipelineCheckError

BLOG = Path(__file__).resolve().parents[1]
DAY = "2026-11-21"


def git(root, *args):
    return subprocess.check_output(["git", "-C", str(root), *args], text=True).strip()


def official_source(ids):
    html = '<select id="raceid"><option selected value="999">21.11.2026 Ladies\' Slalom</option></select><section><div id="events-info-results">'
    for i in ids:
        html += f'''<a class="table-row" href="https://www.fis-ski.com/DB/general/athlete-biography.html?sectorcode=AL&amp;competitorid={100000+i}"><div class="g-lg-1 g-md-1 g-sm-1 g-xs-2 justify-right pr-1 bold"></div><div class="g-lg-2 g-md-2 g-sm-2 hidden-xs justify-right gray pr-1">{500000+i}</div><div class="athlete-name">SYNTHETIC Athlete {i}</div><div class="country__name-short">FRA</div></a>'''
    return html + "</div></section>"


def history(sex):
    # Same bounded constructor as the delivery fixture: actual classified
    # histories plus one known reset-only newcomer. No model/fill stub.
    rng = np.random.default_rng(4901 if sex == "L" else 4902)
    rows = []
    for race in range(1, 9):
        for i in range(1, 76):
            row = dict(ID=str(i), Skier=f"SYNTHETIC Athlete {i}", Nation="FRA",
                       Sex=sex, Date=f"2026-10-{race+1:02d}", Season=2027,
                       Race=race, Event="World Cup", Distance="Slalom", Place=i,
                       Points=max(.1, 105-i+rng.normal(0, 2)))
            for j, stream in enumerate(("", "Downhill_", "Super G_", "Giant Slalom_", "Slalom_", "Combined_", "Tech_", "Speed_")):
                row[stream+"Pelo"] = 1500+(76-i)*3+rng.normal(0, 10+j)
                row[stream+"Elo"] = row[stream+"Pelo"]+1
            rows.append(row)
    for day in (DAY, "2026-11-22"):
        rows.append({**rows[0], "Date": day, "Points": 987654321})
    rows.append({**rows[0], "ID": "76", "Skier": "SYNTHETIC Athlete 76",
                 "Date": "2026-11-01", "Place": 0, "Event": "Offseason"})
    return pd.DataFrame(rows)


@unittest.skipUnless(os.environ.get("ALPINE_PARTIAL_SKI_SOURCE"), "dedicated paired-source E2E job")
class NormalPartialForecastE2E(unittest.TestCase):
    def test_normal_partial_full_parity_unavailable_review_and_repeat(self):
        ski_source = Path(os.environ["ALPINE_PARTIAL_SKI_SOURCE"])
        # Retain a failed workspace when the resource-bound owner asks for it.
        supplied = os.environ.get("ALPINE_PARTIAL_E2E_WORK")
        temp = tempfile.TemporaryDirectory(prefix="alpine-partial-e2e-") if not supplied else None
        root = Path(supplied or temp.name)
        root.mkdir(parents=True, exist_ok=True)
        try:
            ski = root / "ski"
            runtime = ski / "elo/python/alpine/polars"
            runtime.mkdir(parents=True)
            for name in ("startlist-scrape-races.py", "startlist_common.py", "alpine_startlist_replay.py", "alpine_results_identity.py"):
                shutil.copyfile(ski_source / "elo/python/alpine/polars" / name, runtime / name)
            shutil.copyfile(ski_source / "elo/python/pipeline_config.py", ski / "elo/python/pipeline_config.py")
            inputs = runtime / "excel365"
            inputs.mkdir()
            for sex, gender in (("M", "men"), ("L", "ladies")):
                history(sex).to_csv(inputs / f"{gender}_chrono.csv", index=False)
            pd.DataFrame([dict(Date="11/21/2026", Startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=999", Sex="L", City="Test", Country="France", Distance="Slalom", Period=1, Championship=0, Race=1)]).to_csv(inputs / "races.csv", index=False)
            ledger = inputs / "raw_result_contexts.json"
            ledger.write_text(json.dumps({"schema_version": "nordicnumbers.alpine-raw-result-contexts/v1",
                                         "contexts": [], "pending": [{"sex": "M", "season": 2027, "withheld_reason": "identity_pending"}]}))
            schedule = pd.read_csv(inputs / "races.csv")
            men = schedule.iloc[0].copy()
            men["Sex"] = "M"
            men["Distance"] = "Super G"
            men["Startlist"] = men["Startlist"].replace("999", "998")
            pd.concat([pd.DataFrame([men]), schedule]).to_csv(inputs / "races.csv", index=False)
            (inputs / "fis_identity_aliases.csv").write_text("sex,fis_competitor_id,fis_code,fis_name,canonical_id,canonical_name\n")
            git(ski, "init", "-q")
            git(ski, "add", ".")
            git(ski, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgsign=false", "commit", "-qm", "Synthetic source/input boundary")
            original_hashes = {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in inputs.iterdir()}
            fixtures = root / "provider"
            fixtures.mkdir()
            empty_env = root / "empty.env"
            empty_env.touch()
            environment = dict(NORDIC_ENV_FILE=str(empty_env), NORDIC_ALPINE_FEATURE_MODE="legacy-classified",
                               NORDIC_INTEGRATION_PYTHON=sys.executable,
                               PYTHONDONTWRITEBYTECODE="1")

            # Execute the actual controller helper and dispatch shell with only
            # the external GitHub POST and deterministic clock replaced.
            normal = root / "normal"
            normal.mkdir()
            registry = {"schema_version": "nordicnumbers.result-identity-intake/v1",
                        "canonical_rating": {"withheld_events": 1, "blocked_season_sex_components": [[2027, "M"]]}}
            data = json.dumps(registry).encode()
            (normal / "registry.json").write_bytes(data)
            report = {"schema_version": "nordicnumbers.alpine-results-update/v1", "status": "candidate", "as_of": "2026-11-20",
                      "registry_intake": "registry.json", "registry_intake_sha256": hashlib.sha256(data).hexdigest()}
            (normal / "report.json").write_text(json.dumps(report))
            workflow = (BLOG / ".github/workflows/alpine-site-data-update.yml").read_text()
            def shell_step(name):
                import textwrap
                block = workflow.split("      - name: " + name + "\n", 1)[1].split("\n      - name:", 1)[0]
                return textwrap.dedent(block.split("        run: |\n", 1)[1]).replace("${{ steps.parameters.outputs.results_root }}", str(normal))
            fakebin = root / "bin"
            fakebin.mkdir()
            gh = fakebin / "gh"
            gh.write_text("#!" + sys.executable + "\nimport json,sys\nfrom pathlib import Path\nPath(" + repr(str(root / "dispatch.json")) + ").write_text(json.dumps(sys.argv[1:]))\n")
            gh.chmod(0o755)
            clock = fakebin / "date"
            clock.write_text("#!/bin/sh\nprintf '" + DAY + "\\n'\n")
            clock.chmod(0o755)
            dispatch_env = {**os.environ, "PATH": str(fakebin) + ":" + os.environ["PATH"],
                            "SKI_SHA": git(ski, "rev-parse", "HEAD"), "SEASON": "2027"}
            for name in ("Bind component-specific prediction holds", "Trigger today's prediction workflow"):
                subprocess.run(["bash", "-e", "-c", shell_step(name)], cwd=BLOG, env=dispatch_env, check=True)
            dispatched = json.loads((root / "dispatch.json").read_text())
            scope_json = next(arg.removeprefix("rating_scope_json=") for arg in dispatched if arg.startswith("rating_scope_json="))
            self.assertEqual("M", json.loads(scope_json)["components"][0]["sex"])
            self.assertNotIn("rating_pending !=", workflow.split("      - name: Trigger today's prediction workflow", 1)[1].split("      - name:", 1)[0])
            # Hash drift/unknown pending cannot turn into a permissive plan.
            (normal / "registry.json").write_text("{}")
            with self.assertRaises(ValueError):
                normal_scope(normal / "report.json")
            (normal / "registry.json").write_bytes(data)

            def provider_boundary(command, **kwargs):
                if "startlist-scrape-races.py" in str(command[1]):
                    command = [*command, "--fixture-dir", str(fixtures)]
                return subprocess.run(command, **kwargs)

            def run(name, ids):
                (fixtures / "999.html").write_text(official_source(ids))
                with patch.dict(os.environ, environment):
                    manifest = run_shadow(blog_root=BLOG, ski_root=ski, output_root=root / "runs",
                                          logical_date=DAY, expected_season=2027, n_simulations=250,
                                          run_id=name, allow_network=False, command_runner=provider_boundary,
                                          rating_ledger_path=ledger, rating_scope_json=scope_json)
                return manifest, manifest.parent.parent

            eligible = [*range(1, 13), 76]
            manifest, run_root = run("partial", [*eligible, 77])
            value = json.loads(manifest.read_text())
            self.assertEqual("passed", value["status"])
            quality = value["quality_results"]["prediction_identity"]
            self.assertEqual((14, 13, 1), tuple(quality["events"][0][k] for k in ("official_athletes", "modeled_athletes", "unknown_omissions")))
            self.assertEqual("100077", quality["events"][0]["excluded_identities"][0]["fis_competitor_id"])
            self.assertEqual(["M"], [e["Sex"] for e in value["prediction_component_scope"]["pending_rating_events"]])
            self.assertEqual(["L"], [e["Sex"] for e in value["prediction_component_scope"]["selected_scheduled_events"]])
            acquired = run_root / "acquisition"
            startlist = pd.read_csv(acquired / "startlist_races_ladies.csv", dtype=str)
            self.assertEqual(set(map(str, eligible)), set(startlist.ID))
            self.assertNotIn("100077", startlist.to_csv())
            self.assertTrue(startlist.loc[startlist.ID == "76", "HistoryMatched"].str.lower().eq("true").all())
            frozen = pd.read_csv(run_root / "workspace/input/ladies_chrono.csv")
            self.assertLess(frozen.Points.max(), 1000)
            model_log = (run_root / "workspace/logs/simulation.log").read_text()
            self.assertIn("Trained 1 men", model_log)
            self.assertIn("1 ladies' GAM models", model_log)
            source = run_root / "workspace/site-data/alpine/drafts/race-picks/20261121/ladies_position_probabilities.json"
            table = json.loads(source.read_text())
            validate_field_output(table, set(map(str, eligible)))

            args = dict(manifest_path=manifest, replay_report_path=acquired / "reports/replay.json",
                        actual_results_path=acquired / "reports/actual-results.json",
                        prediction_identity_report_path=acquired / "reports/prediction-identity-report.json",
                        site_data_root=run_root / "workspace/site-data", repository_root=root / "post",
                        report_path=root / "candidate.json", evaluation_date=date(2026, 11, 20))
            result = prepare_candidate(**args)
            post = root / "post/race-picks/fragments/20261121/alpine.md"
            self.assertIn("13 of 14 official-source athletes", post.read_text())
            self.assertIn("100077", post.read_text())
            self.assertIn("Pending section — Men", post.read_text())
            self.assertIn("No native field was acquired", post.read_text())
            self.assertIn("missing", post.read_text())
            self.assertEqual(1, result["notification_payload"]["excluded_entries"])
            self.assertEqual("not_verified", result["notification_payload"]["publication_status"])
            before = post.read_bytes()
            self.assertEqual("unchanged", prepare_candidate(**args)["status"])
            self.assertEqual(before, post.read_bytes())

            # Actual normal runner repeated on the exact SAME eligible field;
            # removing only the unsupported source actor must leave all peers
            # identical. All training rows/laws/seed are unchanged.
            complete_manifest, complete_root = run("complete-parity", eligible)
            complete = complete_root / "workspace/site-data/alpine/drafts/race-picks/20261121/ladies_position_probabilities.json"
            self.assertEqual(json.loads(complete.read_text()), table)
            self.assertEqual("passed", json.loads(complete_manifest.read_text())["quality_results"]["prediction_identity"]["status"])

            missing = copy.deepcopy(table)
            missing["rows"].pop()
            nonfinite = copy.deepcopy(table)
            nonfinite["rows"][0][nonfinite["headers"].index("Win")] = float("nan")
            mass = copy.deepcopy(table)
            for row in mass["rows"]:
                row[mass["headers"].index("Win")] = 0
            for bad in (missing, nonfinite, mass):
                with self.assertRaises(ValueError):
                    validate_field_output(bad, set(map(str, eligible)))
            self.assertEqual(before, post.read_bytes())

            unavailable_manifest, unavailable_root = run("unavailable", [77, 78])
            unavailable = json.loads(unavailable_manifest.read_text())
            self.assertEqual("skipped", unavailable["status"])
            self.assertEqual("unavailable", unavailable["prediction_coverage"]["status"])
            self.assertFalse((unavailable_root / "workspace").exists())
            ua = {**args, "manifest_path": unavailable_manifest,
                  "replay_report_path": unavailable_root / "acquisition/reports/replay.json",
                  "actual_results_path": unavailable_root / "acquisition/reports/actual-results.json",
                  "prediction_identity_report_path": unavailable_root / "acquisition/reports/prediction-identity-report.json",
                  "repository_root": root / "unavailable-post", "report_path": root / "unavailable-candidate.json"}
            absent = prepare_candidate(**ua)
            self.assertEqual(0, absent["notification_payload"]["included_entries"])
            self.assertIn("no usable prediction field", (root / "unavailable-post/race-picks/fragments/20261121/alpine.md").read_text())

            # Existing durable notification collector consumes the actual queue.
            sys.path.insert(0, str(BLOG / ".github/scripts"))
            try:
                spec = importlib.util.spec_from_file_location("partial_digest_fixture", BLOG / ".github/scripts/daily_results_digest.py")
                digest = importlib.util.module_from_spec(spec)
                spec.loader.exec_module(digest)
                digest.validate_expected_identity_evidence([args["prediction_identity_report_path"]], required_alpine=True)
                reviews, reports, matched = digest.collect([acquired])
                self.assertEqual(1, len(reviews))
                text = digest.render("alpine", DAY, "partial candidate", "https://example.invalid/run", reviews, reports, [])
                self.assertIn("SYNTHETIC Athlete 77", text)
            finally:
                sys.path.pop(0)
            self.assertEqual(original_hashes, {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in inputs.iterdir()})
            # The accepted ledger remains an independent fail-closed gate even
            # if a caller transports an empty normal-run restriction list.
            saved_ledger = ledger.read_bytes()
            ledger.write_text(json.dumps({"schema_version": "nordicnumbers.alpine-raw-result-contexts/v1", "pending": []}))
            with self.assertRaisesRegex(ShadowRunnerError, "exact accepted Git bytes"):
                run("tampered-ledger", eligible)
            ledger.write_bytes(saved_ledger)
            held = json.loads(saved_ledger)
            held["pending"].append({"sex": "L", "season": 2027, "withheld_reason": "identity_pending"})
            ledger.write_text(json.dumps(held))
            git(ski, "add", ".")
            git(ski, "-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgsign=false", "commit", "-qm", "Synthetic all-dependent-components hold")
            allheld_manifest, allheld_root = run("all-components-held", eligible)
            allheld = json.loads(allheld_manifest.read_text())
            self.assertEqual("all_rating_components_pending", allheld["skip_reason"])
            self.assertEqual([], allheld["outputs"])
            self.assertFalse((allheld_root / "acquisition").exists())
            self.assertFalse((allheld_root / "workspace").exists())

            # Real production sampler body rejects invalid distributions before
            # drawing RNG; this is not a replacement sampler or model stub.
            guard = root / "invalid-sampler.R"
            guard.write_text("""args <- commandArgs(TRUE)
e <- parse(args[1]); body <- Filter(function(x) is.call(x) && identical(x[[1]], as.name('<-')) && identical(x[[2]], as.name('simulate_race_positions')), as.list(e))
stopifnot(length(body)==1); eval(body[[1]])
set.seed(73); before <- .Random.seed
bad <- list(list(athlete_id='1',mean=NA_real_,sd=4,n_actual_races=1))
err <- tryCatch({simulate_race_positions(bad);NULL},error=identity)
stopifnot(inherits(err,'error'),grepl('Invalid distribution',conditionMessage(err)),identical(before,.Random.seed))
""")
            subprocess.run(["Rscript", str(guard), str(BLOG / "content/post/alpine/drafts/race-picks-simulation.R")], check=True)
        finally:
            if temp:
                temp.cleanup()
