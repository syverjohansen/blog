"""RUN-EXPORT-02 reviewer regressions: earliest failures and actual route binding."""

import copy
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import test_model_run_evidence as fixture

e = fixture.e


def bytes_under(root):
    return {
        str(p.relative_to(root)): p.read_bytes() for p in root.rglob("*") if p.is_file()
    }


@unittest.skipUnless(
    shutil.which("Rscript"), "R evidence fixtures run in dedicated model-evidence CI"
)
class RouteAndPreflightReviewTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        fixture.ExportTests.setUpClass.__func__(cls)

    @classmethod
    def tearDownClass(cls):
        fixture.ExportTests.tearDownClass.__func__(cls)

    def altered(self, mutate):
        m = copy.deepcopy(self.manifest)
        mutate(m)
        for key, value in [
            ("forecast_snapshot_id", m["events"]),
            ("planned_events_sha256", m["planned_events"]),
            ("attempt_ledger_sha256", m["attempt_ledger"]),
        ]:
            m[key] = e.hash_value(value)
        return m

    def test_review03_retained_wrong_target_finalize_and_stage(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            public = Path(tmp) / "public"
            e.stage(self.root / "model-run-evidence.json", public, "fixture-run", True)
            before = bytes_under(public)
            path = root / "events/999999.json"
            raw = json.loads(path.read_text())
            # Exact review counterexample: retained schedule/RDS bytes unchanged.
            raw.update(
                race_type="Distance_C_Ms",
                variant_id="xc-individual:distance-c-ms",
                fit_id="men_Distance_C_Ms",
            )
            raw["model"]["fit_id"] = "men_Distance_C_Ms"
            e.write(path, raw)
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")
            self.assertFalse(
                json.loads((root / "attempt-ledger.json").read_text())["export_ready"]
            )
            with self.assertRaises(e.EvidenceError):
                e.stage(root / "model-run-evidence.json", public, "fixture-run", True)
            self.assertEqual(before, bytes_under(public))

    def test_review03_public_target_matrix_rejects_before_staging(self):
        def distance(m):
            return next(x for x in m["events"] if x["source_event_id"] == "999999")

        mutations = [
            (
                "distance_to_sprint",
                lambda m: distance(m)["schedule"].update(Distance="Sprint", MS=0),
            ),
            (
                "freestyle_to_classic",
                lambda m: distance(m)["schedule"].update(Technique="C"),
            ),
            ("mass_to_individual", lambda m: distance(m)["schedule"].update(MS=0)),
            ("gender", lambda m: distance(m)["schedule"].update(Sex="L")),
            (
                "wrong_fit",
                lambda m: distance(m)["model_artifact"].update(
                    fit_id="ladies_Sprint_C"
                ),
            ),
            ("namespace", lambda m: distance(m).update(source_namespace="FIS:AL")),
            ("stage", lambda m: distance(m).update(stage="qualification")),
            ("team_relay", lambda m: distance(m)["schedule"].update(Distance="Rel")),
            ("team_sprint", lambda m: distance(m)["schedule"].update(Distance="Ts")),
            ("invalid_ms", lambda m: distance(m)["schedule"].update(MS=2)),
            (
                "plan_source",
                lambda m: m["planned_events"][0].update(source_event_id="123456"),
            ),
            (
                "ledger_source",
                lambda m: m["attempt_ledger"][0].update(source_event_id="123456"),
            ),
            (
                "failed_plan_source",
                lambda m: next(
                    x for x in m["planned_events"] if x["source_event_id"] == "777777"
                ).update(source_event_id="123456"),
            ),
            (
                "failed_ledger_source",
                lambda m: next(
                    x for x in m["attempt_ledger"] if x["source_event_id"] == "777777"
                ).update(source_event_id="123456"),
            ),
        ]
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "public"
            e.stage(self.root / "model-run-evidence.json", out, "fixture-run", True)
            original = bytes_under(out)
            for name, mutate in mutations:
                with self.subTest(case=name):
                    m = self.altered(mutate)
                    with self.assertRaises(e.EvidenceError):
                        e.validate_manifest(m, "fixture-run")
                    path = Path(tmp) / "altered.json"
                    e.write(path, m)
                    with self.assertRaises(e.EvidenceError):
                        e.stage(path, out, "fixture-run", True)
                    self.assertEqual(original, bytes_under(out))

    def test_review03_consistent_raw_relabel_rejects_before_success_manifest_write(
        self,
    ):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            prior = (root / "model-run-evidence.json").read_bytes()
            p = root / "events/999999.json"
            raw = json.loads(p.read_text())
            raw.update(
                race_type="Distance_C_Ms",
                variant_id="xc-individual:distance-c-ms",
                fit_id="men_Distance_C_Ms",
            )
            raw["model"]["fit_id"] = "men_Distance_C_Ms"
            raw["schedule"]["Technique"] = "C"
            e.write(p, raw)
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")
            # Even an internally consistent relabel must meet retained F schedule
            # before replacing a success envelope. Honest failure ledger is updated.
            self.assertEqual(prior, (root / "model-run-evidence.json").read_bytes())
            self.assertFalse(
                json.loads((root / "attempt-ledger.json").read_text())["export_ready"]
            )

    def test_review03_raw_fit_identity_bound(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "run"
            shutil.copytree(self.root, root)
            p = root / "events/999999.json"
            raw = json.loads(p.read_text())
            raw["fit_id"] = "ladies_Distance_F_Ms"
            e.write(p, raw)
            with self.assertRaises(e.EvidenceError):
                e.finalize(root, "fixture-run")

    def test_review03_resolver_matches_pinned_production_matrix(self):
        # Read/call ONLY the pinned declaration; never source its top-level fit.
        script = """a<-commandArgs(TRUE);x<-parse(a[1]);z<-Filter(function(v)is.call(v)&&identical(v[[1]],as.name('<-'))&&identical(v[[2]],as.name('determine_race_type_key')),x);env<-new.env();eval(z[[1]],env);for(d in c('Sprint','20'))for(t in c('C','F','P','Unknown',''))for(ms in 0:1){v<-env$determine_race_type_key(d,t,ms);cat(d,t,ms,ifelse(is.na(v),'NA',v),sep='|');cat('\\n')}"""
        result = subprocess.run(
            ["Rscript", "-e", script, str(fixture.CANDIDATE / e.ENTRY)],
            capture_output=True,
            text=True,
            check=True,
        )
        checked = 0
        for line in result.stdout.splitlines():
            d, technique, ms, expected = line.split("|")
            row = {"Distance": d, "Technique": technique, "MS": int(ms)}
            if expected == "NA":
                with self.assertRaises(e.EvidenceError):
                    e.expected_race_type(row)
            else:
                self.assertEqual(e.expected_race_type(row), expected)
            checked += 1
        self.assertEqual(checked, 20)
        # read.csv may infer numeric Distance on an all-distance daily file.
        m = copy.deepcopy(self.manifest)
        event = next(x for x in m["events"] if x["source_event_id"] == "999999")
        event["schedule"]["Distance"] = 20
        m["forecast_snapshot_id"] = e.hash_value(m["events"])
        e.validate_manifest(m, "fixture-run")
        # Both supported sexes and each actual variant bind to exact fit identity.
        for distance, technique, ms in [
            ("Sprint", "C", 0),
            ("Sprint", "F", 1),
            ("20", "C", 0),
            ("20", "C", 1),
            ("20", "F", 0),
            ("20", "F", 1),
            ("20", "P", 0),
            ("20", "Unknown", 0),
        ]:
            for sex, gender in [("M", "men"), ("L", "ladies")]:
                event = copy.deepcopy(self.manifest["events"][0])
                event["schedule"].update(
                    Distance=distance, Technique=technique, MS=ms, Sex=sex
                )
                event["gender"] = gender
                target = e.expected_race_type(event["schedule"])
                event["race_type"] = target
                event["variant_id"] = (
                    "xc-individual:" + target.replace("_", "-").lower()
                )
                event["model_artifact"]["fit_id"] = gender + "_" + target
                e.validate_event_target(event)

    def test_review03_earliest_source_checkout_and_schedule_failure_retention(self):
        import yaml

        steps = yaml.safe_load((fixture.CANDIDATE / e.WORKFLOW).read_text())["jobs"][
            "predict-and-publish"
        ]["steps"]
        names = [x.get("name", "") for x in steps]
        source = next(x for x in steps if x.get("id") == "source")
        params = next(x for x in steps if x.get("id") == "parameters")
        reconcile = next(x for x in steps if x.get("id") == "evidence")
        final_upload = next(
            x for x in steps if x.get("name") == "Retain individual prediction evidence"
        )
        self.assertIs(steps[0], params)
        self.assertLess(names.index(params["name"]), names.index(source["name"]))
        self.assertEqual(steps[1]["if"], "always()")
        self.assertIn("upload-artifact", steps[1]["uses"])
        self.assertEqual(reconcile["if"], "always()")
        self.assertEqual(final_upload["if"], "always()")
        plan = next(x for x in steps if x.get("id") == "plan")
        acquire = next(x for x in steps if x.get("id") == "schedule")
        checkout = next(x for x in steps if x.get("id") == "runtime_checkout")
        pre_index = next(
            x
            for x in steps
            if x.get("name") == "Index preflight evidence before runtime checkout"
        )
        self.assertEqual(pre_index["if"], "always()")
        self.assertLess(names.index(pre_index["name"]), names.index(checkout["name"]))
        self.assertLess(names.index(acquire["name"]), names.index(plan["name"]))
        self.assertLess(names.index(plan["name"]), names.index(checkout["name"]))
        # Execute exact shell blocks on a living runner, replacing gh/checkout only.
        for failure in ("source", "schedule", "runtime_checkout"):
            with self.subTest(failure=failure), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                runner_temp = work / "runner-temp"
                root = runner_temp / "cross-country-model-evidence"
                bindir = work / "bin"
                bindir.mkdir()
                stub = bindir / "gh"
                stub.write_text(
                    '#!/bin/bash\nif [[ "$FAILURE" == source ]]; then exit 7; fi\nif [[ "$*" == *contents/* ]]; then\n if [[ "$FAILURE" == schedule ]]; then exit 7; fi\n cat "$FIXTURE_SCHEDULE"\nelse\n printf \'%040d\\n\' 1\nfi\n'
                )
                stub.chmod(0o755)
                output = work / "output"
                output.touch()
                envfile = work / "env"
                envfile.touch()
                env = dict(
                    os.environ,
                    PATH=str(bindir) + os.pathsep + os.environ["PATH"],
                    RUNNER_TEMP=str(runner_temp),
                    NORDIC_MODEL_EVIDENCE_ROOT=str(root),
                    MODEL_EVIDENCE_RUN_ID="earliest-fixture",
                    NORDIC_PREDICTION_OUTPUT_ROOT=str(work / "predictions"),
                    NORDIC_LOG_ROOT=str(work / "logs"),
                    GITHUB_OUTPUT=str(output),
                    GITHUB_ENV=str(envfile),
                    SKI_REF="main",
                    FAILURE=failure,
                    NORDIC_SKI_DATA_ROOT=str(work / "not-checked-out"),
                    SOURCE_OUTCOME="failure" if failure == "source" else "success",
                    SCHEDULE_OUTCOME="failure" if failure == "schedule" else "success",
                    PLAN_OUTCOME="success"
                    if failure == "runtime_checkout"
                    else "skipped",
                    RUNTIME_CHECKOUT_OUTCOME="failure"
                    if failure == "runtime_checkout"
                    else "skipped",
                    CALCULATION_OUTCOME="skipped",
                )

                def run(step, work=work, env=env):
                    return subprocess.run(
                        ["bash", "-e", "-o", "pipefail", "-c", step["run"]],
                        cwd=work,
                        env=env,
                        capture_output=True,
                        text=True,
                        check=False,
                    )

                bootstrap = run(params)
                self.assertEqual(bootstrap.returncode, 0, bootstrap.stderr)
                # Mirror the hosted runner: the bootstrap derives paths from
                # RUNNER_TEMP and exports them through GITHUB_ENV for later steps.
                exported = dict(line.split("=", 1) for line in envfile.read_text().splitlines())
                self.assertEqual(exported["NORDIC_MODEL_EVIDENCE_ROOT"], str(root))
                env.update(exported)
                initial = json.loads((root / "attempt-ledger.json").read_text())
                self.assertEqual(initial["plan_scope"], "unknown")
                self.assertIsNone(initial["source_resolution"]["ski_revision"])
                self.assertTrue((root / "artifact-index.json").exists())
                logical_date = dict(
                    x.split("=", 1) for x in output.read_text().splitlines()
                )["logical_date"]
                source_result = run(source)
                if failure == "source":
                    self.assertEqual(source_result.returncode, 7)
                else:
                    self.assertEqual(source_result.returncode, 0)
                    outputs = dict(
                        x.split("=", 1) for x in output.read_text().splitlines()
                    )
                    schedule = work / "schedule.csv"
                    schedule.write_text(
                        (self.root / "initial-schedule.csv")
                        .read_text()
                        .replace("01/21/2026", logical_date)
                    )
                    env.update(
                        SKI_SHA=outputs["ski_sha"],
                        BLOG_SHA=outputs["blog_sha"],
                        FIXTURE_SCHEDULE=str(schedule),
                    )
                    acquisition = run(acquire)
                    if failure == "schedule":
                        self.assertEqual(acquisition.returncode, 7)
                    else:
                        self.assertEqual(acquisition.returncode, 0, acquisition.stderr)
                        env.update(
                            LOGICAL_DATE=logical_date,
                            NORDIC_PLAN_SCHEDULE_PATH=str(
                                root / "acquired-schedule.csv"
                            ),
                        )
                        bound = run(plan)
                        self.assertEqual(bound.returncode, 0, bound.stderr)
                        self.assertEqual(
                            len(
                                json.loads((root / "attempt-ledger.json").read_text())[
                                    "attempts"
                                ]
                            ),
                            3,
                        )
                        # The checkout action is deliberately failed; no blog helper exists.
                indexed = run(pre_index)
                self.assertEqual(indexed.returncode, 0, indexed.stderr)
                index = json.loads((root / "artifact-index.json").read_text())
                self.assertTrue(
                    all(
                        e.digest(root / x["path"]) == x["sha256"]
                        for x in index["files"]
                    )
                )
                # Partial acquisition and interrupted atomic writes are transient;
                # the final stable-file index must not hash itself or these files.
                transients = [
                    "acquired-schedule.csv.tmp",
                    ".evidence-interrupted",
                    "tmpinterrupted",
                    "download.part",
                    "pending.partial",
                    "pending.temp",
                ]
                for name in transients:
                    (root / name).write_text("incomplete")
                result = run(reconcile)
                self.assertEqual(result.returncode, 0, result.stderr)
                ledger = json.loads((root / "attempt-ledger.json").read_text())
                self.assertFalse(ledger["export_ready"])
                self.assertEqual(
                    ledger["failure_outcomes"]["SOURCE_OUTCOME"], env["SOURCE_OUTCOME"]
                )
                self.assertEqual(
                    ledger["plan_scope"],
                    "complete" if failure == "runtime_checkout" else "unknown",
                )
                self.assertEqual(
                    len(ledger["attempts"]), 3 if failure == "runtime_checkout" else 0
                )
                self.assertTrue((root / "artifact-index.json").exists())
                self.assertTrue((root / "bootstrap-receipt.json").exists())
                final_index = json.loads((root / "artifact-index.json").read_text())
                indexed_names = {x["path"] for x in final_index["files"]}
                self.assertNotIn("artifact-index.json", indexed_names)
                self.assertTrue(indexed_names.isdisjoint(transients))
                self.assertTrue(
                    {"attempt-ledger.json", "bootstrap-receipt.json"} <= indexed_names
                )
                self.assertTrue(
                    all(
                        e.digest(root / x["path"]) == x["sha256"]
                        for x in final_index["files"]
                    )
                )
                self.assertFalse(list(root.glob(".evidence-index-*")))
                self.assertIn(
                    "${{ runner.temp }}/cross-country-model-evidence/",
                    final_upload["with"]["path"],
                )
