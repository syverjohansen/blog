from __future__ import annotations

from contextlib import ExitStack
from datetime import date
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import types
import unittest
from unittest.mock import patch

from openpyxl import Workbook
from pipelines import skijump_event_predictions as module
from pipelines.skijump_prediction_contract import build_plan
from pipelines.skijump_prediction_shadow import (
    INDIVIDUAL_COLUMNS,
    TEAM_COLUMNS,
    SCHEMA_VERSION,
)

DAY = date(2099, 12, 11)
URL = "https://www.fis-ski.com/DB/general/results.html?sectorcode=JP&raceid="
ROW = {
    "Date": "12/11/2099",
    "Final_Date": "12/11/2099",
    "Startlist": URL + "7808",
    "Sex": "M",
    "City": "Test",
    "Country": "GER",
    "HillSize": "142",
    "RaceType": "Team Large",
    "Championship": "0",
    "Race": "7",
}
WOMEN = {
    **ROW,
    "Startlist": URL + "7824",
    "Sex": "L",
    "RaceType": "Large",
    "Final_Date": "12/12/2099",
}


class EventTests(unittest.TestCase):
    def setUp(self):
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.root = Path(self.directory.name)
        self.ski = self.root / "ski"
        self.blog = self.root / "blog"
        (self.blog / module.MODEL).parent.mkdir(parents=True)
        (self.blog / module.MODEL).write_text("accepted scientific model")
        self.rows = [ROW, WOMEN]
        self.fail = {"7808": "missing"}
        self.calls = []
        self.write_schedule()
        self.stack = ExitStack()
        self.addCleanup(self.stack.close)
        acquisition = types.SimpleNamespace(acquire_startlists=self.acquire)
        normalizer = types.SimpleNamespace(normalize_startlists=self.normalize)
        self.stack.enter_context(
            patch.object(
                module.importlib,
                "import_module",
                side_effect=lambda name: (
                    acquisition if name == "skijump_startlist_acquire" else normalizer
                ),
            )
        )
        self.stack.enter_context(
            patch.object(
                module,
                "prepare_histories",
                side_effect=lambda source, target, day: target.mkdir(),
            )
        )
        self.stack.enter_context(
            patch.object(module, "run_shadow", side_effect=self.shadow)
        )

    def write_schedule(self):
        module.csv_write(self.ski / module.SCHEDULE, list(ROW), self.rows)

    def acquire(self, **kwargs):
        native = kwargs["output_dir"].parent.name
        if self.fail.get(native) == "acquire":
            raise ValueError("/private/parser/internal trace")
        root = kwargs["output_dir"]
        _, schedule = module.csv_read(kwargs["schedule"])
        row = schedule[0]
        source = root / "sources/source.html"
        source.parent.mkdir(parents=True)
        source.write_text("official roster fixture")
        entrants = [
            {
                "source_url": row["Startlist"],
                "source_sha256": module.sha(source),
                "logical_date": DAY.isoformat(),
                "sex": row["Sex"],
                "race": row["Race"],
                "city": row["City"],
                "country": row["Country"],
                "hill_size": row["HillSize"],
                "race_type": row["RaceType"],
                "fis_competitor_id": str(i),
                "team_nation": "NOR",
                "team_name": f"Team{i}",
            }
            for i in (1, 2)
        ]
        module.csv_write(root / "startlists.csv", list(entrants[0]), entrants)
        report = {
            "prediction_eligible": self.fail.get(native) != "missing",
            "startlists_sha256": module.sha(root / "startlists.csv"),
            "events": [
                {
                    "source_url": row["Startlist"],
                    "fis_race_id": native,
                    "status": "official",
                    "entrant_rows": 2,
                    "source_file": "sources/source.html",
                    "source_sha256": module.sha(source),
                }
            ],
        }
        module.dump(root / "report.json", report)
        return report

    def normalize(self, **kwargs):
        native = kwargs["output_dir"].parent.name
        category = "men_team" if native == "7808" else "ladies"
        module.dump(
            kwargs["output_dir"] / "report.json",
            {
                "schema_version": "nordicnumbers.skijump-startlist-normalization/v1",
                "logical_date": DAY.isoformat(),
                "status": "ready",
                "prediction_eligible": True,
                "accepted_startlists_modified": False,
                "input_sha256": module.sha(kwargs["acquired_startlists"]),
                "entrant_rows": 2,
                "mapped_rows": 2,
                "unresolved_identities": 0,
                "outputs": {category: {"rows": 2}},
            },
        )
        return {"prediction_eligible": self.fail.get(native) != "identity"}

    def shadow(self, **kwargs):
        native = kwargs["output_root"].parent.name
        if self.fail.get(native) == "model":
            raise ValueError("R simulation failed")
        self.calls.append(native)
        fields, rows = module.csv_read(kwargs["ski_root"] / module.SCHEDULE)
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0]["Startlist"], URL + native)
        plan = build_plan(kwargs["ski_root"] / module.SCHEDULE, DAY)
        category = next(k for k, v in plan["categories"].items() if v)
        # Single-event workbook evidence, exercising the real publication parity gate.
        root = kwargs["output_root"] / "runs" / kwargs["run_id"]
        workbook_path = (
            root
            / "workbooks"
            / DAY.strftime("%Y%m%d")
            / module.CATEGORY_CONTRACTS[category]["workbook"]
        )
        workbook_path.parent.mkdir(parents=True)
        workbook = Workbook()
        sheet = workbook.active
        sheet.title = str(module.CATEGORY_CONTRACTS[category]["sheet_prefix"]) + (
            "" if category.endswith("_team") else " 1"
        )
        sheet.append(TEAM_COLUMNS if category.endswith("_team") else INDIVIDUAL_COLUMNS)
        for i in (1, 2):
            sheet.append(
                (f"Team{i}", "M", "Team Large", 50, 75, 90, 100, 100)
                if category.endswith("_team")
                else (f"Jumper{i}", i, "NOR", "L", 100, 50, 75, 90, 100, 100)
            )
        workbook.save(workbook_path)
        workbook.close()
        module.dump(root / "reports/plan.json", plan)
        report = {
            "schema_version": SCHEMA_VERSION,
            "status": "passed",
            "logical_date": DAY.isoformat(),
            "run_id": kwargs["run_id"],
            "code": {
                "blog_commit": kwargs["blog_commit"],
                "ski_commit": kwargs["ski_commit"],
            },
            "plan": "reports/plan.json",
            "publication": {"status": "disabled"},
            "startlist_source": "normalized_official_fis",
            "startlist_normalization_report": {
                "sha256": module.sha(kwargs["startlist_report"])
            },
            "inputs": [
                {
                    "role": module.SCHEDULE,
                    "sha256": module.sha(kwargs["ski_root"] / module.SCHEDULE),
                }
            ],
            "outputs": [
                {
                    "file": workbook_path.name,
                    "sha256": module.sha(workbook_path),
                    "sheets": {sheet.title: 2},
                }
            ],
        }
        path = root / "reports/shadow-report.json"
        module.dump(path, report)
        return path

    def run_fixture(self, name="out"):
        output = self.root / name
        result = module.run_events(
            blog_root=self.blog,
            ski_root=self.ski,
            output_root=output,
            logical_date=DAY,
            run_id="toy",
            n_simulations=250,
            random_seed=20260210,
            blog_commit="a" * 40,
            ski_commit="b" * 40,
        )
        return output, result

    def stage(self, output, name="stage"):
        return module.stage_events(
            output, self.blog, self.root / (name + ".json"), evaluation_date=DAY
        )

    def test_missing_men_does_not_block_women_and_final_date_is_preserved(self):
        output, result = self.run_fixture()
        self.assertEqual([e["status"] for e in result["events"]], ["pending", "passed"])
        self.assertEqual(result["events"][1]["identity"]["final_date"], "2099-12-12")
        self.assertEqual(result["publication"], {"status": "disabled"})
        staged = self.stage(output)
        self.assertEqual(staged["events"], ["7824"])
        fragment = (
            module.event_root(self.blog, DAY).parent / "ski-jumping.md"
        ).read_text()
        self.assertIn("FIS 7808: awaiting", fragment)
        self.assertIn("Final scheduled: 2099-12-12", fragment)
        self.assertIn("fis-7824-ladies_position_probabilities", fragment)
        self.assertNotIn("qualification result", fragment.lower())
        self.assertFalse(any(p.is_symlink() for p in output.rglob("*")))
        self.assertFalse((output / "events/7824/ski").exists())
        self.assertFalse(Path(result["events"][1]["shadow_report"]).is_absolute())

    def test_acquisition_identity_and_model_failures_are_independent(self):
        for failure in ("acquire", "identity", "model"):
            self.fail = {"7808": failure}
            output, result = self.run_fixture(failure)
            self.assertEqual(
                [e["status"] for e in result["events"]], ["blocked", "passed"]
            )
            self.assertTrue((output / result["events"][0]["failure_report"]).exists())
            self.assertNotIn("/private", json.dumps(result))

    def test_partial_to_complete_keeps_original_forecast_and_removes_pending(self):
        output, _ = self.run_fixture()
        self.stage(output)
        root = module.event_root(self.blog, DAY)
        before = {p: p.read_bytes() for p in root.glob("7824.*")}
        before.update(
            {p: p.read_bytes() for p in (self.blog / "data").rglob("fis-7824-*.json")}
        )
        self.fail = {}
        output2, result2 = self.run_fixture("complete")
        self.assertEqual(
            [e["status"] for e in result2["events"]], ["passed", "retained"]
        )
        self.assertEqual(self.calls.count("7824"), 1)
        self.assertEqual(self.stage(output2)["events"], ["7808"])
        self.assertEqual(before, {p: p.read_bytes() for p in before})
        combined = (root.parent / "ski-jumping.md").read_text()
        self.assertNotIn("Pending events:", combined)
        self.assertIn("FIS 7808", combined)
        self.assertIn("FIS 7824", combined)
        # Restaging is idempotent even after the forecast date; original is retained.
        late = module.stage_events(
            output, self.blog, self.root / "late.json", evaluation_date=date(2100, 1, 1)
        )
        self.assertEqual(late["retained"], ["7808", "7824"])
        self.assertEqual(late["pending"], 0)
        self.assertNotIn(
            "Pending events:", (root.parent / "ski-jumping.md").read_text()
        )

    def test_same_category_team_events_use_isolated_schedules_and_namespaces(self):
        self.rows = [ROW, {**ROW, "Startlist": URL + "7809", "Race": "8"}]
        self.write_schedule()
        self.fail = {}
        # Fixture normalizer must emit the correct category for both events.
        original = self.normalize

        def normalize(**kwargs):
            result = original(**kwargs)
            p = kwargs["output_dir"] / "report.json"
            doc = json.loads(p.read_text())
            doc["outputs"] = {"men_team": {"rows": 2}}
            module.dump(p, doc)
            return result

        with patch.object(
            module.importlib,
            "import_module",
            side_effect=lambda name: (
                types.SimpleNamespace(acquire_startlists=self.acquire)
                if name.endswith("acquire")
                else types.SimpleNamespace(normalize_startlists=normalize)
            ),
        ):
            output, result = self.run_fixture()
        self.assertEqual(result["passed"], 2)
        self.assertEqual(self.stage(output)["events"], ["7808", "7809"])
        self.assertEqual(
            len(list((self.blog / "data").rglob("fis-*-men_team*.json"))), 2
        )

    def test_invalid_event_proofs_write_nothing(self):
        output, original = self.run_fixture()
        for mutation in (
            "code",
            "source",
            "category",
            "model",
            "path",
            "workbook",
            "normalization",
            "final_date",
            "source_html",
            "entrant_rows",
        ):
            with self.subTest(mutation=mutation):
                summary = json.loads(json.dumps(original))
                event = summary["events"][1]
                if mutation == "code":
                    summary["code"]["ski_commit"] = "c" * 40
                elif mutation == "source":
                    event["identity"]["startlist"] = URL + "9999"
                elif mutation == "category":
                    event["identity"]["category"] = "men"
                elif mutation == "model":
                    summary["model_sha256"] = "c" * 64
                elif mutation == "final_date":
                    event["identity"]["final_date"] = "2099-12-13"
                elif mutation == "source_html":
                    source = output / "events/7824/acquired/sources/source.html"
                    saved = source.read_bytes()
                    source.write_bytes(b"wrong roster")
                elif mutation == "entrant_rows":
                    source = output / event["normalization_report"]
                    saved = source.read_bytes()
                    doc = json.loads(saved)
                    doc["mapped_rows"] = 1
                    module.dump(source, doc)
                elif mutation == "path":
                    event["shadow_report"] = "../outside.json"
                elif mutation == "workbook":
                    workbook = next(output.rglob("*.xlsx"))
                    saved = workbook.read_bytes()
                    workbook.write_bytes(b"invalid")
                elif mutation == "normalization":
                    norm = output / event["normalization_report"]
                    saved = norm.read_bytes()
                    norm.write_text("{}")
                module.dump(output / "events.json", summary)
                result = self.stage(output)
                self.assertEqual(result["events"], [])
                self.assertEqual(len(result["failures"]), 1)
                self.assertFalse((self.blog / "data").exists())
                if mutation == "workbook":
                    workbook.write_bytes(saved)
                if mutation == "normalization":
                    norm.write_bytes(saved)
                if mutation in ("source_html", "entrant_rows"):
                    source.write_bytes(saved)

    def test_stage_conflict_does_not_write_partial_event_or_block_other_ready_event(
        self,
    ):
        self.fail = {}
        output, _ = self.run_fixture()
        target = (
            self.blog
            / "data/skijump/drafts/race-picks/20991211/fis-7808-men_team_position_probabilities.json"
        )
        target.parent.mkdir(parents=True)
        target.write_text("original")
        result = self.stage(output)
        self.assertEqual(result["events"], ["7824"])
        self.assertEqual(target.read_text(), "original")
        self.assertFalse((module.event_root(self.blog, DAY) / "7808.md").exists())
        self.assertNotIn(
            str(self.root),
            (module.event_root(self.blog, DAY).parent / "ski-jumping.md").read_text(),
        )

    def test_existing_proof_tampering_is_blocked_and_not_resimulated(self):
        output, _ = self.run_fixture()
        self.stage(output)
        fragment = module.event_root(self.blog, DAY) / "7824.md"
        fragment.write_text("**Projected teams:** this wording does not define basis")
        _, result = self.run_fixture("tampered")
        self.assertEqual(result["events"][1]["status"], "blocked")
        self.assertEqual(self.calls.count("7824"), 1)

    def test_runner_checkout_includes_forecast_files_for_retention_proof(self):
        source = (Path(__file__).resolve().parents[1] / ".github/workflows/ski-jumping-prediction-shadow.yml").read_text()
        shadow_job = source.split("  shadow:\n", 1)[1].split("\n  publish:\n", 1)[0]
        checkout = shadow_job.split("sparse-checkout: |", 1)[1].split("\n\n      - name:", 1)[0]
        self.assertIn("/race-picks/fragments/", checkout)
        self.assertIn("/data/skijump/drafts/race-picks/", checkout)

    def test_no_work_avoids_imports_histories_and_model_reads(self):
        self.rows = []
        self.write_schedule()
        (self.blog / module.MODEL).unlink()
        with (
            patch.object(module, "prepare_histories") as histories,
            patch.object(module.importlib, "import_module") as imports,
        ):
            output, result = self.run_fixture()
        histories.assert_not_called()
        imports.assert_not_called()
        self.assertEqual(result["passed"], 0)
        self.assertEqual(self.stage(output)["status"], "waiting")

    def test_cli_no_work_and_help(self):
        self.rows = []
        self.write_schedule()
        # Use a real subprocess for CLI argument wiring, outside fixture mocks.
        root = Path(__file__).resolve().parents[1]
        output = self.root / "cli"
        result = subprocess.run(
            [
                sys.executable,
                "-m",
                "pipelines.skijump_event_predictions",
                "run",
                "--blog-root",
                str(self.blog),
                "--ski-root",
                str(self.ski),
                "--output-root",
                str(output),
                "--logical-date",
                DAY.isoformat(),
                "--run-id",
                "cli",
                "--blog-commit",
                "a" * 40,
                "--ski-commit",
                "b" * 40,
            ],
            cwd=root,
            capture_output=True,
            text=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(result.stdout)["events"], [])
        result = subprocess.run(
            [
                sys.executable,
                "-m",
                "pipelines.skijump_event_predictions",
                "stage",
                "--artifact",
                str(output),
                "--repository",
                str(self.blog),
                "--report",
                str(self.root / "cli-stage.json"),
            ],
            cwd=root,
            capture_output=True,
            text=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(json.loads(result.stdout)["status"], "waiting")

    def test_runner_through_canonical_shadow_and_publication_with_mocked_R(self):
        from pipelines.skijump_prediction_shadow import run_shadow as canonical_shadow

        def history(source, target, day):
            target.mkdir()
            for label in ("men", "ladies"):
                (target / (label + "_chrono_elevation.csv")).write_text(
                    "ID,Date,Elo\n1,2099-12-10,1500\n"
                )

        original = self.normalize

        def normalize(**kwargs):
            result = original(**kwargs)
            candidate = kwargs["output_dir"] / "candidates/startlist_races_ladies.csv"
            rows = [
                {
                    "ID": str(i),
                    "Skier": f"Jumper{i}",
                    "Nation": "NOR",
                    "Race_Date": DAY.isoformat(),
                }
                for i in (1, 2)
            ]
            module.csv_write(candidate, list(rows[0]), rows)
            report_path = kwargs["output_dir"] / "report.json"
            report = json.loads(report_path.read_text())
            report["outputs"] = {
                "ladies": {
                    "file": "candidates/" + candidate.name,
                    "rows": 2,
                    "sha256": module.sha(candidate),
                }
            }
            module.dump(report_path, report)
            return result

        def command_runner(command, **kwargs):
            env = kwargs["env"]
            self.assertEqual(env["NORDIC_N_SIMULATIONS"], "250")
            self.assertEqual(env["NORDIC_RANDOM_SEED"], "20260210")
            _, rows = module.csv_read(Path(env["NORDIC_INPUT_ROOT"]) / "races.csv")
            self.assertEqual([row["Startlist"] for row in rows], [URL + "7824"])
            target = (
                Path(env["NORDIC_OUTPUT_ROOT"])
                / "20991211/ladies_position_probabilities.xlsx"
            )
            target.parent.mkdir(parents=True)
            workbook = Workbook()
            sheet = workbook.active
            sheet.title = "Ladies Race 1"
            sheet.append(INDIVIDUAL_COLUMNS)
            for i in (1, 2):
                sheet.append((f"Jumper{i}", i, "NOR", "L", 100, 50, 75, 90, 100, 100))
            workbook.save(target)
            workbook.close()
            return types.SimpleNamespace(returncode=0)

        with (
            patch.object(module, "prepare_histories", side_effect=history),
            patch.object(
                module,
                "run_shadow",
                side_effect=lambda **kwargs: canonical_shadow(
                    **kwargs, command_runner=command_runner
                ),
            ),
            patch.object(
                module.importlib,
                "import_module",
                side_effect=lambda name: (
                    types.SimpleNamespace(acquire_startlists=self.acquire)
                    if name.endswith("acquire")
                    else types.SimpleNamespace(normalize_startlists=normalize)
                ),
            ),
        ):
            output, result = self.run_fixture()
        self.assertEqual(result["passed"], 1)
        self.assertEqual(self.stage(output)["events"], ["7824"])

    def test_past_candidate_and_legacy_aggregate_cannot_be_published(self):
        output, _ = self.run_fixture()
        result = module.stage_events(
            output, self.blog, self.root / "past.json", evaluation_date=date(2100, 1, 1)
        )
        self.assertEqual(result["events"], [])
        self.assertFalse((self.blog / "data").exists())
        aggregate = module.event_root(self.blog, DAY).parent / "ski-jumping.md"
        aggregate.parent.mkdir(parents=True)
        aggregate.write_text("original official forecast")
        with self.assertRaisesRegex(ValueError, "reviewed event migration"):
            self.stage(output)
        self.assertEqual(aggregate.read_text(), "original official forecast")

    def test_source_urls_and_pins_are_strict(self):
        for bad in (
            URL + "1&raceid=2",
            URL.replace("www.fis-ski.com", "evil.example") + "1",
            URL.replace("JP", "CC") + "1",
        ):
            with self.assertRaises(ValueError):
                module.race_id(bad)
        with self.assertRaisesRegex(ValueError, "full SHAs"):
            module.run_events(
                blog_root=self.blog,
                ski_root=self.ski,
                output_root=self.root / "bad",
                logical_date=DAY,
                run_id="test",
                n_simulations=250,
                random_seed=1,
                blog_commit="main",
                ski_commit="b" * 40,
            )


if __name__ == "__main__":
    unittest.main()
