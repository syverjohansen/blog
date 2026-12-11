import csv
import shutil
import subprocess
import sys
import os
import tempfile
import unittest
from datetime import date
from pathlib import Path

from pipelines.skijump_prediction_history import prepare_histories
from pipelines.skijump_prediction_shadow import materialize_model_inputs


class CurrentPredictionHistoryTests(unittest.TestCase):
    def test_current_results_replace_stale_cache_for_both_matching_and_model(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            ski = root / "ski"
            base = ski / "elo/python/skijump/polars"
            (base / "excel365").mkdir(parents=True)
            (base / "relay/excel365").mkdir(parents=True)
            (base / "excel365/elevation.csv").write_text(
                "City,Elevation\nHinzenbach,264\n"
            )
            (base / "excel365/races.csv").write_text("Date,Sex\n11/29/2026,L\n")
            sources = []
            for label in ("men", "ladies"):
                accepted = base / f"relay/excel365/{label}_chrono.csv"
                accepted.write_text(
                    "ID,Skier,Date,City,Elo\n570,Pia Stütz,2026-11-28,Hinzenbach,1232.2\n571,Future,2026-11-29,Hinzenbach,1900\n"
                )
                sources.append(accepted)
                (base / f"excel365/{label}_chrono_elevation.csv").write_text(
                    "ID,Skier\n1,Stale\n"
                )
            originals = [p.read_bytes() for p in sources]
            prepared = root / "prepared"
            prepare_histories(ski, prepared, date(2026, 11, 29))
            with (prepared / "ladies_chrono_elevation.csv").open() as handle:
                rows = list(csv.DictReader(handle))
            self.assertEqual([r["ID"] for r in rows], ["570"])
            self.assertEqual(rows[0]["Elo"], "1232.2")
            self.assertEqual(rows[0]["Elevation"], "264")
            candidates = root / "candidates"
            candidates.mkdir()
            (candidates / "startlist_races_ladies.csv").write_text("ID\n570\n")
            individual, _ = materialize_model_inputs(
                run_root=root / "run",
                ski_root=ski,
                candidate_root=candidates,
                active_categories={"ladies"},
                history_root=prepared,
            )
            self.assertEqual(
                (individual / "ladies_chrono_elevation.csv").read_bytes(),
                (prepared / "ladies_chrono_elevation.csv").read_bytes(),
            )
            self.assertEqual([p.read_bytes() for p in sources], originals)
            self.assertIn(
                "Stale", (base / "excel365/ladies_chrono_elevation.csv").read_text()
            )
            (prepared / "men_chrono_elevation.csv").unlink()
            with self.assertRaisesRegex(
                RuntimeError, "prepared prediction input missing"
            ):
                materialize_model_inputs(
                    run_root=root / "missing",
                    ski_root=ski,
                    candidate_root=candidates,
                    active_categories={"ladies"},
                    history_root=prepared,
                )

    def test_workflow_builds_history_before_matching_and_reuses_it_in_model(self):
        source = (
            Path(__file__).parents[1]
            / ".github/workflows/ski-jumping-prediction-shadow.yml"
        ).read_text()
        self.assertIn("pipelines.skijump_event_predictions run", source)
        controller = (
            Path(__file__).parents[1] / "pipelines/skijump_event_predictions.py"
        ).read_text()
        self.assertLess(
            controller.index("prepare_histories(ski_root, history"),
            controller.index("normalizer.normalize_startlists("),
        )
        self.assertIn("history_root=history", controller)
        self.assertIn(
            'ladies_history=history / "ladies_chrono_elevation.csv"', controller
        )
        self.assertIn(
            "/elo/python/skijump/polars/relay/excel365/ladies_chrono.csv", source
        )


class PackagedPredictionRuntimeTests(unittest.TestCase):
    def test_exact_workflow_checkouts_import_history_helper_and_runner(self):
        repo = Path(__file__).resolve().parents[1]
        for workflow_name, module in (
            ("ski-jumping-prediction-shadow.yml", "skijump_event_predictions"),
            (
                "nordic-combined-prediction-shadow.yml",
                "nordic_combined_prediction_shadow",
            ),
        ):
            with (
                self.subTest(workflow=workflow_name),
                tempfile.TemporaryDirectory() as directory,
            ):
                workflow = (repo / ".github/workflows" / workflow_name).read_text()
                manifest = workflow.split("sparse-checkout: |", 1)[1].split(
                    "\n\n      - name:", 1
                )[0]
                paths = [
                    line.strip().lstrip("/")
                    for line in manifest.splitlines()
                    if line.strip()
                ]
                checkout = Path(directory)
                for relative in paths:
                    source = repo / relative
                    target = checkout / relative
                    if relative.rstrip("/") == "data/skijump/drafts/race-picks" and not source.exists():
                        # Generated forecasts legitimately do not exist before first publication.
                        continue
                    target.parent.mkdir(parents=True, exist_ok=True)
                    if source.is_dir():
                        shutil.copytree(source, target)
                    else:
                        shutil.copyfile(source, target)
                result = subprocess.run(
                    [
                        sys.executable,
                        "-c",
                        "from pipelines.skijump_prediction_history import prepare_histories; "
                        f"import pipelines.{module}",
                    ],
                    cwd=checkout,
                    env={**os.environ, "PYTHONPATH": ""},
                    capture_output=True,
                    text=True,
                )
                self.assertEqual(result.returncode, 0, result.stderr)


class NordicCombinedCurrentHistoryTests(unittest.TestCase):
    def test_nc_model_receives_current_rating_without_cached_files(self):
        from pipelines.nordic_combined_prediction_shadow import materialize_inputs

        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            base = root / "ski/elo/python/nordic-combined/polars"
            (base / "excel365").mkdir(parents=True)
            (base / "relay/excel365").mkdir(parents=True)
            (base / "excel365/elevation.csv").write_text("City,Elevation\nRuka,337\n")
            for label in ("men", "ladies"):
                (base / f"relay/excel365/{label}_chrono.csv").write_text(
                    "ID,Skier,Date,City,Elo\n1,Current Athlete,2026-11-28,Ruka,1600\n2,Future Athlete,2026-11-29,Ruka,2000\n"
                )
            prepared = root / "prepared"
            prepare_histories(
                root / "ski", prepared, date(2026, 11, 29), sport="nordic-combined"
            )
            individual, _, records = materialize_inputs(
                run_root=root / "run",
                ski_root=root / "ski",
                required_inputs=[
                    "elo/python/nordic-combined/polars/excel365/men_chrono_elevation.csv"
                ],
                history_root=prepared,
            )
            with (individual / "men_chrono_elevation.csv").open() as handle:
                rows = list(csv.DictReader(handle))
            self.assertEqual([r["ID"] for r in rows], ["1"])
            self.assertEqual(rows[0]["Elo"], "1600")
            self.assertEqual(rows[0]["Elevation"], "337")
            self.assertEqual(
                records[0]["sha256"],
                __import__("hashlib")
                .sha256((prepared / "men_chrono_elevation.csv").read_bytes())
                .hexdigest(),
            )

    def test_nc_workflow_prepares_before_matching_and_reuses_for_simulation(self):
        source = (
            Path(__file__).parents[1]
            / ".github/workflows/nordic-combined-prediction-shadow.yml"
        ).read_text()
        self.assertLess(
            source.index("- name: Prepare current accepted prediction histories"),
            source.index("- name: Normalize official startlists"),
        )
        self.assertIn('--history-root "$SHADOW_ROOT/accepted-history"', source)
        self.assertIn(
            '--men-history "$SHADOW_ROOT/accepted-history/men_chrono_elevation.csv"',
            source,
        )
        self.assertIn(
            "/elo/python/nordic-combined/polars/relay/excel365/men_chrono.csv", source
        )
