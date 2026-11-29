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
        self.assertLess(
            source.index("- name: Prepare current accepted prediction histories"),
            source.index("- name: Normalize official startlists"),
        )
        self.assertIn('--history-root "$SHADOW_ROOT/accepted-history"', source)
        self.assertIn(
            '--ladies-history "$SHADOW_ROOT/accepted-history/ladies_chrono_elevation.csv"',
            source,
        )
        self.assertIn(
            "/elo/python/skijump/polars/relay/excel365/ladies_chrono.csv", source
        )


class PackagedPredictionRuntimeTests(unittest.TestCase):
    def test_exact_workflow_blog_checkout_imports_forecast_history_and_runner(self):
        repo = Path(__file__).resolve().parents[1]
        workflow = (repo / ".github/workflows/ski-jumping-prediction-shadow.yml").read_text()
        manifest = workflow.split("sparse-checkout: |", 1)[1].split("\n\n      - name:", 1)[0]
        paths = [line.strip().lstrip("/") for line in manifest.splitlines() if line.strip()]
        with tempfile.TemporaryDirectory() as directory:
            checkout = Path(directory)
            for relative in paths:
                source = repo / relative
                target = checkout / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(source, target)
            result = subprocess.run([sys.executable, "-c",
                "from pipelines.skijump_prediction_history import prepare_histories; "
                "from pipelines.skijump_prediction_shadow import run_shadow"],
                cwd=checkout, env={**os.environ, "PYTHONPATH": ""}, capture_output=True, text=True)
            self.assertEqual(result.returncode, 0, result.stderr)
