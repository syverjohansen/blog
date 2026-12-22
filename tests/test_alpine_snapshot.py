from __future__ import annotations

import json
import hashlib
import polars as pl
import tempfile
import unittest
from datetime import date
from pathlib import Path

from pipelines.alpine_snapshot import (
    INPUTS,
    SnapshotError,
    create_snapshot,
    materialize_snapshot,
)


class AlpineSnapshotTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory(prefix="alpine-snapshot-unit-")
        self.root = Path(self.temporary.name)
        self.inputs = self.root / "inputs"
        self.store = self.root / "store"
        self.inputs.mkdir()
        for filename in INPUTS.values():
            (self.inputs / filename).write_text(
                "ID,Date,Value\n1,2026-03-25,10.5\n2,2026-03-25,20.5\n",
                encoding="utf-8",
            )

    def tearDown(self) -> None:
        self.temporary.cleanup()

    def test_create_reuse_and_materialize(self) -> None:
        first = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        second = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        self.assertEqual("created", first["status"])
        self.assertEqual("reused", second["status"])
        self.assertEqual(first["snapshot_id"], second["snapshot_id"])
        self.assertEqual(first["manifest_sha256"], second["manifest_sha256"])

        materialized = self.root / "materialized"
        result = materialize_snapshot(
            Path(first["manifest_path"]).parent,
            materialized,
        )
        self.assertEqual("materialized", result["status"])
        self.assertEqual(
            set(INPUTS.values()), {item["file"] for item in result["outputs"]}
        )

    def test_hive_path_keys_are_not_dataset_columns(self) -> None:
        (self.inputs / INPUTS["race_schedule"]).write_text(
            "Date,Startlist,Sex,City,Country,Distance,Period,Championship,Race\n"
            "12/18/2026,https://example.invalid/131604,L,Fictional,Switzerland,Super G,2,0,9\n",
            encoding="utf-8",
        )
        snapshot = create_snapshot(self.inputs, self.store, date(2026, 12, 18))
        directory = Path(snapshot["manifest_path"]).parent
        self.assertIn("logical_date=2026-12-18", str(directory))
        materialized = self.root / "file-only"
        materialize_snapshot(directory, materialized)
        observed = pl.read_csv(materialized / INPUTS["race_schedule"])
        self.assertEqual(observed.shape, (1, 9))
        self.assertEqual(observed.columns, ["Date", "Startlist", "Sex", "City", "Country", "Distance", "Period", "Championship", "Race"])
        self.assertNotIn("logical_date", observed.columns)
        self.assertNotIn("snapshot_id", observed.columns)
        self.assertEqual(observed["Sex"].to_list(), ["L"])

    def test_declared_path_named_columns_keep_physical_values(self) -> None:
        (self.inputs / INPUTS["race_schedule"]).write_text(
            "ID,Date,logical_date,snapshot_id\n1,2026-03-25,source-day,source-token\n",
            encoding="utf-8",
        )
        snapshot = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        output = self.root / "declared-column-output"
        materialize_snapshot(Path(snapshot["manifest_path"]).parent, output)
        observed = pl.read_csv(output / INPUTS["race_schedule"])
        self.assertEqual(observed["logical_date"].to_list(), ["source-day"])
        self.assertEqual(observed["snapshot_id"].to_list(), ["source-token"])

    def test_physical_shape_and_schema_guards_remain_strict(self) -> None:
        for mutation in ("extra-column", "changed-type"):
            with self.subTest(mutation=mutation):
                store = self.root / mutation
                snapshot = create_snapshot(self.inputs, store, date(2026, 3, 25))
                manifest_path = Path(snapshot["manifest_path"])
                manifest = json.loads(manifest_path.read_text())
                dataset = next(d for d in manifest["datasets"] if d["dataset_id"] == "race_schedule")
                parquet = manifest_path.parent / dataset["parquet_file"]
                frame = pl.read_parquet(parquet, hive_partitioning=False)
                if mutation == "extra-column":
                    frame = frame.with_columns(pl.lit("not path metadata").alias("unexpected"))
                else:
                    frame = frame.with_columns(pl.col("Value").cast(pl.Utf8))
                frame.write_parquet(parquet)
                dataset["parquet_sha256"] = hashlib.sha256(parquet.read_bytes()).hexdigest()
                manifest_path.write_text(json.dumps(manifest))
                with self.assertRaisesRegex(SnapshotError, "shape mismatch" if mutation == "extra-column" else "schema mismatch"):
                    materialize_snapshot(manifest_path.parent, self.root / (mutation + "-out"))

    def test_materialization_error_retains_structured_guard(self) -> None:
        from pipelines.test_pipeline import snapshot_failure_details
        report = self.root / "failure.json"
        report.write_text(json.dumps({"status": "failed", "error": "Parquet shape mismatch: race_schedule.parquet"}))
        message = snapshot_failure_details(report, "incidental CPU warning")
        self.assertTrue(message.startswith("Parquet shape mismatch: race_schedule.parquet"))
        self.assertIn("incidental CPU warning", message)
        report.write_text("incomplete JSON")
        self.assertEqual(snapshot_failure_details(report, "actual process error"), "actual process error")
        report.unlink()
        self.assertEqual(snapshot_failure_details(report, "actual process error"), "actual process error")

    def test_tampered_object_is_rejected(self) -> None:
        snapshot = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        parquet = Path(snapshot["manifest_path"]).parent / "race_schedule.parquet"
        with parquet.open("ab") as handle:
            handle.write(b"tampered")
        with self.assertRaisesRegex(SnapshotError, "digest verification"):
            create_snapshot(self.inputs, self.store, date(2026, 3, 25))

    def test_current_snapshot_accepts_only_the_applicable_startlist(self) -> None:
        (self.inputs / INPUTS["men_startlist"]).unlink()

        snapshot = create_snapshot(
            self.inputs,
            self.store,
            date(2026, 11, 14),
            allow_partial_startlists=True,
        )
        manifest = json.loads(
            Path(snapshot["manifest_path"]).read_text(encoding="utf-8")
        )
        dataset_ids = {dataset["dataset_id"] for dataset in manifest["datasets"]}

        self.assertEqual("applicable_startlists", manifest["input_mode"])
        self.assertNotIn("men_startlist", dataset_ids)
        self.assertIn("ladies_startlist", dataset_ids)

    def test_current_snapshot_still_requires_one_startlist(self) -> None:
        for dataset_id in ("men_startlist", "ladies_startlist"):
            (self.inputs / INPUTS[dataset_id]).unlink()
        with self.assertRaisesRegex(SnapshotError, "no Alpine startlist"):
            create_snapshot(
                self.inputs,
                self.store,
                date(2026, 11, 14),
                allow_partial_startlists=True,
            )

    def test_materialize_rejects_unsafe_manifest_filename(self) -> None:
        snapshot = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        manifest_path = Path(snapshot["manifest_path"])
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        manifest["datasets"][0]["parquet_file"] = "../escape.parquet"
        manifest_path.write_text(json.dumps(manifest), encoding="utf-8")
        with self.assertRaisesRegex(SnapshotError, "unsafe snapshot filename"):
            materialize_snapshot(manifest_path.parent, self.root / "materialized")

    def test_materialize_rejects_manifest_schema_drift(self) -> None:
        snapshot = create_snapshot(self.inputs, self.store, date(2026, 3, 25))
        manifest_path = Path(snapshot["manifest_path"])
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        manifest["datasets"][0]["schema"][0]["type"] = "String"
        manifest_path.write_text(json.dumps(manifest), encoding="utf-8")
        with self.assertRaisesRegex(SnapshotError, "schema mismatch"):
            materialize_snapshot(manifest_path.parent, self.root / "materialized")


if __name__ == "__main__":
    unittest.main()
