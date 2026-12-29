"""Tiny fictional canonical-base -> model preparation -> site consumer slice."""

import csv
from datetime import date
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

from pipelines.cross_country_history import base_snapshot, digest
from pipelines.cross_country_individual_publication import (
    IndividualPublicationError, prepare_elevation_histories, verify_elevation_histories,
)
from pipelines.cross_country_site_data import CURRENT_RATINGS, write_site_data


ROOT = Path(__file__).resolve().parents[1]


def write_csv(path, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as handle:
        writer = csv.DictWriter(handle, list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def fictional(sex, day, season, event, race):
    row = dict(Date=day, City="Fictional Hill", Country="Fiction", Sex=sex,
               Distance="10", Technique="C", Event=event, MS="0", Place="1",
               Skier="Imaginary " + sex, Nation="NOR", ID="1" if sex == "M" else "2",
               Season=str(season), Race=str(race), Birthday="2000-01-01", Age="26", Exp="3")
    row.update({key: "1412.125" for key in CURRENT_RATINGS.values()})
    row.update({key: "1402.25" for key in CURRENT_RATINGS})
    return row


class CanonicalHistoryE2E(unittest.TestCase):
    def test_next_season_stale_copy_real_prepare_site_repeat_and_negatives(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            data = root / "excel365"
            for gender, sex in (("men", "M"), ("ladies", "L")):
                rows = [fictional(sex, "2026-05-01", 2026, "Offseason", 0),
                        fictional(sex, "2026-11-27", 2027, "World Cup", 1),
                        fictional(sex, "2026-12-28", 2027, "World Cup", 2),
                        fictional(sex, "2027-01-01", 2027, "World Cup", 3)]
                write_csv(data / f"{gender}_chrono.csv", rows)
                write_csv(data / f"{gender}_chrono_elevation.csv", rows[:1])
            write_csv(data / "elevation.csv", [{"City": "fictional hill", "Elevation": "123.5"}])
            write_csv(data / "races.csv", [{"Date": "2026-12-28", "Sex": "M", "Distance": "10", "Technique": "C"}])
            def git(*args):
                return subprocess.check_output(["git", "-C", str(root), *args], stderr=subprocess.STDOUT).decode().strip()
            git("init", "-q")
            git("add", ".")
            git("-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "commit", "-qm", "Fictional source only")
            revision = git("rev-parse", "HEAD")
            source_before = {name: digest(data / name) for name in ("men_chrono.csv", "ladies_chrono.csv", "elevation.csv")}
            command = [sys.executable, "-B", "-m", "pipelines.cross_country_individual_publication", "prepare",
                       "--schedule", str(data / "races.csv"), "--logical-date", "2026-12-28", "--data-root", str(data),
                       "--source-root", str(root), "--source-ref", revision]
            subprocess.run(command, cwd=ROOT, check=True)
            receipt = json.loads((data / "history-source.json").read_text())
            self.assertEqual(receipt["source_ref"], revision)
            self.assertEqual(receipt["cutoff_exclusive"], "2026-12-28")
            for gender in ("men", "ladies"):
                with (data / f"{gender}_chrono_elevation.csv").open() as f:
                    actual = list(csv.DictReader(f))
                with (data / f"{gender}_chrono.csv").open() as f:
                    expected = list(csv.DictReader(f))[:2]
                self.assertEqual(actual, [{**row, "Elevation": "123.5"} for row in expected])
                self.assertEqual(receipt["histories"][gender]["excluded_target_or_future_rows"], 2)
            prepared = {p.name: p.read_bytes() for p in data.glob("*_chrono_elevation.csv")}
            prepared["history-source.json"] = (data / "history-source.json").read_bytes()
            subprocess.run(command, cwd=ROOT, check=True)
            self.assertEqual(prepared, {name: (data / name).read_bytes() for name in prepared})
            # Execute the resolver from the actual bounded Tour checkout surface,
            # so a missing transitive workflow module cannot hide in this repo.
            sparse = root / "tour-code"
            workflow = (ROOT / ".github/workflows/cross-country-tour-shadow.yml").read_text()
            for line in workflow.splitlines():
                member = line.strip().removeprefix("/")
                if member.startswith("pipelines/") and member.endswith(".py"):
                    target = sparse / member
                    target.parent.mkdir(parents=True, exist_ok=True)
                    shutil.copyfile(ROOT / member, target)
            tour_receipt = root / "tour-source.json"
            subprocess.run([sys.executable, "-B", "-m", "pipelines.cross_country_history",
                            "--data-root", str(data), "--output-root", str(data),
                            "--source-root", str(root), "--source-ref", revision,
                            "--cutoff", "2026-12-28", "--receipt", str(tour_receipt)], cwd=sparse, check=True)
            self.assertEqual(json.loads(tour_receipt.read_text()), receipt)
            site = root / "site"
            kwargs = dict(men_history=data / "men_chrono.csv", ladies_history=data / "ladies_chrono.csv",
                          season=2027, as_of=date(2027, 1, 2), output_root=site, source_ref=revision)
            write_site_data(**kwargs)
            provenance = json.loads((site / "history-source.json").read_text())
            self.assertEqual(provenance["base_snapshot_sha256"], receipt["base_snapshot_sha256"])
            self.assertEqual(provenance["source_ref"], revision)
            self.assertIsNone(provenance["model_cutoff_exclusive"])
            self.assertEqual(len(json.loads((site / "M_chrono_current.json").read_text())), 1)
            first = {p.relative_to(site).as_posix(): p.read_bytes() for p in site.rglob("*.json")}
            write_site_data(**kwargs)
            self.assertEqual(first, {p.relative_to(site).as_posix(): p.read_bytes() for p in site.rglob("*.json")})
            self.assertEqual(source_before, {name: digest(data / name) for name in source_before})
            # Export B fails at the real late nation guard after replacing some
            # products. It must not leave export A's successful provenance.
            invalid = []
            with (data / "men_chrono.csv").open() as handle:
                invalid = list(csv.DictReader(handle))
            invalid[-1]["Nation"] = "ZZZ"
            invalid[-1]["Elo"] = "1512.5"
            write_csv(data / "men_chrono.csv", invalid)
            with self.assertRaisesRegex(RuntimeError, "unsupported nation"):
                write_site_data(**kwargs)
            self.assertFalse((site / "history-source.json").exists())
            self.assertNotEqual(first["M_chrono_current.json"], (site / "M_chrono_current.json").read_bytes())
            self.assertEqual(first["L_chrono_current.json"], (site / "L_chrono_current.json").read_bytes())
            git("checkout", "--", "excel365/men_chrono.csv")
            write_site_data(**kwargs)
            self.assertEqual(first, {p.relative_to(site).as_posix(): p.read_bytes() for p in site.rglob("*.json")})
            prefix = root / "prefix.json"
            prepare_elevation_histories(data, date(2026, 12, 28), prefix)
            verify_elevation_histories(data, prefix, date(2026, 12, 28))
            (data / "men_chrono_elevation.csv").write_text("stale\n")
            with self.assertRaisesRegex(IndividualPublicationError, "prepared runtime history changed"):
                verify_elevation_histories(data, prefix, date(2026, 12, 28))
            # A dirty source must not become a claimed exact-revision input.
            with (data / "men_chrono.csv").open("a") as handle:
                handle.write("\n")
            failed = subprocess.run(command, cwd=ROOT, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            self.assertNotEqual(failed.returncode, 0)
            self.assertIn(b"input differs from pinned source", failed.stderr)
            self.assertFalse((data / "history-source.json").exists())


if __name__ == "__main__":
    unittest.main()
