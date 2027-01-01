"""Fictional qualification forecast -> final-day release/build/render/repeat."""
import csv
import hashlib
from html.parser import HTMLParser
import importlib.util
import json
import re
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from datetime import date

from pipelines import race_picks_aggregation as a

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("final_release_supervisor", ROOT / ".github/scripts/release_supervisor.py")
supervisor = importlib.util.module_from_spec(spec)
spec.loader.exec_module(supervisor)
DAY = date(2027, 1, 1)


class Tables(HTMLParser):
    def __init__(self):
        super().__init__(); self.tables = []; self.table = None; self.row = None; self.cell = None
    def handle_starttag(self, tag, attrs):
        if tag == "table":
            self.table = {"headers": [], "rows": []}; self.tables.append(self.table)
        if self.table is not None and tag == "tr": self.row = []
        if self.table is not None and tag in {"th", "td"}: self.cell = []
    def handle_data(self, text):
        if self.cell is not None: self.cell.append(text)
    def handle_endtag(self, tag):
        if tag in {"th", "td"} and self.cell is not None:
            value = " ".join("".join(self.cell).split())
            self.row.append(value); self.cell = None
        if tag == "tr" and self.table is not None:
            if not self.table["headers"]: self.table["headers"] = self.row
            else: self.table["rows"].append(self.row)
            self.row = None
        if tag == "table": self.table = None


def assert_tables(test, html, documents):
    parsed = Tables(); parsed.feed(html)
    test.assertEqual(len(parsed.tables), len(documents))
    for table, document in zip(parsed.tables, documents):
        keep = [i for i, h in enumerate(document["headers"]) if h.lower() not in {"id", "sex"}]
        test.assertEqual(table["headers"], [document["headers"][i] for i in keep])
        test.assertEqual(len(table["rows"]), len(document["rows"]))
        for shown, original in zip(table["rows"], document["rows"]):
            test.assertEqual(len(shown), len(keep))
            for cell, i in zip(shown, keep):
                value = original[i]
                if i != 0 and re.fullmatch(r"-?\d*\.?\d+", str(value)):
                    test.assertAlmostEqual(float(cell), float(value), delta=0.00501)
                else: test.assertEqual(cell, str(value))


def fixture(root):
    ski = root / "ski"
    fields = ["Date", "Final_Date", "Startlist", "Sex", "City", "Country", "HillSize", "RaceType", "Championship", "Race", "Distance"]
    for sport, relative in a.SPORT_SCHEDULES:
        path = ski / relative; path.parent.mkdir(parents=True, exist_ok=True)
        row = dict.fromkeys(fields, "")
        row.update(Date="01/02/2027", Final_Date="01/02/2027", City="Fictional", Distance="Sprint")
        rows = [row]
        if sport == "cross-country": row.update(Date="01/01/2027")
        if sport == "skijump":
            row.update(Date="12/31/2026", Final_Date="01/01/2027", Startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=JP&raceid=999111", Sex="M", Country="NOR", HillSize="100", RaceType="Normal", Championship="0", Race="1")
            rows.append({**row, "Final_Date": "12/31/2026", "Sex": "L", "Startlist": row["Startlist"].replace("999111", "999112")})
        with path.open("w", newline="") as handle:
            writer = csv.DictWriter(handle, fields); writer.writeheader(); writer.writerows(rows)
    data = {"headers": ["Skier", "ID", "Nation", "Sex", "Win", "Podium"],
            "rows": [["Fictional One", 101, "NOR", "M", 60, 90], ["Fictional Two", 102, "SWE", "M", 40, 80]]}
    reference = "skijump/drafts/race-picks/20261231/fis-999111-men_position_probabilities"
    table = root / f"data/{reference}.json"; table.parent.mkdir(parents=True); table.write_text(json.dumps(data))
    prefix = root / "race-picks/fragments/20261231/ski-jumping-events/999111"
    prefix.parent.mkdir(parents=True)
    prefix.with_suffix(".md").write_text(f'### Fictional final — FIS 999111\n\n{{{{< skijump/datatable "{reference}" >}}}}\n')
    identity = dict(category="men", sex="M", race_type="Normal", city="Fictional", country="NOR", hill_size="100", race=1, startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=JP&raceid=999111", race_id="999111", logical_date="2026-12-31", final_date="2027-01-01")
    metadata = dict(schema_version="nordicnumbers.skijump-events/v1", identity=identity, entry_basis="official", source_run_id="fictional-only", model_sha256="a"*64, source_commits={"blog_commit":"b"*40, "ski_commit":"c"*40}, files={str(p.relative_to(root)):hashlib.sha256(p.read_bytes()).hexdigest() for p in (table, prefix.with_suffix(".md"))})
    prefix.with_suffix(".json").write_text(json.dumps(metadata))
    xc = a.fragment_path(root, DAY, "cross-country-individual"); xc.parent.mkdir(parents=True, exist_ok=True)
    xc.write_text('---\ntitle: Fictional XC\n---\n\n## Cross-Country\n\n{{< cross-country/datatable "cross-country/fictional" >}}\n')
    xctable = root / "data/cross-country/fictional.json"; xctable.parent.mkdir(parents=True); xctable.write_text(json.dumps(data))
    shutil.copy2(ROOT / "config.toml", root / "config.toml")
    for directory in ("layouts", "themes"): (root / directory).symlink_to(ROOT / directory, target_is_directory=True)
    return ski, prefix.with_suffix(".json"), table, xc, data


def build(root, ski, report):
    return subprocess.run([sys.executable, "-B", "-m", "pipelines.race_picks_aggregation", "build", "--repository-root", str(root), "--ski-root", str(ski), "--logical-date", DAY.isoformat(), "--report", str(report)], cwd=ROOT, capture_output=True, text=True)


class RetainedFinalCoverage(unittest.TestCase):
    def test_two_finals_pending_to_available_owned_progression_and_collision(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); ski, metadata, table, xc, data = fixture(root)
            schedule = ski / dict(a.SPORT_SCHEDULES)["skijump"]
            with schedule.open(newline="") as handle:
                reader = csv.DictReader(handle); fields = reader.fieldnames; rows = list(reader)
            rows[1]["Final_Date"] = "01/01/2027"
            with schedule.open("w", newline="") as handle:
                writer = csv.DictWriter(handle, fields); writer.writeheader(); writer.writerows(rows)
            peers = {p: p.read_bytes() for p in (table, xc, metadata)}
            report = root / "report.json"
            first = build(root, ski, report); self.assertEqual(first.returncode, 0, first.stderr)
            partial = json.loads(report.read_text()); self.assertEqual(partial["coverage_status"], "partial")
            self.assertEqual([e["race_id"] for e in partial["pending_retained_finals"]], ["999112"])
            post = root / "content/post/race-picks/20270101.md"
            self.assertIn("1 of 2 retained final forecasts available", post.read_text())
            self.assertIn("Pending FIS events: 999112", post.read_text())
            self.assertIn("cross-country/fictional", post.read_text())
            partial_bytes = post.read_bytes()
            self.assertEqual(build(root, ski, report).returncode, 0)
            self.assertEqual(post.read_bytes(), partial_bytes)
            # A second independently hash-bound forecast arrives. No overwrite
            # exception or regenerated numeric forecast is needed to admit it.
            second = json.loads(metadata.read_text())
            second["identity"].update(category="ladies", sex="L", race_id="999112",
                                      startlist=second["identity"]["startlist"].replace("999111", "999112"))
            second_files = {}
            for relative in second["files"]:
                old = root / relative
                new_relative = relative.replace("999111", "999112").replace("men_position", "ladies_position")
                new = root / new_relative
                new.write_text(old.read_text().replace("999111", "999112").replace("men_position", "ladies_position"))
                second_files[new_relative] = hashlib.sha256(new.read_bytes()).hexdigest()
            second["files"] = second_files
            metadata.with_name("999112.json").write_text(json.dumps(second))
            completed = build(root, ski, report); self.assertEqual(completed.returncode, 0, completed.stderr)
            result = json.loads(report.read_text()); self.assertEqual(result["coverage_status"], "complete")
            self.assertEqual(result["pending_retained_finals"], [])
            self.assertEqual([e["race_id"] for e in result["retained_finals"]], ["999111", "999112"])
            self.assertNotIn("Pending FIS events", post.read_text())
            self.assertEqual(post.read_text().count("qualification/prediction date: 2026-12-31"), 2)
            rendered = a.render_combined_post(root, DAY, root / "public")
            assert_tables(self, Path(rendered["page"]).read_text(), [data, data, data])
            complete_bytes = post.read_bytes()
            receipt = root / "race-picks/fragments/20270101/ski-jumping-retained.json"
            receipt_bytes = receipt.read_bytes()
            self.assertEqual(build(root, ski, report).returncode, 0)
            self.assertEqual(post.read_bytes(), complete_bytes); self.assertEqual(receipt.read_bytes(), receipt_bytes)
            for path, body in peers.items(): self.assertEqual(path.read_bytes(), body)
            fragment = a.fragment_path(root, DAY, "ski-jumping")
            fragment.write_text(fragment.read_text() + "\nUnrelated editorial addition.\n")
            collision = build(root, ski, report); self.assertNotEqual(collision.returncode, 0)
            self.assertIn("overwrite another SJ fragment", collision.stderr)
            self.assertEqual(post.read_bytes(), complete_bytes)

    def test_actual_cli_release_render_repeat_and_tamper_preserves_peers(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); ski, metadata, table, xc, data = fixture(root)
            before = {p:p.read_bytes() for p in (table, xc, metadata)}
            self.assertEqual(a.scheduled_sports(ski, DAY), ["cross-country", "skijump"])
            self.assertEqual(supervisor.required_fragments(ski, DAY), {"cross-country":["cross-country-individual"], "skijump":["ski-jumping"]})
            report = root / "report.json"
            first = build(root, ski, report); self.assertEqual(first.returncode, 0, first.stderr)
            result = json.loads(report.read_text()); self.assertEqual(result["missing_sports"], [])
            self.assertEqual([e["race_id"] for e in result["retained_finals"]], ["999111"])
            post = root / "content/post/race-picks/20270101.md"; saved = post.read_bytes()
            self.assertIn(b"qualification/prediction date: 2026-12-31", saved)
            self.assertNotIn(b"999112", saved)
            rendered = a.render_combined_post(root, DAY, root / "public")
            html = Path(rendered["page"]).read_text(); assert_tables(self, html, [data, data])
            self.assertTrue(supervisor.public_ready(html, DAY, ["cross-country", "skijump"]))
            self.assertEqual(build(root, ski, report).returncode, 0)
            self.assertEqual(json.loads(report.read_text())["status"], "unchanged")
            self.assertEqual(post.read_bytes(), saved)
            for path, body in before.items(): self.assertEqual(path.read_bytes(), body)
            table.write_text(table.read_text() + " ")
            bad = build(root, ski, report); self.assertNotEqual(bad.returncode, 0)
            self.assertIn("hash proof", bad.stderr); self.assertEqual(post.read_bytes(), saved)
            self.assertEqual(xc.read_bytes(), before[xc])

    def test_calendar_identity_mismatch_cannot_transfer_forecast(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); ski, metadata, *_ = fixture(root)
            document = json.loads(metadata.read_text()); document["identity"]["final_date"] = "2027-01-02"
            metadata.write_text(json.dumps(document))
            with self.assertRaisesRegex(a.RacePicksAggregationError, "identity/provenance"):
                a.prepare_retained_finals(root, ski, DAY)
            self.assertFalse(a.fragment_path(root, DAY, "ski-jumping").exists())

    def test_missing_retained_forecast_keeps_usable_xc_and_pending_sj(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory); ski, metadata, *_ = fixture(root); metadata.unlink()
            report = root / "report.json"
            result = build(root, ski, report); self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(json.loads(report.read_text())["missing_sports"], ["skijump"])


if __name__ == "__main__": unittest.main()
