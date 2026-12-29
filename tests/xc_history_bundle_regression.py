"""Explicit cross-repository regression using an operator-bound Ski CODE checkout.

No datasets are consumed: creates a fully fictional snapshot and mocks only HTTP.
Run with --ski-source <checkout>/elo/python/ski/polars --report <new JSON>.
"""
from __future__ import annotations

import argparse
import csv
from datetime import date
import hashlib
import json
from pathlib import Path
import re
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ski-source", type=Path, required=True)
    parser.add_argument("--report", type=Path, required=True)
    args = parser.parse_args()
    sys.path.insert(0, str(args.ski_source.resolve()))
    from cross_country_weekend_inputs import build_weekend_inputs
    from pipelines.cross_country_history import resolve_histories

    def write(path, fields, rows):
        path.parent.mkdir(parents=True, exist_ok=True)
        with path.open("w", newline="") as handle:
            writer = csv.DictWriter(handle, fields)
            writer.writeheader()
            writer.writerows(rows)

    with tempfile.TemporaryDirectory(prefix="xc-comparison-prefix-") as directory:
        root = Path(directory)
        data = root / "data"
        fields = ["Date", "City", "Season", "Race", "ID", "Skier", "Nation", "Elo"]
        for gender, ident in (("men", "1"), ("ladies", "2")):
            write(data / f"{gender}_chrono.csv", fields, [
                dict(zip(fields, ["2026-11-27", "Fictional", "2027", "1", ident, "Prior Racer", "NOR", "1400"])),
                dict(zip(fields, ["2028-01-01", "Fictional", "2028", "2", "99"+ident, "Future Racer", "NOR", "1600"])),
            ])
        write(data / "elevation.csv", ["City", "Elevation"], [{"City": "Fictional", "Elevation": "123"}])
        cutoff = date(2026, 12, 28)
        resolved = resolve_histories(data, data, root / "history-source.json", cutoff=cutoff)
        workflow = (ROOT / ".github/workflows/cross-country-prediction-elo-shadow.yml").read_text()
        block = workflow.split("name: Build official weekend comparison bundle", 1)[1].split("\n      - name:", 1)[0]
        roles = dict(re.findall(r"--(men|ladies)-chrono\s+excel365/(\S+)", block))
        expected = {g: f"{g}_chrono_elevation.csv" for g in ("men", "ladies")}
        if roles != expected:
            raise AssertionError("comparison bundle bypasses declared cutoff histories")
        race = dict(Date="12/28/2026", Race_Date="12/29/2026", Startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=999999",
                    Sex="M", City="Fictional", Country="Norway", Distance="10", Technique="C", MS="0", Period="1", Pursuit="0", Stage="0", Final_Climb="0", Elevation="123", Race="1", Championship="0")
        schedule = data / "weekends.csv"
        write(schedule, list(race), [race])
        aliases = data / "fis_identity_aliases.csv"
        write(aliases, ["sex", "fis_competitor_id", "fis_code", "fis_name", "canonical_id", "canonical_name"], [])
        html = b'<a class="table-row" href="?competitorid=999999"><span class="athlete-name">Future Racer</span><span class="country__name-short">NOR</span><span class="justify-right gray pr-1">999998</span></a>'
        bundle = root / "bundle"
        report = build_weekend_inputs(schedule=schedule, men_chrono=data / roles["men"],
                                      ladies_chrono=data / roles["ladies"], aliases_path=aliases,
                                      group_date=cutoff, output_dir=bundle,
                                      fetcher=lambda url: html, prediction_shadow=True)
        for gender, name in roles.items():
            if report["input_sha256"][name] != resolved["histories"][gender]["runtime_sha256"]:
                raise AssertionError("actual bundle did not consume the resolved bytes")
        rows = []
        for path in bundle.glob("*startlist.csv"):
            with path.open() as handle:
                rows.extend(csv.DictReader(handle))
        if not rows or any(row["canonical_athlete_id"] != "fis:999999" or row["identity_match_method"] != "prediction_only_fis_identity" for row in rows):
            raise AssertionError("post-cutoff actor was resolved as accepted historical identity")
        evidence = {"status": "passed", "scope": "fictional workflow->actual Ski bundle; HTTP mock only",
                    "cutoff_exclusive": str(cutoff), "selected_roles": roles,
                    "official_newcomer": rows, "report": report,
                    "ski_module_sha256": hashlib.sha256((args.ski_source / "cross_country_weekend_inputs.py").read_bytes()).hexdigest()}
        args.report.parent.mkdir(parents=True, exist_ok=True)
        with args.report.open("x") as handle:
            json.dump(evidence, handle, indent=2)


if __name__ == "__main__":
    main()
