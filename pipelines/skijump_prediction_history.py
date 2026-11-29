"""Build isolated forecast histories from accepted ski-jumping or NC results."""

from __future__ import annotations

import csv
from datetime import date
from pathlib import Path


def prepare_histories(
    ski_root: Path, output_root: Path, logical_date: date, *, sport: str = "skijump"
) -> None:
    if sport not in {"skijump", "nordic-combined"}:
        raise ValueError(f"unsupported forecast history sport: {sport}")
    source = ski_root / f"elo/python/{sport}/polars"
    with (source / "excel365/elevation.csv").open(
        newline="", encoding="utf-8-sig"
    ) as handle:
        elevations = {
            r["City"].strip().casefold(): r["Elevation"] for r in csv.DictReader(handle)
        }
    output_root.mkdir(parents=True, exist_ok=True)
    for label in ("men", "ladies"):
        with (source / f"relay/excel365/{label}_chrono.csv").open(
            newline="", encoding="utf-8-sig"
        ) as handle:
            reader = csv.DictReader(handle)
            if not reader.fieldnames:
                raise ValueError("accepted history has no header")
            fields = list(reader.fieldnames)
            if "Elevation" not in fields:
                fields.append("Elevation")
            rows = []
            for row in reader:
                if date.fromisoformat(row["Date"][:10]) >= logical_date:
                    continue
                row["Elevation"] = elevations.get(row["City"].strip().casefold(), "0")
                rows.append(row)
        if not rows:
            raise ValueError(f"no accepted {label} history before {logical_date}")
        with (output_root / f"{label}_chrono_elevation.csv").open(
            "w", newline="", encoding="utf-8"
        ) as handle:
            writer = csv.DictWriter(handle, fields)
            writer.writeheader()
            writer.writerows(rows)
