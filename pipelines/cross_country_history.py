"""Resolve disposable XC features from canonical base histories, never stale copies."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import tempfile
from datetime import date
from pathlib import Path


SCHEMA = "nordicnumbers.xc-history-source-resolution/v1"
GENDERS = ("men", "ladies")


def digest(path: Path) -> str:
    value = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            value.update(chunk)
    return value.hexdigest()


def base_snapshot(men: Path, ladies: Path, *, source_ref: str | None = None) -> dict:
    """Content identity shared by model prefixes and site projections."""
    roles = {gender: {"sha256": digest(path), "bytes": path.stat().st_size}
             for gender, path in zip(GENDERS, (men, ladies))}
    identity = hashlib.sha256(json.dumps(roles, sort_keys=True).encode()).hexdigest()
    return {"schema_id": SCHEMA, "source_ref": source_ref,
            "base_snapshot_sha256": identity, "base_roles": roles}


def write_manifest(path: Path, document: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", encoding="utf-8", dir=path.parent,
                                     delete=False) as handle:
        temporary = Path(handle.name)
        json.dump(document, handle, indent=2, sort_keys=True)
        handle.write("\n")
    temporary.replace(path)


def resolve_histories(data_root: Path, output_root: Path, receipt_path: Path, *,
                      cutoff: date | None = None, source_root: Path | None = None,
                      source_ref: str | None = None) -> dict:
    """Reuse the production join; replace only derivatives, with receipt last.

    Missing canonical bases fail even when old enriched files exist. Optional Git
    binding verifies exact on-disk input bytes against one immutable Ski revision.
    Existing registry/alias handling remains in its normal consumers.
    """
    from pipelines.cross_country_individual_publication import _materialize_elevation_history

    if cutoff is not None and type(cutoff) is not date:
        raise ValueError("cutoff must be a date")
    if (source_root is None) != (source_ref is None):
        raise ValueError("source root and exact revision must be supplied together")
    sources = [data_root / f"{g}_chrono.csv" for g in GENDERS]
    elevations = data_root / "elevation.csv"
    inputs = [*sources, elevations]
    outputs = [output_root / f"{g}_chrono_elevation.csv" for g in GENDERS]
    input_paths = {p.resolve() for p in inputs}
    if any(p.resolve() in input_paths for p in [*outputs, receipt_path]):
        raise ValueError("history outputs must not overwrite canonical inputs")
    if receipt_path.resolve() in {p.resolve() for p in outputs}:
        raise ValueError("receipt and derivative paths must differ")
    # A failed pin check must not leave an old ready receipt for a new attempt.
    receipt_path.unlink(missing_ok=True)
    pinned = None
    if source_root is not None:
        from pipelines.cross_country_site_data import verify_refresh_inputs
        pinned = verify_refresh_inputs(source_root, source_ref, inputs)
    before = base_snapshot(*sources, source_ref=source_ref)
    elevation_hash = digest(elevations)
    # A previous ready receipt must not certify a partially failed new attempt.
    output_root.mkdir(parents=True, exist_ok=True)
    histories = {}
    with tempfile.TemporaryDirectory(prefix=".xc-history-", dir=output_root) as stage:
        for gender, history, target in zip(GENDERS, sources, outputs):
            staged = Path(stage) / target.name
            stats = _materialize_elevation_history(history, elevations, staged, cutoff=cutoff)
            histories[gender] = {"primary_sha256": before["base_roles"][gender]["sha256"],
                                 "runtime_sha256": digest(staged), **stats}
        if base_snapshot(*sources, source_ref=source_ref) != before or digest(elevations) != elevation_hash:
            raise ValueError("canonical source changed during enrichment")
        if pinned is not None and verify_refresh_inputs(source_root, source_ref, inputs) != pinned:
            raise ValueError("pinned source changed during enrichment")
        for target in outputs:
            os.replace(Path(stage) / target.name, target)
    document = {**before, "cutoff_exclusive": cutoff.isoformat() if cutoff else None,
                "elevation_sha256": elevation_hash, "histories": histories,
                "resolution": "canonical_base_plus_existing_elevation_lookup",
                "identity_adoption": False}
    write_manifest(receipt_path, document)
    return document


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-root", required=True, type=Path)
    parser.add_argument("--output-root", required=True, type=Path)
    parser.add_argument("--receipt", required=True, type=Path)
    parser.add_argument("--cutoff", type=date.fromisoformat)
    parser.add_argument("--source-root", required=True, type=Path)
    parser.add_argument("--source-ref", required=True)
    args = parser.parse_args()
    resolve_histories(args.data_root, args.output_root, args.receipt,
                      cutoff=args.cutoff, source_root=args.source_root, source_ref=args.source_ref)


if __name__ == "__main__":
    main()
