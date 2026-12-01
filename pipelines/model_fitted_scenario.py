"""Import the reviewed post-hoc fitted snapshot; never fit, sample or infer identities."""

import argparse
import hashlib
import json
import math
from datetime import date
from pathlib import Path
from statistics import median

from jsonschema import Draft202012Validator

ROOT = Path(__file__).resolve().parents[1]
BASE_KEYS = ("history", "gam_fill", "gam_variance", "fallback")
# Exact four-file export personally reviewed by E-MODELZONE-DATA-01.
# Future snapshots require a new explicit provenance/interface review.
APPROVED_ALLOWLIST_SHA256 = (
    "2cd6e52290859c3e53aaed07a4b8fb9deafec1694be717032f0b1e721ee79657"
)
APPROVED_COPIES = {
    "static/models/fitted-explorer.json": "d695d06799fa2ce3ba0f1e6080e8666b22260bf5beb3ffdb8cfee3c75bd13958",
    "static/models/schema/fitted-scenarios.schema.json": "2fe43cb8b370b38f2dd4a656e4c9bc2639fc5a096b45642765a9cd4b7f4eec61",
    "research/model-zone-fitted-20261201/source-parity-cases.json": "1739a9f9fcdef379e2d59b83a7ed72fcd7320e11c19d84380a79ebcf02f3e721",
    "research/model-zone-fitted-20261201/source-validation-receipt.json": "dec9df2a6e744e1df29523cca8b382e95805ab8488c6a995b9e3183d22c91dc3",
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def finite(value):
    return (
        isinstance(value, (int, float))
        and not isinstance(value, bool)
        and math.isfinite(value)
    )


def close(a, b):
    return finite(a) and finite(b) and math.isclose(a, b, abs_tol=1e-8, rel_tol=1e-10)


def load(path):
    def invalid(value):
        raise ValueError(f"Nonfinite JSON constant: {value}")

    return json.loads(path.read_bytes(), parse_constant=invalid)


def validate_base(athlete):
    """Independently reconcile the allowlisted retained samples and base addends."""
    parts = athlete["base_components"]
    require(set(parts) == set(BASE_KEYS), "All four retained base terms are required")
    require(
        all(finite(parts[key]) for key in BASE_KEYS), "Unknown base term cannot be zero"
    )
    require(
        close(sum(parts.values()), athlete["base"]),
        "Base contributions do not reconcile",
    )
    samples = athlete["fixed_samples"]
    require(all(s["kind"] in BASE_KEYS[:3] for s in samples), "Unknown sample kind")
    require(
        all(
            finite(s[k])
            for s in samples
            for k in ("points", "weight", "normalized_weight", "contribution")
        ),
        "Unknown sample evidence",
    )
    require(
        all(0 <= s["points"] <= 100 and s["weight"] > 0 for s in samples),
        "Invalid weighted sample",
    )
    if samples:
        total = sum(s["weight"] for s in samples)
        require(
            close(sum(s["normalized_weight"] for s in samples), 1),
            "Sample shares do not sum to one",
        )
        for sample in samples:
            require(
                close(sample["normalized_weight"], sample["weight"] / total),
                "Wrong retained denominator",
            )
            require(
                close(
                    sample["contribution"],
                    sample["points"] * sample["normalized_weight"],
                ),
                "Sample contribution mismatch",
            )
        for kind in BASE_KEYS[:3]:
            require(
                close(
                    parts[kind],
                    sum(s["contribution"] for s in samples if s["kind"] == kind),
                ),
                "Per-kind contribution mismatch",
            )
    # An empty retained sample list can only be an explicitly recorded fallback.
    else:
        require(
            all(parts[k] == 0 for k in BASE_KEYS[:3]),
            "Empty samples cannot supply history or model contributions",
        )


def validate(payload):
    require(
        payload["schema_version"] == "nordicnumbers.model-zone-fitted-scenario/v1",
        "Wrong fitted schema",
    )
    scenarios = payload["scenarios"]
    require(
        len(scenarios) == 1, "This reviewed import is one explicitly bound snapshot"
    )
    legacy = load(ROOT / "static/models/explorer.json")["scenarios"][0]
    reference = {
        str(a["reference_id"]): (a["id"], a["canonical_id"]) for a in legacy["athletes"]
    }
    for scenario in scenarios:
        require(
            scenario["kind"] == "retained_fit_posthoc_what_if"
            and scenario["fitted"] is True,
            "Do not relabel the original producer run",
        )
        require(
            scenario["sport_id"] == "cross-country"
            and scenario["variant_id"] == "xc-individual:distance-f-ms"
            and scenario["race_type"] == "Distance_F_Ms",
            "Wrong model route",
        )
        require(
            scenario["as_of"] == "2026-11-30"
            and scenario["source_max_event_date"] == "2026-11-29"
            and scenario["event_date"] == "2026-12-13",
            "Do not relabel dated inputs as current",
        )
        event, binding = scenario["event"], scenario["source_binding"]
        require(
            event["event_id"] == binding["event_id"] == "fis:CC:52101:final"
            and event["source_event_id"] == "52101"
            and event["source_namespace"] == "FIS:CC",
            "Exact event binding mismatch",
        )
        require(
            event["official_roster_status"] == "not_official_entry_list",
            "Reference roster is not official Davos entries",
        )
        require(
            binding["status"] == "posthoc_reconstruction_of_failed_capture"
            and binding["original_hosted_run_status"] == "failed"
            and binding["original_export_status"] == "failed_unverified_capture",
            "Original failed capture must remain failed",
        )
        require(
            binding["capture_run_id"] == "46666564506"
            and binding["capture_attempt"] == 1
            and binding["fit_id"] == "men_Distance_F_Ms",
            "Wrong retained run/attempt/fit",
        )
        require(
            binding["capture_code_revision"]
            == binding["workflow_sha"]
            == "57d7677f38705640963be2b77dcd530899d0c6d6"
            and binding["ski_revision"] == "5034096435eccc877fa557f403356a63a33584ab",
            "Retained code/input revision mismatch",
        )
        require(
            binding["finalizer_revision"] == "d876184f7538c8571ba248c75ba92ebd0c66495c"
            and binding["finalizer_schema_version"] == "1.1.1",
            "Wrong reviewed finalizer",
        )
        expected_digests = {
            "model_version": "xc-individual:57d7677f38705640963be2b77dcd530899d0c6d6:code-sha256:126f28dd88cad2a8b2400f5129663f9f059e3e6060f0a7304aa6147a80869efb",
            "model_artifact_sha256": "a961a0c95363490fb225728b85a08e03c4a8c99f6c0aa7e6009a13eaad1b7a53",
            "retained_event_sha256": "b5de4157d6e6315a11e894f9043deabaaa1284fa5ad66872a5c3f174a93ef327",
            "forecast_snapshot_id": "e057d57832f6b0e0334f6333b3118d22f0f6af248559687c3a7dfe210157b0d0",
            "roster_sha256": "dce4342432c9132d4d26a98af14fc84da56742b4efcefd926c0fcf6213350be6",
        }
        require(
            all(binding[k] == v for k, v in expected_digests.items()),
            "Retained model/event/snapshot/roster digest mismatch",
        )
        require(
            binding["model_id"] == "xc-individual"
            and binding["model_version"].startswith(
                "xc-individual:" + binding["capture_code_revision"] + ":code-sha256:"
            ),
            "Inconsistent model attribution",
        )
        require(
            binding["independent_retention"] is None
            and binding["accuracy_metrics"] is None
            and binding["evaluation_id"] is None,
            "No independent retention or current accuracy is supplied",
        )
        require(
            all(
                binding[k] == 0
                for k in ("new_fits", "new_predictions", "new_random_draws")
            ),
            "A pure retained-sample view cannot claim new fitting or draws",
        )
        require(
            scenario["controls"]["what_if_probabilities_available"] is False,
            "No recomputed scenario probabilities",
        )
        athletes, coverage, params = (
            scenario["athletes"],
            scenario["coverage"],
            scenario["parameters"],
        )
        actual = {
            str(a["reference_id"]): (a["id"], a["canonical_id"]) for a in athletes
        }
        require(
            len(athletes) == len(actual) == 84
            and actual == reference
            and len({a["id"] for a in athletes}) == 84,
            "Reference membership/identity changed; never join by name or sport/date",
        )
        supported = [a for a in athletes if a["supported"]]
        require(
            len(supported) == coverage["supported_fitted"] == 83
            and coverage["unsupported"] == 1
            and coverage["dropped_athletes"] == 0
            and coverage["reference_field_count"]
            == coverage["retained_athletes"]
            == 84,
            "Coverage mismatch",
        )
        require(
            coverage["canonical_identity_unresolved"] == 1
            and coverage["scenario_cells"] == 830,
            "Unresolved/cell ledger mismatch",
        )
        require(
            params == legacy["parameters"],
            "Parameter values differ from this reviewed event contract",
        )
        require(scenario["target"] == legacy["target"], "Baseline conditions changed")
        target_keys = {(p, b) for p in range(1, 6) for b in ("low", "high")}
        complete = 0
        for athlete in athletes:
            if not athlete["supported"]:
                require(
                    athlete["id"] == "reference:340"
                    and athlete["canonical_id"] is None,
                    "Unresolved identity cannot be guessed",
                )
                require(
                    all(
                        athlete[k] is None
                        for k in (
                            "base",
                            "base_components",
                            "raw_sd",
                            "simulation_sd",
                            "sample_summary",
                            "source_parity",
                        )
                    )
                    and not athlete["targets"]
                    and not athlete["history"]
                    and not athlete["fixed_samples"],
                    "Unresolved row must remain withheld",
                )
                continue
            require(
                athlete["canonical_id"] is not None
                and athlete["component_status"] == "observed"
                and athlete["unit"] == "placing_points",
                "Score requires identified observed components",
            )
            validate_base(athlete)
            hist, samples, ac = (
                athlete["history"],
                athlete["fixed_samples"],
                athlete["coverage"],
            )
            require(
                len(hist) == ac["history_used"] <= params["n_history_required"],
                "History count mismatch",
            )
            require(
                len(samples) == params["n_history_required"]
                and ac["fill_count"] == params["n_history_required"] - len(hist)
                and ac["variance_count"] == 0,
                "Missing actual retained fills",
            )
            complete += int(len(hist) == params["n_history_required"])
            total = sum(s["weight"] for s in samples)
            require(
                close(total, athlete["weight_denominator"]),
                "Retained denominator mismatch",
            )
            for kind in BASE_KEYS:
                summary = athlete["sample_summary"][kind]
                subset = [s for s in samples if s["kind"] == kind]
                require(
                    summary["count"] == len(subset)
                    and close(
                        summary["contribution"], athlete["base_components"][kind]
                    ),
                    "Per-kind summary mismatch",
                )
                require(
                    close(summary["weight"], sum(s["weight"] for s in subset))
                    and close(
                        summary["normalized_weight"],
                        sum(s["normalized_weight"] for s in subset),
                    ),
                    "Per-kind sample weights mismatch",
                )
            expected_fill_weight = (
                median(h["weight"] for h in hist)
                if hist
                else math.exp(-params["decay_lambda"] * 365)
            ) * params["gam_fill_weight_factor"]
            require(
                all(
                    close(sample["weight"], expected_fill_weight)
                    for sample in samples
                    if sample["kind"] == "gam_fill"
                ),
                "Retained fill weight differs from invoked source formula",
            )
            hw = sum(h["weight"] for h in hist)
            for index, h in enumerate(hist, 1):
                age = (
                    date.fromisoformat(scenario["event_date"])
                    - date.fromisoformat(h["date"])
                ).days
                require(
                    h["date"] <= scenario["source_max_event_date"] and age > 0,
                    "Future history input",
                )
                require(
                    close(h["weight"], math.exp(-params["decay_lambda"] * age))
                    and close(h["observed_normalized_weight"], h["weight"] / hw),
                    "History recency/observed share mismatch",
                )
                sample = next(
                    s
                    for s in samples
                    if s["kind"] == "history" and s["history_row_index"] == index
                )
                require(
                    all(
                        close(h[k], sample[k])
                        for k in (
                            "points",
                            "weight",
                            "normalized_weight",
                            "contribution",
                        )
                    ),
                    "History/sample binding mismatch",
                )
            raw = max(
                5,
                math.sqrt(
                    sum(
                        s["weight"] * (s["points"] - athlete["base"]) ** 2
                        for s in samples
                    )
                    / total
                ),
            )
            require(close(raw, athlete["raw_sd"]), "Weighted SD mismatch")
            expected_sd = max(
                params["sd_min"], min(params["sd_max"], raw * params["sd_scale_factor"])
            )
            require(
                close(expected_sd, athlete["simulation_sd"]), "Simulation SD mismatch"
            )
            cells = athlete["targets"]
            require(
                len(cells) == 10
                and {(c["period"], c["altitude_band"]) for c in cells} == target_keys,
                "Incomplete/duplicate scenario cells",
            )
            for cell in cells:
                for field in ("period", "altitude"):
                    gate = cell[field + "_test"]
                    same = [
                        h
                        for h in hist
                        if (
                            h["period"] == cell["period"]
                            if field == "period"
                            else h["altitude_band"] == cell["altitude_band"]
                        )
                    ]
                    require(
                        gate["same_count"] == len(same)
                        and gate["other_count"] == len(hist) - len(same),
                        "Condition groups do not match observed history",
                    )
                    eligible = (
                        len(hist) >= 6 and len(same) >= 3 and len(hist) - len(same) >= 3
                    )
                    pvalue = gate["p_value"]
                    require(
                        gate["eligible"] == eligible
                        and (pvalue is None or finite(pvalue) and 0 <= pvalue <= 1),
                        "Invalid Welch test gate",
                    )
                    applied = eligible and pvalue is not None and pvalue < 0.05
                    require(
                        gate["applied"] == applied,
                        "Adjustment bypasses source test gate",
                    )
                    delta = 0
                    if applied:
                        hist_mean = sum(h["weight"] * h["points"] for h in hist) / hw
                        subgroup = sum(h["weight"] * h["points"] for h in same) / sum(
                            h["weight"] for h in same
                        )
                        delta = subgroup - hist_mean
                    require(
                        close(cell[field + "_delta"], delta)
                        and close(gate["gated_delta"], delta),
                        "Condition addition mismatch",
                    )
                before = athlete["base"] + cell["period_delta"] + cell["altitude_delta"]
                mean = max(0, min(100, before))
                require(
                    close(mean, cell["mean"])
                    and close(mean - before, cell["mean_clamp"]),
                    "Mean/clamp mismatch",
                )
                require(
                    close(cell["raw_sd"], raw)
                    and close(cell["simulation_sd"], expected_sd)
                    and close(cell["base"], athlete["base"]),
                    "Controls changed fixed inputs/SD",
                )
            for name, target in (
                ("baseline", scenario["target"]),
                ("changed", scenario["changed_target"]),
            ):
                actual = next(
                    c
                    for c in cells
                    if c["period"] == target["period"]
                    and c["altitude_band"] == target["altitude_band"]
                )
                parity = athlete["source_parity"][name]
                require(
                    all(
                        close(actual[k], parity[k])
                        for k in (
                            "base",
                            "period_delta",
                            "altitude_delta",
                            "raw_sd",
                            "simulation_sd",
                            "mean",
                            "mean_clamp",
                        )
                    ),
                    "Production-called parity mismatch",
                )
        require(
            complete == coverage["supported_complete_history"] == 8,
            "Complete history and fitted coverage must stay distinct",
        )
        for period, band in target_keys:
            cells = [
                next(
                    c
                    for c in a["targets"]
                    if c["period"] == period and c["altitude_band"] == band
                )
                for a in supported
            ]
            for cell in cells:
                require(
                    cell["mean_rank_supported_subset"]
                    == 1 + sum(c["mean"] > cell["mean"] for c in cells),
                    "Rank includes unsupported athletes or wrong tie policy",
                )
    return {
        "scenarios": 1,
        "reference_athletes": 84,
        "supported_fitted": 83,
        "unresolved_withheld": 1,
        "scenario_cells": 830,
        "new_fits": 0,
        "new_draws": 0,
        "scenario_probabilities": False,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=("check", "import"))
    parser.add_argument(
        "--source", type=Path, default=ROOT / "static/models/fitted-explorer.json"
    )
    parser.add_argument(
        "--schema",
        type=Path,
        default=ROOT / "static/models/schema/fitted-scenarios.schema.json",
    )
    parser.add_argument("--expected-sha256")
    args = parser.parse_args()
    source_bytes, schema_bytes = args.source.read_bytes(), args.schema.read_bytes()
    for path, expected in APPROVED_COPIES.items():
        data = (
            source_bytes
            if path == "static/models/fitted-explorer.json"
            else schema_bytes
            if path == "static/models/schema/fitted-scenarios.schema.json"
            else (ROOT / path).read_bytes()
        )
        require(
            hashlib.sha256(data).hexdigest() == expected,
            "Exact reviewed four-file hash mismatch: " + path,
        )
    schema = load(args.schema)
    Draft202012Validator.check_schema(schema)
    payload = load(args.source)
    Draft202012Validator(schema).validate(payload)
    # Cohort, target and attribution checks are defined against B's closed contract.
    report = validate(payload)
    digest = hashlib.sha256(args.source.read_bytes()).hexdigest()
    if (
        args.command == "check"
        and args.source.resolve() == ROOT / "static/models/fitted-explorer.json"
    ):
        manifest = load(ROOT / "data/models/fitted-manifest.json")
        require(manifest["sha256"] == digest, "Stored fitted snapshot digest mismatch")
        require(
            manifest["approved_allowlist_sha256"] == APPROVED_ALLOWLIST_SHA256
            and manifest["public_files"] == APPROVED_COPIES,
            "Build manifest differs from approved four-file export",
        )
        require(
            manifest["schema_sha256"]
            == hashlib.sha256(args.schema.read_bytes()).hexdigest(),
            "Stored fitted schema digest mismatch",
        )
    if args.command == "import":
        require(
            args.expected_sha256 == digest,
            "An explicitly reviewed source digest is required",
        )
        (ROOT / "static/models/fitted-explorer.json").write_bytes(
            args.source.read_bytes()
        )
        (ROOT / "static/models/schema/fitted-scenarios.schema.json").write_bytes(
            args.schema.read_bytes()
        )
        (ROOT / "data/models/fitted-manifest.json").write_text(
            json.dumps(
                {
                    "sha256": digest,
                    "approved_allowlist_sha256": APPROVED_ALLOWLIST_SHA256,
                    "public_files": APPROVED_COPIES,
                    "schema_sha256": hashlib.sha256(
                        args.schema.read_bytes()
                    ).hexdigest(),
                },
                indent=2,
            )
            + "\n"
        )
    print(json.dumps({"status": "passed", "sha256": digest, **report}, indent=2))


if __name__ == "__main__":
    main()
