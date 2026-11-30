"""Import reviewed fixed-history score-sensitivity inputs. No fitting or simulation."""

import argparse
import hashlib
import json
import math
from datetime import date
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def require(condition, reason):
    if not condition:
        raise ValueError(reason)


def close(actual, expected):
    return math.isclose(actual, expected, abs_tol=1e-8, rel_tol=1e-10)


def validate(payload):
    require(
        payload["schema_version"] == "nordicnumbers.model-zone-scenario/v1",
        "Unsupported scenario schema",
    )
    scenarios = payload["scenarios"]
    require(
        scenarios and len({s["id"] for s in scenarios}) == len(scenarios),
        "Missing/duplicate scenario IDs",
    )
    for scenario in scenarios:
        require(
            scenario["kind"] == "current_data_what_if",
            "Do not relabel a historical forecast",
        )
        require(
            scenario["variant_id"] == "xc-individual:distance-f-ms"
            and scenario["race_type"] == "Distance_F_Ms",
            "Unsupported scenario route",
        )
        require(
            date.fromisoformat(scenario["source_max_event_date"])
            <= date.fromisoformat(scenario["as_of"])
            < date.fromisoformat(scenario["event_date"]),
            "Scenario dates are inconsistent",
        )
        source = scenario["provenance"]
        require(
            source["preparation"]["cached_elevation_csv_used"] is False,
            "Current scenarios must use primary-based prepared history",
        )
        require(
            source["model_fit"] is False
            and source["simulation"] is False
            and source["random_draws"] == 0
            and source["probability_changes_available"] is False,
            "Score sensitivity must not claim refits or new probabilities",
        )
        require(
            source["original_forecast_probabilities_used"] is False,
            "Historical probabilities cannot be relabeled current",
        )
        athletes = scenario["athletes"]
        require(
            len({a["id"] for a in athletes}) == len(athletes), "Duplicate athlete ID"
        )
        require(
            len(athletes)
            == scenario["coverage"]["reference_field_count"]
            == scenario["coverage"]["retained_athletes"],
            "Reference field was silently filtered",
        )
        require(
            scenario["coverage"]["dropped_athletes"] == 0,
            "Reference rows must remain visible",
        )
        supported = [a for a in athletes if a["supported"]]
        require(
            len(supported) == scenario["coverage"]["supported_complete_history"],
            "Supported cohort count mismatch",
        )
        require(
            len(athletes) - len(supported) == scenario["coverage"]["unsupported"],
            "Unsupported cohort count mismatch",
        )
        for athlete in athletes:
            history = athlete["history"]
            require(
                len(history) == athlete["coverage"]["history_used"],
                "History count mismatch",
            )
            require(
                all(
                    h["date"] <= scenario["as_of"]
                    and h["date"] < scenario["event_date"]
                    for h in history
                ),
                "Future history input",
            )
            require(
                all(
                    math.isfinite(h["points"])
                    and 0 <= h["points"] <= 100
                    and h["weight"] > 0
                    for h in history
                ),
                "Invalid history values",
            )
            if not athlete["supported"]:
                require(
                    athlete["base"] is None
                    and athlete["raw_sd"] is None
                    and athlete["simulation_sd"] is None
                    and not athlete["targets"],
                    "Unknown fills cannot be zero or an invented total",
                )
                continue
            require(
                athlete["canonical_id"] is not None,
                "Unresolved identity cannot be scored",
            )
            require(
                len(history) == scenario["parameters"]["n_history_required"]
                and athlete["coverage"]["missing_history_slots"] == 0,
                "Sparse history cannot receive a complete-history score",
            )
            require(
                close(sum(h["normalized_weight"] for h in history), 1),
                "Observed-history weights must sum to one",
            )
            require(
                close(
                    athlete["base"],
                    sum(h["points"] * h["normalized_weight"] for h in history),
                ),
                "Base score does not match history",
            )
            require(
                all(
                    close(
                        h["weight"],
                        math.exp(
                            -scenario["parameters"]["decay_lambda"] * h["days_ago"]
                        ),
                    )
                    for h in history
                ),
                "Recency weight mismatch",
            )
            targets = athlete["targets"]
            require(
                {(t["period"], t["altitude_band"]) for t in targets}
                == {(p, b) for p in range(1, 6) for b in ("low", "high")}
                and len(targets) == 10,
                "Missing or duplicate target cells",
            )
            for target in targets:
                for name, delta_name in [
                    ("period_test", "period_delta"),
                    ("altitude_test", "altitude_delta"),
                ]:
                    test = target[name]
                    applied = (
                        test["same_count"] >= 3
                        and test["other_count"] >= 3
                        and test["same_count"] + test["other_count"] >= 6
                        and test["p_value"] is not None
                        and test["p_value"] < 0.05
                    )
                    require(test["applied"] == applied, "Welch/count gate mismatch")
                    expected = (
                        test["subgroup_weighted_mean"] - test["history_weighted_mean"]
                        if applied
                        else 0
                    )
                    require(
                        close(target[delta_name], expected), "Gated addition mismatch"
                    )
                require(
                    close(
                        target["mean"],
                        max(
                            0,
                            min(
                                100,
                                athlete["base"]
                                + target["period_delta"]
                                + target["altitude_delta"],
                            ),
                        ),
                    ),
                    "Scenario mean arithmetic mismatch",
                )
                params = scenario["parameters"]
                require(
                    close(
                        target["simulation_sd"],
                        max(
                            params["sd_min"],
                            min(
                                params["sd_max"],
                                athlete["raw_sd"] * params["sd_scale_factor"],
                            ),
                        ),
                    ),
                    "Simulation SD bounds mismatch",
                )
        for period in range(1, 6):
            for band in ("low", "high"):
                cells = [
                    next(
                        t
                        for t in a["targets"]
                        if t["period"] == period and t["altitude_band"] == band
                    )
                    for a in supported
                ]
                for cell in cells:
                    require(
                        cell["mean_rank_supported_subset"]
                        == 1 + sum(other["mean"] > cell["mean"] for other in cells),
                        "Rank must compare only the supported cohort",
                    )
    return {
        "scenarios": len(scenarios),
        "athletes": sum(len(s["athletes"]) for s in scenarios),
        "supported": sum(
            s["coverage"]["supported_complete_history"] for s in scenarios
        ),
        "probabilities_recomputed": False,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=["check", "import"])
    parser.add_argument(
        "--source", type=Path, default=ROOT / "static/models/explorer.json"
    )
    parser.add_argument("--expected-sha256")
    args = parser.parse_args()
    data = args.source.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    if args.command == "import":
        require(
            args.expected_sha256 == digest,
            "A reviewed frozen source digest is required",
        )
    report = validate(json.loads(data))
    if args.command == "import":
        (ROOT / "static/models/explorer.json").write_bytes(data)
        (ROOT / "data/models/scenario-manifest.json").write_text(
            json.dumps({"sha256": digest}, indent=2) + "\n"
        )
    print(json.dumps({"status": "passed", "sha256": digest, **report}, indent=2))


if __name__ == "__main__":
    main()
