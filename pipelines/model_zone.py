"""Validate and import public Model Zone evidence without fitting or scoring models.

CLI uses JSON Schema plus semantic attribution checks. No data is published by
this command: it writes only reviewed static inputs in the local Hugo checkout.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import re
from datetime import UTC, datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SPORTS = {"alpine", "biathlon", "cross-country", "skijump", "nordic-combined"}
STATUSES = {
    "observed",
    "source_verified",
    "reconstructed_original",
    "not_recorded",
    "not_applicable",
}
# Reviewed retained archive binding. Expanding the archive requires an explicit
# code-reviewed receipt, rather than independently editable payload identities.
ARCHIVE_BINDING = {
    "event_id": "fis:CC:52091:final",
    "source_event_id": "52091",
    "source_namespace": "FIS:CC",
    "run_id": "github-actions:syverjohansen/blog:46204812154",
    "forecast_snapshot_id": "blog-publication:5371929836609784850e576cc476e1f36505d420:cross-country-men-20261129",
    "publication_revision": "5371929836609784850e576cc476e1f36505d420",
    "blog_revision": "7d90c6f8b978be316fa00e8fbc6c548bad917bba",
    "ski_revision": "fa67c435ef001b13cdad97acf2c4167f3473c1e9",
}
RUN_BINDING_FIELDS = (
    "run_id",
    "forecast_snapshot_id",
    "model_id",
    "model_version",
    "variant_id",
    "event_id",
    "roster_sha256",
    "information_cutoff_at",
    "artifact_sha256",
)


class ModelZoneError(ValueError):
    pass


def require(condition, reason):
    if not condition:
        raise ModelZoneError(reason)


def digest(value):
    return hashlib.sha256(value).hexdigest()


def semantic_digest(value):
    return digest(
        json.dumps(
            value, sort_keys=True, separators=(",", ":"), ensure_ascii=False
        ).encode()
    )


def unique(records, field):
    ids = [r[field] for r in records]
    require(len(ids) == len(set(ids)), f"Duplicate {field}")
    return {r[field]: r for r in records}


def check_values(node):
    if isinstance(node, dict):
        if "status" in node and "value" in node and node["status"] in STATUSES:
            missing = node["status"] in {"not_recorded", "not_applicable"}
            require(
                (node["value"] is None) == missing,
                "Missing status/value inconsistency; null is not zero",
            )
        for value in node.values():
            check_values(value)
    elif isinstance(node, list):
        for value in node:
            check_values(value)
    elif isinstance(node, float):
        require(math.isfinite(node), "Non-finite evidence value")


def validate(registry, evaluation):
    """Attribution and arithmetic validation, independent of local source checkouts."""
    require(registry["schema_version"] == "1.0.0", "Unsupported registry schema")
    require(
        evaluation["schema_version"] == "nordicnumbers.public-evaluation/v1",
        "Unsupported evaluation schema",
    )
    sources = unique(registry["sources"], "source_id")
    routes = unique(registry["routes"], "model_id")
    variants = unique(registry["variants"], "variant_id")
    require(
        {r["sport_id"] for r in routes.values()} == SPORTS,
        "All five sports must be represented",
    )
    check_values(registry)
    check_values(evaluation)
    for source in sources.values():
        require(source["url"].startswith("https://"), "Public sources must use HTTPS")
        require(re.fullmatch("[a-f0-9]{64}", source["sha256"]), "Invalid source digest")
        require(
            re.fullmatch("[a-f0-9]{40}", source["revision"]),
            "Source must pin a full revision",
        )
        hosted_run = any(
            source["url"].endswith(
                "/actions/runs/" + e["binding"]["run_id"].rsplit(":", 1)[-1]
            )
            and source["revision"] == e["binding"]["blog_revision"]
            for e in registry["historical_examples"]
        )
        require(
            source["revision"] in source["url"] or hosted_run,
            "Source URL/revision mismatch",
        )

    def source_refs(node):
        if isinstance(node, dict):
            for key, value in node.items():
                if key == "source_ids":
                    require(set(value) <= sources.keys(), "Unknown source reference")
                source_refs(value)
        elif isinstance(node, list):
            for value in node:
                source_refs(value)

    source_refs(registry)
    audited = registry["source_snapshots"]["audited"]
    for snapshot in registry["source_snapshots"].values():
        expected = (
            f"blog-{snapshot['blog_revision'][:12]}-ski-{snapshot['ski_revision'][:12]}"
        )
        require(
            snapshot["model_version"] == expected,
            "Version label does not match source revisions",
        )
    for route in routes.values():
        require(
            route["model_version"] == audited["model_version"],
            "Route snapshot/version mismatch",
        )
    for variant in variants.values():
        route = routes[variant["model_id"]]
        require(
            variant["model_version"] == route["model_version"],
            "Variant/route version mismatch",
        )
        for wrapper in variant["fitted"].values():
            require(
                wrapper["value"] is None and wrapper["status"] == "not_recorded",
                "v1 has no retained fitted-run receipt",
            )
    for example in registry["historical_examples"]:
        require(example["model_id"] in routes, "Unknown historical model family")
        require(
            example["variant_id"] in variants
            and variants[example["variant_id"]]["model_id"] == example["model_id"],
            "Historical variant/family mismatch",
        )
        binding = example["binding"]
        require(
            example["example_id"] == "xc-ruka-20261129-men-original"
            and example["model_id"] == "xc-individual"
            and example["variant_id"] == "xc-individual:distance-ms"
            and example["model_version"] == "blog-7d90c6f8b978-ski-fa67c435ef00"
            and binding == ARCHIVE_BINDING,
            "Archive retained event/run/snapshot receipt mismatch",
        )
        publication = sources.get("original-published-men", {})
        require(
            "original-published-men" in example["source_ids"]
            and publication.get("revision") == binding["publication_revision"]
            and publication.get("path")
            == "data/cross-country/drafts/race-picks/20261129/men_position_probabilities.json"
            and publication.get("sha256")
            == "8c60fd04bf2631b55f057c667ae1d167b5c14b2bb1b69f64f5ac8b1f425bade3"
            and publication.get("repository") == "syverjohansen/blog"
            and publication.get("url")
            == "https://github.com/syverjohansen/blog/blob/"
            + binding["publication_revision"]
            + "/"
            + publication["path"],
            "Archive retained publication artifact mismatch",
        )
        snapshot = registry["source_snapshots"]["historical_original"]
        require(
            example["model_version"] == snapshot["model_version"],
            "Archive example version mismatch",
        )
        for field in ("blog_revision", "ski_revision"):
            require(
                binding[field] == snapshot[field], "Archive source snapshot mismatch"
            )
        for field in (
            "run_id",
            "forecast_snapshot_id",
            "event_id",
            "source_event_id",
            "publication_revision",
        ):
            require(bool(binding[field]), f"Archive missing {field}")
        require(
            any(
                s["revision"] == binding["publication_revision"]
                for s in sources.values()
            ),
            "Archive publication source missing",
        )
        unique(example["athletes"], "athlete_id")
        for athlete in example["athletes"]:
            components = athlete["components"]
            require(
                len({c["unit"] for c in components}) == 1,
                "Mixed contribution scales cannot be added",
            )
            require(
                components[0]["unit"] == athlete["final_mean"]["unit"],
                "Final mean/contribution unit mismatch",
            )
            if all(c["value"] is not None for c in components):
                total = sum(c["value"] for c in components)
                reconciliation = athlete["reconciliation"]
                tolerance = reconciliation["tolerance"]
                require(0 <= tolerance <= 1e-6, "Unbounded reconciliation tolerance")
                require(
                    abs(total - athlete["final_mean"]["value"]) <= tolerance,
                    "Archive contributions do not reconcile",
                )
                require(
                    abs(total - reconciliation["component_sum"]) <= tolerance,
                    "Archive component sum mismatch",
                )
                require(
                    abs(reconciliation["target"] - athlete["final_mean"]["value"])
                    <= tolerance,
                    "Archive reconciliation target mismatch",
                )
            history = athlete["history"]
            require(
                len(history) == athlete["distribution"]["history_count"],
                "History count mismatch",
            )
            require(
                abs(sum(h["normalized_weight"] for h in history) - 1) <= 1e-8,
                "History weights do not sum to one",
            )
            by_component = {c["key"]: c for c in components}
            for field, component_key in (
                ("base_contribution", "history_mean"),
                ("period_adjustment_contribution", "period_adjustment"),
            ):
                contributions = [h[field] for h in history]
                if all(value is not None for value in contributions):
                    require(
                        abs(sum(contributions) - by_component[component_key]["value"])
                        <= athlete["reconciliation"]["tolerance"],
                        "History rows do not reconcile to score component",
                    )
    # This v1 displays an unattached historical diagnostic only. Future run
    # exports use a separate explicit receipt validator below; they cannot turn
    # these historical scores into an evaluation of the audited snapshot.
    require(
        registry["evaluation_references"] == [],
        "No evaluation may be attached to this registry snapshot",
    )
    require(evaluation["status"] == "diagnostic_only", "Expected historical diagnostic")
    binding = evaluation["model_binding"]
    require(
        binding["status"] == "unattached_historical_diagnostic"
        and binding["model_id"] is None
        and binding["model_version"] is None,
        "Historical diagnostic must stay unattached",
    )
    for flag in (
        "is_current_code_evaluation",
        "is_prospective_trial",
        "exact_start_times_certified",
    ):
        require(
            evaluation[flag] is False, "Unsupported current/prospective/timing claim"
        )
    require(
        evaluation["forecast_snapshot_id"]
        == "forecast-set-sha256-"
        + semantic_digest(evaluation["forecast_snapshot_manifest"]),
        "Forecast-set digest mismatch",
    )
    events = unique(evaluation["events"], "event_id")
    forecasts = unique(evaluation["forecast_snapshot_manifest"], "event_id")
    require(events.keys() == forecasts.keys(), "Event/forecast manifest mismatch")
    definitions = evaluation["metric_definitions"]
    for key in ("win_brier", "podium_brier"):
        definition = definitions[key]
        require(
            definition["normalization"] == "per_entry_mean_then_equal_event_mean",
            "Wrong Brier normalization",
        )
        require(
            definition["lower_is_better"] is True
            and definition["is_percentage_accuracy"] is False,
            "Brier is not percentage accuracy",
        )
    for record in [*events.values(), *evaluation["cohorts"]]:
        require(
            record["evaluation_id"] == evaluation["evaluation_id"],
            "Evaluation identity mismatch",
        )
        require(
            record["forecast_snapshot_id"] == evaluation["forecast_snapshot_id"],
            "Forecast snapshot mismatch",
        )
        require(
            record["model_binding"] == binding,
            "Record model attribution differs from diagnostic",
        )
        require(set(record["metrics"]) == set(definitions), "Missing/undefined metric")
        for metric_id, metric in record["metrics"].items():
            value = metric["value"]
            if value is not None:
                require(
                    isinstance(value, (int, float)) and not isinstance(value, bool),
                    "Metric must be numeric",
                )
                bounds = definitions[metric_id]["range"]
                require(
                    value >= bounds[0] and (bounds[1] is None or value <= bounds[1]),
                    "Metric outside defined range",
                )
            interval = metric["interval_95"]
            require(
                not (metric["n_events"] < 2 and interval is not None),
                "Singleton metric has no interval",
            )
            if interval is not None:
                require(
                    interval["method"] == "event_bootstrap_percentile"
                    and interval["lower"] <= interval["upper"],
                    "Wrong interval definition",
                )
    for event_id, event in events.items():
        require(
            event_id
            == "event-"
            + semantic_digest(event["source_event_key"] + [("sport", event["sport"])]),
            "Event semantic key mismatch",
        )
        for key in ("path", "publication_revision", "blob_sha", "sha256"):
            require(
                event["forecast"][key] == forecasts[event_id][key],
                "Selected forecast version mismatch",
            )
        field = event["field_membership"]
        membership = {}
        for key, ids in field.items():
            require(len(ids) == len(set(ids)), f"Duplicate outcome membership: {key}")
            membership[key] = set(ids)
        predicted = membership["forecast_participant_ids"]
        classified = membership["classified_result_ids"]
        unknown = membership["unknown_status_ids"]
        winners = membership["winner_ids"]
        podium = membership["podium_ids"]
        require(
            winners <= podium <= classified and len(winners) == 1 and len(podium) == 3,
            "Incomplete or inconsistent winner/podium outcome membership",
        )
        require(
            unknown == predicted - classified, "Classified/unknown partition mismatch"
        )
        expected_counts = {
            "n_events": 1,
            "n_entries": len(predicted),
            "n_unknown_status_entries": len(unknown),
            "n_classified_result_entries": len(classified),
            "n_matched_entries": len(predicted & classified),
            "n_unforecast_classified_entries": len(classified - predicted),
            "winner_covered_events": int(winners <= predicted),
            "podium_covered_events": int(podium <= predicted),
        }
        for key, count in expected_counts.items():
            require(event["sample"][key] == count, f"Outcome-derived {key} mismatch")
        for metric in ("win_brier", "winner_log_score_eps1e7", "win_ece"):
            require(
                event["metrics"][metric]["value"] is None or winners <= predicted,
                "Win metric lacks covered winner evidence",
            )
        for metric in ("podium_brier", "podium_ece"):
            require(
                event["metrics"][metric]["value"] is None or podium <= predicted,
                "Podium metric lacks complete covered podium evidence",
            )
        require(
            len(field["forecast_participant_ids"]) == event["sample"]["n_entries"],
            "Forecast field size mismatch",
        )
        require(
            len(field["unknown_status_ids"])
            == event["sample"]["n_unknown_status_entries"],
            "Unknown outcome count mismatch",
        )
        require(
            set(field["unknown_status_ids"]) <= set(field["forecast_participant_ids"]),
            "Unknown outcome outside forecast field",
        )
        require(
            event["forecast"]["exact_start_time_verified"] is False,
            "Unsupported event start certification",
        )
    unique(evaluation["cohorts"], "cohort_id")
    for cohort in evaluation["cohorts"]:
        ids = cohort["event_ids"]
        require(
            len(ids) == len(set(ids)) and set(ids) <= events.keys(),
            "Invalid cohort event membership",
        )
        selected = [events[i] for i in ids]
        require(
            cohort["sample"]["n_events"] == len(ids), "Cohort sample/event mismatch"
        )
        for key, value in cohort["sample"].items():
            require(
                value == sum(e["sample"][key] for e in selected),
                f"Cohort {key} mismatch",
            )
        for key, metric in cohort["metrics"].items():
            values = [
                e["metrics"][key]["value"]
                for e in selected
                if e["metrics"][key]["value"] is not None
            ]
            require(metric["n_events"] == len(values), "Metric sample mismatch")
            require(
                not values
                or math.isclose(
                    metric["value"],
                    sum(values) / len(values),
                    rel_tol=1e-10,
                    abs_tol=1e-12,
                ),
                "Metric is not an equal-event mean",
            )
        dates = sorted({e["date"] for e in selected})
        require(
            cohort["dates"]["values"] == dates
            and cohort["dates"]["start"] == dates[0]
            and cohort["dates"]["end"] == dates[-1],
            "Cohort dates mismatch",
        )
    return {
        "routes": len(routes),
        "variants": len(variants),
        "archive_examples": len(registry["historical_examples"]),
        "evaluation_events": len(events),
        "evaluation_cohorts": len(evaluation["cohorts"]),
        "historical_metrics_attached_to_current_models": False,
    }


def validate_run_export(run, registry):
    """Future retained-run adapter: exact explicit binding, never sport/date joins.

    Validated separately and not rendered/attached by the v1 registry. It proves
    linkage requirements only, not that externally supplied evidence is true.
    """
    require(
        run["schema_version"] == "nordicnumbers.model-run/v1", "Unsupported run export"
    )
    require(
        all(
            isinstance(run.get(key), str) and run[key].strip()
            for key in RUN_BINDING_FIELDS
        ),
        "Run export lacks explicit attribution",
    )
    require(
        isinstance(run["immutable_retention_receipt"], dict),
        "Retention receipt must be an object",
    )
    variants = unique(registry["variants"], "variant_id")
    variant = variants.get(run["variant_id"])
    require(
        variant
        and (run["model_id"], run["model_version"])
        == (variant["model_id"], variant["model_version"]),
        "Run model/variant/version mismatch",
    )
    for key in ("artifact_sha256", "roster_sha256"):
        require(re.fullmatch("[a-f0-9]{64}", run[key]), f"Invalid {key}")
    receipt = run["immutable_retention_receipt"]
    for key in (
        "run_id",
        "forecast_snapshot_id",
        "model_id",
        "model_version",
        "variant_id",
        "event_id",
        "artifact_sha256",
        "roster_sha256",
        "information_cutoff_at",
    ):
        require(receipt.get(key) == run[key], f"Retention receipt {key} mismatch")
    require(
        receipt.get("url", "").startswith("https://")
        and bool(receipt.get("retained_at")),
        "Missing immutable receipt location/time",
    )
    for label, value in (
        ("information_cutoff_at", run["information_cutoff_at"]),
        ("retained_at", receipt["retained_at"]),
    ):
        try:
            parsed = datetime.fromisoformat(value)
            valid = parsed.tzinfo is not None and parsed.utcoffset() == UTC.utcoffset(
                parsed
            )
        except (AttributeError, TypeError, ValueError):
            valid = False
        require(valid, f"Invalid UTC {label}")
    return run


def validate_schemas(registry, evaluation, schema_dir):
    try:
        from jsonschema import Draft202012Validator
    except ImportError as error:
        raise ModelZoneError(
            "Install jsonschema, or use uv run --no-project --with jsonschema python pipelines/model_zone.py …"
        ) from error
    for value, name in (
        (registry, "model-registry.schema.json"),
        (evaluation, "public-evaluation.schema.json"),
    ):
        schema = json.loads((schema_dir / name).read_text())
        Draft202012Validator.check_schema(schema)
        Draft202012Validator(schema).validate(value)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "command", choices=("check", "import", "check-run", "import-run")
    )
    parser.add_argument(
        "--registry", type=Path, default=ROOT / "static/models/registry.json"
    )
    parser.add_argument(
        "--evaluation", type=Path, default=ROOT / "static/models/evaluation.json"
    )
    parser.add_argument("--run", type=Path)
    parser.add_argument("--root", type=Path, default=ROOT)
    args = parser.parse_args()
    registry_bytes, evaluation_bytes = (
        args.registry.read_bytes(),
        args.evaluation.read_bytes(),
    )
    registry, evaluation = json.loads(registry_bytes), json.loads(evaluation_bytes)
    validate_schemas(registry, evaluation, args.root / "static/models/schema")
    report = validate(registry, evaluation)
    if args.command in ("check-run", "import-run"):
        require(args.run is not None, "--run is required")
        run_bytes = args.run.read_bytes()
        validate_run_export(json.loads(run_bytes), registry)
        report["run_export_binding"] = "passed"
        if args.command == "import-run":
            export_dir = args.root / "static/models/runs"
            export_dir.mkdir(parents=True, exist_ok=True)
            # Digest-based names prevent path traversal and accidental overwrite
            # of a different export bearing the same human run identifier.
            (export_dir / (digest(run_bytes) + ".json")).write_bytes(run_bytes)
            report["retained_export_sha256"] = digest(run_bytes)
            report["rendered_as_current_model_accuracy"] = False
    if args.command == "import":
        static, data = args.root / "static/models", args.root / "data/models"
        static.mkdir(parents=True, exist_ok=True)
        data.mkdir(parents=True, exist_ok=True)
        # Both inputs validate before any output is written. The manifest is
        # written last; interrupted copies fail the Hugo hash gate.
        (static / "registry.json").write_bytes(registry_bytes)
        (static / "evaluation.json").write_bytes(evaluation_bytes)
        manifest = {
            "schema_version": 1,
            "registry_sha256": digest(registry_bytes),
            "evaluation_sha256": digest(evaluation_bytes),
        }
        (data / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    print(json.dumps({"status": "passed", **report}, indent=2))


if __name__ == "__main__":
    main()
