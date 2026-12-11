# Qualified weekly per-race output transport

The daily official-start-list builder is unchanged. This optional local transport uses the **existing weekly model's returned per-race matrices** after its one normal simulation. It adds no fit, draw, participation model, q multiplication, or renormalization. Fantasy recommendations remain in the standalone weekly post.

This first reviewed phase authority covers the two Davos **2026-12-12 Sprint Free finals** (52104 women, 52105 men). The accepted weekend schedule's 52102/52103 links identify the **qualifying roster source**, not separate enrolled finals. The independently retained FIS meeting selector and program bind the final families and earliest phase, 13:30 UTC. Sunday remains a normal weekly product; this adapter does not export it as Saturday or claim a certified HeatMassStart progression model.

## Preparation and execution

Use one closed normal bundle/runtime, built by `cross_country_weekend_inputs.py` and `pipelines.cross_country_weekend_consumer` from the qualified normal handoff. Keep the original capture timestamps, raw source bodies, accepted history preparation, source repository and model settings. No provider request is hidden in this adapter. The gate independently replays the original source claims, scoped identity evidence and accepted-primary/runtime prefix metadata multisets.

Both commands take these exact arguments (paths below are operator-selected closed normal artifacts, not substitute input documents):

```bash
python3 -B -m pipelines.cross_country_weekend_race_export prepare \
  --logical-date 2026-12-12 \
  --bundle "$BUNDLE_ROOT" --roster "$ROSTER_ROOT" \
  --source-schedule "$SKI_DATA_ROOT/weekends.csv" \
  --run-metadata "$RUN_METADATA" --runtime "$RUNTIME_ROOT" \
  --accepted-ski-repository "$ACCEPTED_SKI_REPOSITORY" \
  --output "$EXPORT_PREPARATION"
```

After preparation succeeds, use the unchanged normal weekly R invocation **once**, additionally setting:

```bash
export NORDIC_WEEKEND_RACE_EXPORT_PLAN="$EXPORT_PREPARATION/plan.csv"
export NORDIC_WEEKEND_RACE_EXPORT_ROOT="$EXPORTED_RACES"
Rscript content/post/cross-country/drafts/weekly-picks-simulation.R
```

Retain the ordinary NORDIC roots, logical date, simulation count and seed. The optional R hook runs after the existing weekly products and manifest have been written. Without the export environment variable the old execution and outputs are byte-identical. Export failures leave original products/receipts available, but must not be published as successful race exports.

```bash
python3 -B -m pipelines.cross_country_weekend_race_export finalize \
  --logical-date 2026-12-12 \
  --bundle "$BUNDLE_ROOT" --roster "$ROSTER_ROOT" \
  --source-schedule "$SKI_DATA_ROOT/weekends.csv" \
  --run-metadata "$RUN_METADATA" --runtime "$RUNTIME_ROOT" \
  --accepted-ski-repository "$ACCEPTED_SKI_REPOSITORY" \
  --output "$EXPORT_PREPARATION" \
  --prediction-root "$PREDICTION_ROOT" --export-root "$EXPORTED_RACES"
```

Finalization repeats source admission, checks every preparation pin, uses the existing weekly workbook/manifest validator, verifies unique canonical IDs, same-sex native family/index/date/route, known official/announced participation bits, all five MC integer counts, nesting and whole-pool probability mass. It creates **local publication candidates only**. Normal generated-content publication still needs the first-accepted-forecast check, fresh main compare-and-swap, exact candidate JSON/fragment readback and a pre-phase timestamp check. This module performs no remote write or workflow dispatch. Do not overwrite an accepted official forecast; the normal builder's official source precedence remains authoritative.

## Interpretation and coverage

The unchanged weekly model estimates unknown participation from historical race activity and existing quota rules. Official/announced 0/1 bits take precedence. It simulates finish positions across the positive-q projected candidate pool; it does **not** sample attendance. Consequently the finish tables are conditional on this modeled pool. `Participation` is shown separately, and is never multiplied into Win/Podium/Top5/Top10/Top30 here. Native identity metadata does not turn an announcement into an official start list.

All source claims must be partitioned into accepted entries or independently proven known-identity/no-eligible-history omissions, with zero true unresolved claims. The sixteen actual source claims omitted in the current handoff are retained with source, identity and reason; they are not DNS, zero-probability starters or evidence of complete global entry coverage. These are claim counts, not necessarily sixteen distinct people per race.

The fixed source/caps are unchanged normal weekly simulation: seed 20261127, 1000 columns, one existing GAM per scheduled sex/race reused by both weekly and race export; no extra arm fits. The operator must bound the normal local run at the existing 45-minute workflow wall limit, one configured thread, 2 GiB observed process memory and 256 MiB retained outputs, stopping on the first genuine failure without a blind rerun. Preserve all existing source and model receipts. No private research arm, new ratings or gap-aware pursuit model is involved.

## Verification

```bash
python3 -B -m unittest tests.test_cross_country_claim_partition \
  tests.test_cross_country_davos_curation tests.test_cross_country_weekend_race_export \
  tests.test_cross_country_participation_gate tests.test_cross_country_source_curation
Rscript tests/test_cross_country_weekend_race_export.R
```

The R fixture executes the actual existing `simulate_race_positions` function on supplied synthetic distributions, then exports its matrices. It checks old product bytes, returned matrices and full RNG state unchanged; five-target mass/count lattice and q separation; wrong phase/changed q/corrupt count/existing-output guards. This is implementation verification, not evidence of model quality.
