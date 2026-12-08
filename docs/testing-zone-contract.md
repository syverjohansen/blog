# Offline Testing Zone contract v1

`pipelines.testing_zone.validate_envelope(record)` validates
`nordicnumbers.testing-zone/v1`. These records are local research diagnostics;
no workflow, public route, production parameter, model fit, or adoption path is
added. Hashes bind supplied bytes; they do not certify timestamps or truth.

This reuses the boundaries in `optimizer-evaluation-contract.md`, the existing
fixture-only `model_lab.py`, the fixed-mu athlete-points study in
`xc_athlete_model_lab.py`, and the production FantasyXC normal-team optimizer
and independent roster validator. It does not replace those protocols or import
their evidence as newly eligible testing data.

## Shared run and result record

The closed top-level fields are `schema_version`, `run_id`, `track`, `status`,
`evidence`, `provenance`, `chronology`, `cohort`, `arms`, `attempts`, `coverage`,
`results`, and `adoption_eligible` (always false). Both tracks have a named
baseline and candidate, with `{id,label}` for each arm. Track is
`race_probability` or `fantasy_xc`; group UI displays by track and cohort ID,
not an invented registered experiment.

Provenance contains `sources` and `inputs`, each a list of `{path,sha256}`.
Source revisions can be retained upstream as hash-bound inputs; file hashes
here bind the consumed implementation and inputs. `chronology` records
`information_cutoff_at`, `split`, and `windows`. Synthetic evaluation checks
`train_end < selection_start <= selection_end < calibration_start <=
calibration_end < test_start <= test_end` and cutoff before event start inside
the test window. This validates separation, not that any training occurred.

Attempts are an ordered ledger of `{attempt_id,status,reason,source_sha256}`.
An attempt is `completed`, `unavailable`, `failed`, or `not_run`; the last status
must match the run. Caller supplies previous attempts to `fantasy_fixture`;
the adapter never drops them on correction. Producers must retain the full
external attempt inventory: an envelope alone cannot prove none were omitted.
Failed input/decision validation emits null metrics and a static public reason;
private hash-bound rejected inputs explain the failure. Unsupported non-JSON
objects are rejected before a record can be constructed. No successful-only
intersection is an evaluation cohort.

Coverage always records attempted events, original forecast rows, known
outcomes, unknown outcomes, and unforecast truth rows. Known plus unknown must
equal original forecast rows. Missing outcomes remain null. Zero is a known
numeric outcome, never a substitute for missing data.

`results` always contains `athlete_points`, `team_decision`, and
`archived_diagnostic`. Each is `{status,reason,metrics}`; unavailable, failed,
and not-run metrics are null. A completed decision may have a null realized
team total when a selected outcome is unknown: the optimization completed,
while its realized score is incomplete. Counts accompany that null.

Evidence statuses supported here are `synthetic_functional`,
`exposed_retrospective`, and `historical_unavailable`. No status grants causal,
heldout, market, full-field, or adoption approval. Uncertainty intervals and
cross-event improvement tests are not implemented in this first source unit.

## Existing nine-event diagnostic: import only

`retained_nine_event_report(research_root)` consumes only four small summaries:
the frozen manifest, aggregate, execution receipt, and original failed-attempt
receipt. Their exact hashes are pinned. It never reads the athlete ledger,
forecast rows, history, or outcomes and never scores them again.

The report preserves the original exposed retrospective covered-classified
label, null cutoff, and absent chronological test windows. It keeps both the
initial guard failure and completed resumed attempt. Coverage is nine events,
774 forecast rows, 733 known, 41 unknown, and 34 unforecast truth rows. Uniform
uses original N (1/N Win, 3/N Podium) on the same known mask; probabilities were
converted percent/100 once and were not renormalized. Only original
`sport_event_macro` and `sport_sex_event_macro` objects are copied unchanged:
entry-mean Brier/ECE within event, equal-event means within group. No old
metric is silently converted to a different normalization or reinterpreted as
heldout improvement. The wrapper is a metadata/display adapter, not a new run.

`docs/examples/testing-zone/covered-nine.json` is the derived whitelist output.
It has no athlete rows, names, raw probabilities, source body, or bins. Paths
remain private metadata; a local UI must project approved labels and hashes
rather than embed the raw envelope or local paths.

## FantasyXC: frozen athlete means and constrained decisions

`fantasy_fixture` is deliberately synthetic-only. A historical input, including
one that self-asserts verified retention, returns `historical_unavailable` and
null metrics. Real historical eligibility requires a later reviewed adapter
with independent source/availability evidence; no hindsight roster, current
price substitution, or realized-score oracle can become the baseline here.

The fixture supplies the entire ordered eligible roster, exact FIS identities,
sex, contemporaneous prices, prospective participation, both frozen point
forecasts, scoring-rule object/hash, cutoff captures, and separately observed
already-scored weekend outcomes. Captures bind prices, roster, participation,
and forecasts before cutoff. Both arms use the same complete pool and rules.
Prediction inputs cannot contain realized outcomes. The fixture's constant
baseline and varying candidate means are synthetic frozen values, not fitted
or production forecasts. Scoring rules are explicitly synthetic: this adapter
consumes rule-bound scored totals and does **not** implement or certify the
external FantasyXC event scoring/bonuses. Historical rule/price/budget/roster
or participation gaps remain unavailable; specialized teams/Tour products
require a different reviewed contract.

Athlete quality reports paired-known-row MAE and RMSE, with unknown coverage
retained. Team quality reuses `_normalized_rows`, `_optimize_objective(normal)`,
and `validate_team`: exactly 16 unique athletes, eight men/eight ladies, budget
100,000; production deterministic cost/identity ties apply. Baseline and
candidate optimize their own frozen mean points under the same constraints.
Outcomes are joined only after team choice. Each decision reports predicted
objective, cost, roster size, selected known/unknown counts, and realized
points only when **every** selected outcome is known. No partially known sum
is presented as a full team score. There is no outcome-optimized team or
oracle-regret baseline.

## Reproduction

Run `python3 -m unittest tests.test_testing_zone -v` (stdlib, tiny synthetic
inputs). The example fixture is `docs/examples/testing-zone/fantasy-input.json`;
call `fantasy_fixture(json.load(...), run_id=...)`. For the approved historical
wrapper, call `retained_nine_event_report` with the retained private research
root. This performs bounded summary imports only, no new evaluation.
