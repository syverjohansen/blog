# Offline XC Win and Podium backtest scoring

This small functional scorer evaluates **frozen predictions**, not models.
It adds no model executor, data fetch, UI, production change or approval
registry. It reuses Testing Zone numeric/hash/closed-object primitives and the
existing archived percentage converter; the immutable archive-only Testing
Zone v1 contract remains unchanged. Its companion result identifier is
`nordicnumbers.xc-win-podium-backtest-score/v1`.

The primary study is today's fixed model reconstructed chronologically over
2021-12-08 through 2026-12-08 inclusive, with Win and Podium scored separately.
It is a retrospective backtest of today's chosen/tuned configuration, **not**
original published forecasts or a prospective untouched holdout. Original
publication timestamps are not required for reconstructed predictions. The
separate auxiliary original-forecast track is never pooled with backtests.
Ending-year seasons follow `year+1` from July onward and `year` otherwise;
2026/27 is season 2027 and stays separate. Actual model/pilot execution and
actual scoring still require the orchestrator's release; this source unit
only runs fictional controls.

## Producer/scorer boundary

The input is a JSON list of attempted scoring records. The fixture
`tests/fixtures/xc-win-podium/synthetic-attempts.json` defines the exact closed
field schema and uses fictional probabilities/identities/receipt hashes.
`backtest_id` identifies the fixed study, `attempt_id` identifies a scoring
attempt, and `original_forecast_id` is null for reconstructed/synthetic tracks.

Each event supplies a native ID, date, ending-year season, sex, format,
competition, stage and weekend-block ID. Forecast/outcome joins use exact
canonical IDs and bound native event/stage metadata, never display names,
local race number, filename order or inferred raceid+1. The identity-binding
and source receipts must authenticate those joins upstream. Hash shape alone
is not independent authentication.

The producer pins source revision/file, today's fixed configuration and study
plan, strict input-prefix/rating inputs, fit receipt, frozen predictions,
truth and identity binding. It declares an actual maximum historical input
date strictly before target D, D-prefix rating rebuild and its method
(`legacy_batch_K_on_D_prefix` or `strict_online_K_checkpoint`), prefix-only
features/normalization/fit, and parameters fixed across the entire study.
Source/config/rating-method drift within a study is rejected. The scorer
checks these declared receipts and chronology; it does not reopen all history
or independently prove producer feature/fit causality. That requires the
source-reviewed producer and small validated reconstruction pilot.

Today's full-history Pelo must not be reused as though it were D-prefix
ratings. Source-preserved transformations and automatic feature selection
**within** the strict D prefix are allowed when declared. The legacy batch-K
rebuild is not misrepresented as an online per-race rating checkpoint.
Training-prefix recomputation cannot use race D or future-D labels.

Producer fit/acquisition failures must remain in its upstream attempt ledger;
no probability/zero forecast is manufactured for them. This adapter retains
all submitted scoring attempts, including malformed/duplicate/scope failures
with rejected-input digests, instead of silently returning only successes.
It rejects duplicate event versions. Version 0 is the predeclared first
forecast; later versions are diagnostic-only, never chosen for best loss.

## Frozen field policy and truth quality

`official_entry_field` and `finisher_conditional` are different cohorts and
never pooled. A root-frozen observed classified field may support a useful
**FINISHER-CONDITIONAL diagnostic** without an original forecast roster or
full historical publication proof. It is not full-entry performance. Accepted
provisional truth remains visibly distinct from official full-status truth.

For a conditional interval/mass-start pilot, provisional CLASSIFIED rows can
be scored when the accepted labels and event binding are frozen even if
stage metadata remains unknown. Unknown-stage sprint rows cannot acquire
final-race labels that way. Unknown-stage terminal statuses are unknown, not
zero. Explicit final-stage DNF/DNQ/DNS/DSQ can be negative for Win/Podium;
qualification DNQ requires a separately authenticated Q-to-final binding
receipt to prove final-race nonqualification. Missing/unresolved/unknown
outcomes remain NULL. No absent athlete is inferred to be DNS.

A valid classified positive integer place supplies `place==1` for Win and
`place<=3` for Podium. Root-frozen accepted fields must preserve the complete
ordered ID list and its hash; no hindsight intersection or replacement is
allowed. This first scorer excludes tied/malformed or incomplete positive
rank sets from primary full-entry summaries, even where a tie still yields
three people in the podium set. It retains explicit diagnostic labels and
counts. Omitted winners/podium athletes, unforecast truth participants,
unknown outcomes, missing probabilities, unsupported competition/stage or
unbound source evidence also exclude primary full-entry eligibility.
Team/relay/championship/Tour events are outside this initial individual-WC
scope and do not receive numeric final-race losses. No adoption is automatic.

## Metrics and denominators

The primary loss is **mean entrant binary Brier within each event, followed by
equal weighting of events**, separately for Win and Podium. It is not sum-form
multiclass Brier, pooled-athlete weighting or an accuracy percentage. Original
frozen forecast N is retained; for reconstructed backtests this means the
unchanged model-input field N, not an original published field. Uniform
benchmarks use 1/N and 3/N on the same known mask. Missing targets are never
zeroed and probabilities are never renormalized. In incomplete diagnostic
fields, paired-known counts accompany the known-row means; those rows do not
silently acquire full-entry eligibility.

Log loss is secondary and zero-aware. A zero probability on an observed
positive (or one on a negative) has positive-infinite loss, represented by
`log_loss=null`, `log_loss_state=positive_infinity` and an explicit row count;
there is no epsilon clipping or finite-only average masquerading as the full
loss. Calibration uses ten fixed equal-width bins including probability one
in the final bin, with raw row counts and equal-event weight. Athlete rows
are not independent uncertainty replicates.

The predicted favorite is the maximum **Win** probability, ties resolved by
lexicographic canonical ID with tie count retained. Both targets report that
athlete's probability/outcome. Cohort summaries give its observed frequency,
mean confidence and signed confidence-minus-frequency (positive means
overconfidence). Actual winner/podium probabilities preserve missing/omitted
entries as NULL. Event, paired/unknown-row, favorite and weekend counts stay
visible. Studies, tracks, fields, seasons, sexes, formats, truth tiers and
stages are separated in summaries.

Uncertainty is deliberately not estimated before a validated pilot. The plan
is weekend-block resampling within season plus season sensitivity, with the
method/seeds frozen before the batch; no independent-athlete error bars.

## Run the suite and a reviewed frozen input

```sh
python3 -m unittest tests.test_xc_win_podium_evaluation -v
python3 -m pipelines.xc_win_podium_evaluation \
  --input FROZEN_ATTEMPTS.json --sha256 EXACT_INPUT_SHA256 \
  --output NEW_REPORT.json
```

The CLI reads at most 16 MiB, rejects duplicate JSON keys/nonfinite JSON,
requires an external byte hash, and creates a new output file exclusively.
It accepts at most 4096 attempts and 4096 forecast/truth rows per event.
Real five-year predictions are not shipped or scored by this source PR. The
pilot proposal, current accepted-data coverage and original archive auxiliary
inventory are separate local research artifacts, not public performance
claims.
