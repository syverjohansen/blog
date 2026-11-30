# Chronological optimizer evaluation API

This is a research evaluator. Its corrections prevent demonstrated leakage and
join errors; they do not establish forecast accuracy, upstream rating causality,
operational readiness, or permission to change production parameters. Production
forecast scripts and model/statistical policy are unchanged.

## Breaking evidence requirements

Public evaluation/search callers accept `evaluation_context` (default `NULL`,
which intentionally rejects). This includes `evaluate_params`, `run_grid_search`,
`run_random_search`, `optimize_params`, `optimize_sport`,
`quick_evaluate_defaults`, `compare_to_default`, `test_optimization`,
`test_sd_ranges`, and `test_parallel`. Context validation runs before caller
logging, history loading, or worker startup. Do not use the convenience `test_*`
functions as bounded unit tests: with valid real input they perform searches.

The context is a list with scalar dates in this strict order:

```
train_end < selection_start <= selection_end < calibration_start
          <= calibration_end < test_start <= test_end
```

One shared resolver controls preflight, event selection, and execution coherence.
It validates the retained source family using the existing registry predicates:
team source evidence cannot be declared individual (relay leg lengths and hill
sizes do not weaken this gate). A canonical per-event `race_type` must match its
own retained-source predicate whenever that predicate can be evaluated.

Explicit callers select an **exact canonical key** when one is declared. Other
valid canonical events in a mixed context are excluded consistently, even if a
broad source predicate overlaps. Canonical keys are not silently aliased:
`Distance_Ms` and its technique-specific keys, or `Relay` and `Mixed_Relay`,
remain separate declared cohorts. Existing source spellings accepted by the
registry remain evidence aliases; they do not override canonical selection.
An explicit context with no agreeing events rejects before logging or loading.

Without a canonical key, explicit scoped contexts use their declared mode (or
caller route if no mode was supplied), must agree with the known source family,
and select only when mode and source predicate agree with execution. Default
and mixed contexts require per-event `event_mode` (`individual` or `team`) or a
canonical key. Missing/unknown/conflicting declarations reject; absence of
membership does not establish an individual event. The default comparator
selects **individual events only**; teams use explicit routes. Batch/sport
orchestration can retain a legitimate mixed context, validating every field
before logging, then selecting separate route cohorts.

Partial predicates use three-valued evidence semantics. An absent column is
unknown, not an ordinary retained `NA`: `TRUE | unknown` remains true,
`FALSE & unknown` remains false, and unresolved expressions remain unknown.
Missing operands to `is.na` and `%in%` stay unknown; they do not manufacture a
positive result. Explicit retained `NA` values retain the registry's existing
semantics (for example its explicit start-mode handling). Unsupported future
predicate operations reject rather than bypassing the evidence gate.

Evaluated events require a determinate positive match for their execution route
and determinate family agreement. Individual evaluation cannot proceed while
team-source predicates remain unresolved. Actual evaluation/backtest entry points
require an explicit sport; it cannot be omitted to disable registry checks. The
quick default wrapper forwards its sport and gender to evaluation. Default individual evaluation also
requires at least one determinate individual-route match. An unknown expression
is never accepted merely because it is not false. Decisive partial team evidence
still triggers the full ordered membership/features gate. Missing optional
columns are allowed when the remaining source evidence proves the required
agreement; no universal all-columns requirement is imposed. Coherent out-of-scope
mixed events remain excluded from execution, without erasing decisive contrary
evidence.

Route declarations and relevant source metadata must be constant within an
event. Complete ordered membership, digest, retained-feature and cutoff checks
apply to team fields before public caller side effects. All three backtest entry
points enforce the resolved selected route before inference or history IO.
The adapter must bind route/source declarations to retained event evidence;
these checks do not independently authenticate that evidence. Historical events
whose declarations contradict retained source semantics are unavailable until
reviewed rather than being scored with a weaker fallback.

It also contains `rosters` and `rating_state_provenance`. Parameter search sees
selection events only. Calibration is evaluated separately; current code does
not fit a new probability calibrator. Final and default comparison use the test
window. Repeated researcher access to test results is not controlled by this R
API: freeze/register the candidate and restrict final access externally. A
corrected score alone does not make a candidate eligible for acceptance.

Each retained roster row requires:

- `event_id`, canonical `athlete_id`, `source_athlete_id`, `source_namespace`,
  `source_event_id`, `stage = "final"`, `target`, `Date`, and `Sex`.
- UTC `observed_at` and frozen `information_cutoff_at`, plus `source_sha256`,
  `event_scope_sha256`, `roster_sha256`, `retention_receipt_id`, and externally
  reviewed `retention_verified = TRUE`. Stage selection also requires `Season`.
- For teams: ordered `MemberIDs` or contiguous numbered `Member_1_ID`, etc.,
  and `membership_source_sha256`. Retained rating features additionally require
  `feature_available_at` and `feature_snapshot_sha256`.
- A same-day cutoff additionally requires `actual_start_at`,
  `actual_start_verified`, `actual_start_evidence_sha256`, and
  `schedule_evidence_sha256`. The cutoff must precede actual start. Do not move
  the frozen cutoff later when adjudicating start evidence.

An upstream reviewed adapter must construct lossless event identity and bind
those hashes to actual retained artifacts. Sport/date/gender is not an event
key. The R gates check internal shape, consistency, chronology, and supplied
attestations; they do **not** authenticate hashes/receipts/TRUE flags or decide
independent retention. Synthetic test receipts are fixtures, ineligible for real
evaluation. A producer-generated clock/export with null independent retention
cannot supply the required external attestation.

Historical events lacking retained pre-race fields (or ordered team membership,
cutoff, and evidence) now fail and are unavailable. Do not reconstruct their
fields from classified results. All attempted eligible events must be retained
in the external evaluation ledger; never report just the successful intersection.

`rating_state_provenance$status` must be `supplied_historical_uncertified` or
`prefix_verified`. The latter requires a SHA256 `receipt_sha256` and
`independently_reviewed = TRUE` from separate reviewed generation evidence. The
legacy global maximum season-entry dependency in K means row filtering alone
cannot certify historical Elo. No rating rebuild or new K policy is included.

Event dates and source availability are independent history constraints. The
conservative date-only path excludes the cutoff calendar day and cannot prove
historical observation timing. Eligible result availability predating its event
date rejects; availability at/after cutoff is unavailable. Training uses its
separate endpoint; inference can use legitimate later pre-event history without
refitting on it. Population fallback never reads current/future outcomes.

## Identity and outcomes

Native positive, finite, exact integer/double IDs through `2^53 - 1` use full
decimal keys at both query and history boundaries. Character IDs are opaque:
leading zeros, scientific-looking text, and namespaces remain distinct. Factors
use labels. Logical, matrix, list, array, unsafe numeric, and multi-value
numbered member cells reject. Membership is ordered and nonempty; no implicit
crosswalk, lossy numeric coercion, deduplication, or member dropping is allowed.
If a source already erased leading zeros, this API cannot recover them.

Predictions and outcomes join on event plus athlete. Every retained entrant
stays in the denominator. Explicit DNS/DNF/DSQ with nonpositive or missing Place
receive zero targets; classified positive places define top-k targets. Unknown
outcomes and contradictory positive-place/nonfinish states reject. Unforecast
positive outcomes, duplicate keys, missing locked outcomes, and invalid
probabilities reject. Do not recode absent results as DNS.

Brier, binary log loss, and ECE consume the same validated targets. Optimizer
aggregates preserve pooled-entry weighting across events, with existing top-k
and composite weights. This differs from the immutable public diagnostic's
per-entry mean then event mean. Neither is interchangeable with proposed
registration sum-form Brier. No calibration/ranking/probability improvement is
claimed by the correction tests.

## Returned reports and research files

Team predictions carry `team_member_count`,
`team_prev_points_weighted_count` (usable history),
`team_missing_history_count`, and exact ordered `team_missing_history_ids`.
`backtest_team_race` also returns keyed `feature_coverage` rows and explicit
`feature_coverage_status`. These are reporting metadata, excluded from every
model predictor allowlist. No-history members remain part of the roster.

`calculate_all_metrics()` returns `feature_coverage` by event with counts of
member **appearances per event/team**, not unique people across events. Legacy
inputs without metadata are `not_recorded`, with totals `NULL`, rather than zero
missing members. Individual-method outputs mark team coverage not applicable.
Coverage metadata does not change target construction, scores, fits, or simulations.

`evaluate_params()` additionally retains `forecast_reports`: event identity,
race metadata, final prediction rows, coverage status/rows, cutoff, roster hash,
and caller retention receipt ID. Whole reports survive `save_results()` RDS
serialization. These research records are not retained production forecast
snapshots or independent timing evidence.

`save_results(results, sport, gender, filename = NULL, output_dir = RESULTS_DIR)`
adds an optional directory while preserving prior positional arguments.
`run_full_optimization(..., evaluation_contexts = NULL, output_dir = RESULTS_DIR)`
requires contexts keyed as `sport_gender`, saves only research results, and no
longer merges old RDS cohorts or generates production `sport_params.R`.
`optimize_event_and_update_sport_params()` is retired: its existing signature
always rejects before IO. Other legacy saved-result aggregation/generation
utilities remain separate manual release utilities and are excluded from this
evaluator's acceptance contract. No old RDS was adopted during integration.

## Reproduce bounded checks

From the repository root, run:

```bash
bash tests/optimizer/run_bounded_tests.sh
```

Requirements: R (tested 4.5.1), dplyr, lubridate, mgcv, foreach, doParallel, and
logger. Tested package versions respectively: 1.1.4, 1.9.4, 1.9-3, 1.5.2,
1.0.17, and 0.4.0. The tests use tiny synthetic data and deterministic doubles at
fit/simulation/IO boundaries. They include the 213 reviewed cases, actual
current-main evaluator/report/caller integration, explicit-source parity, and
11 tasks on two real PSOCK workers plus whole-grid failure/cleanup. They do not
fit a model, run Monte Carlo, optimize real parameters, load production data, or
publish. Production workload cost and full upstream adapter behavior remain
unverified. Source integration requires independent review before release.
