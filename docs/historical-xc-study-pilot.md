# Multi-event historical development PILOT proposal — no execution release

Six later races are **not an accuracy/adoption study or adequate-power claim**.
They are a small development pilot to exercise chronological settings selection,
measure paired variability/gate frequency and expose coverage failures. The
broader user goal remains a larger chronological evaluation. No real settings
learning, fit, draw or batching is authorized by this PR. Root and E must review
the frozen proposal and then separately release computation. Jan–Mar2026 remains
unscored by this runner and is not presently a sealed holdout.

## Frozen event proposal

All twelve official FIS selected competition labels were verified as men's WC
interval-start free, without pursuit/qualification/mass start. Source race IDs
and exact accepted composite keys are in `study-proposal.json`. Field counts are
recorded classified results, not startlists/all starters or participation/DNS
coverage. Inclusion uses date/format/cohort data quality, not model scores.

| Role | Date | Accepted venue | Distance | FIS race ID | Recorded field |
| --- | --- | --- | ---: | ---: | ---: |
| Settings selection | 2021-12-12 | Davos | 15km | 39179 | 104 |
| Settings selection | 2022-03-12 | Falun | 15km | 39240 | 75 |
| Settings selection | 2022-12-02 | Lillehammer | 10km | 41544 | 79 |
| Settings selection | 2022-12-18 | Davos | 20km | 41563 | 59 |
| Settings selection | 2023-01-27 | Morez / Les Rousses | 10km | 41595 | 69 |
| Settings selection | 2023-02-04 | Toblach | 10km | 41607 | 81 |
| Later development pilot | 2024-12-06 | Lillehammer | 10km | 46742 | 87 |
| Later development pilot | 2025-01-17 | Morez / Les Rousses | 10km | 46796 | 57 |
| Later development pilot | 2025-02-02 | Cogne | 10km | 48547 | 86 |
| Later development pilot | 2025-03-16 | Holmenkollen / Oslo | 10km | 46829 | 82 |
| Later development pilot | 2025-12-07 | Trondheim | 10km | 49473 | 111 |
| Later development pilot | 2025-12-14 | Davos | 10km | 49489 | 122 |

Selection uses the latest six verified nonpursuit WC interval events through
February4,2023. Later pilot dates are the latest six such WC events before2026.
Tour/championships are excluded, not chosen by performance. The older selection
pool includes15/20km because those share production `Distance_F_Ind`; it is not
artificially limited to10km. Later dates happen to be10km. There is no production
distance predictor, so distance/era/domain shift must be reported. The same
source placing-point map is applied to all eras; it is not historical awarded WC
points and does not solve field strength. Historical training pools retain the
source route semantics, which may include historical F/MS0 pursuit rows; only
the selected evaluation/selection event formats are independently verified.

Trondheim was already examined in the one-race smoke. It is explicitly **seen
pilot development**, never counted as unseen confirmatory evidence. Knowledge
of historical sports outcomes also prevents an unqualified claim that these are
human-blind tests. No error/metric feedback from these six dates selects settings.

## Earlier-only learning recipe and four candidate vectors

`study_candidates` constructs exactly four settings:

| Candidate | History H | History half-life | Decay lambda |
| --- | ---: | ---: | --- |
| H10_half180 | 10 | 180 days | log(2)/180 |
| H10_half730 | 10 | 730 days | log(2)/730 |
| H24_half180 | 24 | 180 days | log(2)/180 |
| H24_half730 | 24 | 730 days | log(2)/730 |

Preprocessing decay is separately learned before the FIRST settings-selection
race (exclusive December12,2021): half-lives90/180/365/730/1460 days, ranked by
one-step **point MSE** over training targets from December12,2019 onward. Each
prediction uses strictly earlier-date history, excluding the row itself and all
same-date labels. Ties select ascending half-life. This is predictor-preparation
point loss, distinct from the downstream probability objective. No actual-data
selection has run; the helper is tested only with synthetic point rows.

Shared, explicitly reconstructed structural settings: GAM-fill factor1 (median
history weight per pseudo-observation, without extra attenuation); simulator SD
scale1, minimum5, maximum100; source N_GAM_SAMPLES0, intrinsic weighted-SD floor5,
source clipping/tie mechanics, t-test gate/sample threshold and placing target
remain unchanged. These are predeclared design choices for review, **not** the
post-event optimized production vector, original historical production, a proved
uncertainty fix or adopted defaults. No feature coefficient is manually chosen.

Actual-source no-fit tests show constant-history empirical SD0 is floored to5;
the valid bounded-score population-weighted case can reach50; an invalid-history
fallback can return90. Thus floor5 DOES clip and50 is not a universal bound.
Upper100 is a safety policy, not asserted mathematical redundancy. Raw history
SD and fitted GAM residual SD still depend on permitted data.

For each of six selection dates, one automatic production BIC/positive-filter/
REML fit uses only its preceding history. Cache that fit across the four candidate
vectors: no fourfold refitting. All24 candidate×event cells must retain the same
frozen field/order and cached fit hash; missing or failed cells cannot be silently
dropped. Select by equal-event **podium Brier entry mean**, with win Brier entry
mean and candidate ID as deterministic ties. Those existing proper-loss
normalizations are preserved; this proposed objective is not an adopted metric
or shipping rule. No rank/selection feedback from the later pilot is permitted.

Freeze both preparation decay and selected full distribution setting before
February5,2023. Automatically refit features and coefficients at each later pilot
origin, using only preceding rows. Earlier pilot results may enter a subsequent
rolling-origin training prefix, but never reselect global settings. No learned
calibrator is used; calibration is identity. Within each later event, share the
fit, settings, full field, cached GAM fills, raw SD/history state and RNG between
current-extra-mean and no-extra-mean. No third arm, feature slider or new K rule.

Seed base20261202: SHA256(base|date|phase|identity), first32bits modulo(2^31-1).
Fit/simulation phase seeds are materialized. Per-ID fill seeds preserve namespace
and leading zeros; reset before source component construction. Build once for
both arms; the same simulation seed applies to settings comparisons and arms.

## Implemented no-fit path versus next adapter work

```bash
python3 -m pipelines.historical_xc_benchmark study-plan \
  --proposal internal/historical_benchmark/study-proposal.json \
  --history /path/to/pinned/men_chrono.csv \
  --output /private/tmp/new-study-plan
python3 -m unittest discover -s tests -p 'test_historical_study_plan.py' -v
```

The SAME merged215 module now materializes twelve exact field/preceding-rowset
hashes/counts, role/label boundaries, source metadata and deterministic settings/
RNG/budget definitions. It also builds a broader no-score historical route
inventory. Tests use synthetic settings-selection metrics/points only and reject
future labels, changed fields/fits, incomplete grids, pursuit behind F/MS0 and
self-enabled execution. Complete learned-setting receipts are required to
validate a future pilot event. No current `sport_params.R` tuned values are read
for these helpers/planning.

The existing R driver remains deliberately one-event DEVELOPMENT only. Before
any authorized batch run it must accept the validated training-only preparation
receipt and COMPLETE six-setting distribution vector, cache selection fits, build
per-ID seeded components and retain all24+12 attempts. No fallback to current
post-event `get_sport_params` values is allowed. This is a concrete implementation
plan/interface with executable metadata/selection checks, not an operational
batch-backend claim. The older one-race path's settings remain documented as
post-event/current-configuration; it is not newly called valid OOS.

## Bounded proposed budget — not a measured runtime prediction

12 actual GAM fits maximum (6 selection +6 later rolling pilot),24 baseline-only
selection simulator calls +12 later arm calls, N1000 each. One R child and one
thread at a time,20minute child wall/CPU where supported,60minute TOTAL cap,
4GiB process-tree RSS monitoring/termination every0.1seconds. Monitored RSS is not
an address-space hard cap. Exact source/policy/rowset hashes accompany every
attempt; failed coverage cannot be rescued with a successful-event intersection.
The observed prior single smoke2.435seconds/~460MiB is only a measured anchor,
not an extrapolated promise. No jobs have run against this budget.

## Pilot versus the larger accuracy question

The no-fit inventory spans all available pre2026 WC men F/MS0 nonsprint route
candidates, with dates/distances/venues/ISO-weekend blocks/field/status/duplicate
counts. Twelve are officially verified interval/nonpursuit here; Ruka November27,2022 is explicitly verified pursuit and excluded despite F/MS0 metadata. Other
metadata-only candidates may include pursuit or miscoded formats. These counts
are **not eligible accuracy-sample counts** and no exhaustive fetch/model scoring
is performed. Broad historical coverage is available for a later score-independent
eligibility audit; this small pilot is not the final study.

Retain every paired event Brier/log/ECE/rank delta plus gate-firing counts,
complete/sparse-history proportions, median fallbacks and field coverage. The
original event changed only3period bumps: many events may have no activated
gates and exactly identical arms. Main analysis includes such zero-effect events;
active-gate subgroups are descriptive, not a posthoc preferred cohort.

For pilot variability, use2000 paired ISO-weekend-block bootstrap resamples;
with only six later blocks and repeated athletes this is unstable descriptive
exploration, not a reliable CI, adequate-power or adoption guarantee. Proper-loss
and rank trade-offs remain visible. Do not treat athletes or ranking pairs as
independent sample units, or mistake Monte Carlo SE for event/generalization
uncertainty.

Before a larger decision study, freeze eligible events by format/data coverage,
rolling training/selection rules and settings search; choose an effect worth
shipping WITHOUT later error feedback; estimate a range of paired weekend-level
variances/dependence from the pilot and justified historical evidence; then
calculate required events/blocks and subgroup/gate-frequency coverage. No magic
N is nominated. If feasible, lock a genuinely reserved later scoring window and
its access/exposure receipt before model/design selection. Jan–Mar2026 remains
unscored/not sealed now; exposure and eligibility must be adjudicated before it
can become that window. Otherwise choose a different reserved window before
inspection. Report inconclusive results when power/coverage is inadequate.

Supplied historical rating/K vintage stays uncertified despite earlier-only
settings learning. No silent rating rebuild or causality claim is introduced.
The original broad chronological evaluation goal remains open; neither six pilot
races nor the combined twelve selection/pilot events establishes accuracy or
supports production adoption.

## Receipt correction: v2 evidence-bound API

The reviewed v1 membership/date check could accept a nonwinning registered vector
or preparation half-life. V2 intentionally rejects those partial legacy
receipts/plans. There are no operational batch callers; the tests and future
adapter interface are migrated together. Statistical recipe, grid, event roles,
objectives, structural settings, production R and sport parameters are unchanged.

`study-plan` now emits a versioned plan ID/content digest bound to the complete
canonical proposal, source/history, parameter-policy and RNG identities. It
hashes the exact earlier preparation input projection/count/window and each
selection event's recorded label values as well as ordered field/prefix identity.
This materialization only constructs hashes/counts: no real loss calculation,
settings learning, fitting or draws. No private training rows are exported.

`learn_preparation_decay(rows, proposal, metadata)` requires that frozen plan and
exact learner-input rowset. Its closed v2 receipt retains all five losses, error
sums/counts, objective, label window, training rowset, proposal/plan IDs and digest.
Validation checks full coverage, finite nonnegative losses, sum/count agreement,
and recomputes the minimum-MSE/ascending-half-life winner. Retagging a different
half-life or stripping evidence is rejected.

`select_study_candidate(metrics, proposal, metadata, preparation_receipt,
selection_evidence)` requires six external fit receipts and24 forecast receipts,
not merely repeated arbitrary fit hashes in a metric table. Those closed indexed
receipts bind source/history/prefix/preparation/policy/field/label/fit identities,
registered seeds and output hashes. Complete24-cell metrics must agree with that
retained evidence. The learned setting retains the entire cell ledger and
recomputed summaries/winner, with plan/proposal/preparation/evidence digests.

`validate_study_settings_for_event(receipt, date, proposal, preparation_receipt,
metadata=..., selection_evidence=...)` requires the external frozen plan/evidence
again, revalidates the complete preparation chain, reruns deterministic selection
from the retained cells and requires exact receipt equality. Changed registered
winners, scores, source/history/seed/proposal, plan, missing schema/version/
authority, contradictory evidence and unregistered event/role are rejected.
Positive genuine-learned and deterministic tie roundtrips remain valid.

Digests verify **content consistency, not independent authenticity**. No signature,
trusted timestamp, actual model execution or approved status is inferred. The
future executor must verify referenced private model/forecast/label artifact
bytes and use the reviewed frozen plan; these self-contained consistency helpers
do not establish those external facts or release compute. All receipt types
retain execution_authority=false. Batch execution, actual-data learning and
computation remain unimplemented/unreleased pending separate root/E decisions.

## Batch source implementation follow-up

The subsequent [internal batch adapter](historical-xc-study-batch.md) implements
the previously missing cache/settings-injection stages using this same frozen
recipe and v2 receipts. It still requires separate review/merge and a fresh manual
compute release; the planner's pending/disabled fields remain historical design
metadata, not execution authority. No pilot data computation is implied.
