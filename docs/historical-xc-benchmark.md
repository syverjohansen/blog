# Historical XC component development diagnostic

This is a separate **conditional-on-observed-field retrospective diagnostic**.
It does not relax the retained-roster/prospective acceptance contract or enable the
synthetic Model Lab's disabled real backend. No missing future startlist or
independent retention receipt blocks this development protocol.

The first declared event is men’s Trondheim December7,2025,10km F/MS0, World Cup,
accepted season2026/race6. All111 recorded classified result identities are the
inference cohort, including sparse-history athletes. Their places are separate
scoring labels. The field is not an official acquired startlist or a claim about
all starters: unrecorded DNS/DNF/DSQ and participation are outside this estimand.
No competitive-entry filter, complete-history subset or source-ID invention is
used. No operational pre-race timing claim follows from the result field.

## Source and temporal boundaries

`internal/historical_benchmark/trondheim-development.json` freezes exact source,
parameter and accepted-history hashes, one event, both arms, seed20261201 and
N1000. The driver loads only actual production function declarations and literal
constants: automatic BIC subset selection, positive-coefficient filter, REML GAM,
athlete distribution and rank simulation. It never sources the production
script's top-level preparation/training/publishing flow or an old RDS.

All predictors/history have Date strictly before December7; all same-date races
are excluded. Training-row previous points use an exact exponentially weighted
mean of strictly earlier-date matching history, updating after an entire date
batch. No current-row/same-date points enter that lag. This explicit diagnostic
repair differs from the production helper's row-order lag on same-date rows.
Historical training places define historical targets and prior-history scores;
heldout places/points/status and post-race Elo columns never enter predictors.
The R request contains observed identity IDs only, not heldout labels or heldout
ratings. Future rows cannot set season maxima, normalizers or lag state.

Lag state is computed from the allowed full prefix before the existing11-season
filter. Pre-race Pelo percentage normalizers use each allowed historical observed
race field. Inference uses the most recent allowed transformed historical row,
as production does, with the allowed-prefix point median fallback if that row or
prediction is unusable. Sparse/new entrants remain in the full field; all fallback
counts and IDs are retained privately, with aggregate public coverage counts.

Period labels use the production season-max formula calculated from the strictly
preceding event prefix, separately from full-vintage labels. Current event period
uses the same prefix season maximum (here1). This is a declared retrospective
causal-time reconstruction, not a claim of original production parity. Event
metadata/elevation come from the supplied accepted vintage; their independent
historical availability is not established. Missing historical altitude maps to
low, following production's handling. No new period/altitude model is adopted.

**Supplied historical Pelo/K generation remains uncertified.** It is shared
across both arms and can affect all field probabilities through GAM fills. Shared
fills or complete-history athletes do not remove full-field rating dependence.
The current fixed parameter file says Generated2026-03-20, later than this event.
It may contain later tuning information. It is fixed/shared here with no NEW
hyperparameter selection; it is not ex-ante parameter provenance. Thus this is a
**current-configuration retrospective component diagnostic**, not fully causal
out-of-sample accuracy or an exact historical production replay.

Feature selection and coefficient fitting occur automatically using only earlier
training rows. No manual feature weights are selected. One learned fit is reused
across both arms, as are every stochastic GAM fill and base distribution. The
first arm retains the source's extra period/altitude mean adjustments; the second
sets the final mean to clipped unadjusted mean only. Raw SD, history/fill counts,
fit, parameters, field and random stream stay identical. There is no grid search,
new learned calibrator or third arm. Calibration is identity. Learned coefficients,
actual training rows and RDS content must stay private/encrypted.

The later Jan–Mar2026 window is marked reserved/not evaluated by this runner,
**not cryptographically sealed**. This development result cannot choose a
production model. Future valid comparison needs either defensibly frozen
pre-event parameters or training/selection of every learned parameter on prior
windows, separate calibration/final testing and independent review.

## Commands and one-shot execution

Install dplyr/mgcv/leaps/jsonlite in R. Preparation and Python tests do not fit:

```bash
python3 -m pipelines.historical_xc_benchmark prepare \
  --manifest internal/historical_benchmark/trondheim-development.json \
  --history /path/to/pinned/men_chrono.csv \
  --elevation /path/to/pinned/elevation.csv \
  --output /private/tmp/new-private-development-work
python3 -m unittest discover -s tests -p 'test_historical_xc_benchmark.py' -v
```

After explicit authorization for a bounded real-data development smoke:

```bash
python3 -m pipelines.historical_xc_benchmark development-smoke \
  --work /private/tmp/new-private-development-work
```

**Do not rerun the completed real fit without a new authorization.** The workdir
has a one-shot reservation; changed prepared files or source hashes reject. It
contains actual private rows, labels, model/coefficient outputs and logs; never
commit or publish it. Retain it locally under0700 and seal artifacts using the
existing reviewed capture crypto helper. Public result.json is aggregates only,
with no training rows or coefficients. There is no production write or upload.

The actual authorized smoke runs one R process with single-thread environment,
20minute parent wall limit and a supported1200second CPU limit. macOS rejected
address-space RLIMIT_AS before R exec (zero fit/draws). The corrected guard uses
process-tree RSS sampling every0.1seconds and process-group termination at4GiB;
this is **monitored RSS, not an address-space hard limit**, and is subject to
sampling overshoot. Tiny no-R children verify timeout/memory termination before
the actual fit. Resource receipt records the actual observed peak, bounds,
termination reason and CPU support. No daemon/system/sudo changes are required.

## Metrics and limits

Saved raw rank counts/N define win and podium probabilities. Brier is the mean
squared binary error across all111 observed entries, range0..1. Binary log loss
averages all entries, clipping probabilities at1e-7 for numerical reporting.
Both are lower-is-better; no new RPS rule or sum-form Brier is substituted.
Calibration is descriptive fixed10-bin ECE, not fitted recalibration. Ranking is
pairwise mean-score concordance among unequal classified places, forecast ties
worth0.5. Pairs are dependent and are not independent sample-size evidence.

One event supplies no defensible event-level confidence interval or adoption
claim. N1000 also entails Monte Carlo noise; a single probability has at most
~1.58percentage-point binomial SE, which is not a bound on the paired metric
uncertainty. Differences, subgroup effects and power need multiple chronological
development events and an untouched later test after the design is frozen.

The first actual smoke is retained in the independent evaluation artifact packet,
not embedded in website/Model Zone data. Source review and this mechanics result
are separate from model adoption or prospective readiness. No publication,
registration/margin/metric/K policy change or model-weight UI is included.
