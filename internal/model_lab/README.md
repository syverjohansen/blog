# Internal Model Lab — minimal synthetic runner

This is an **internal developer tool**, not a website, public Testing Zone,
weight slider, or production publisher. The only implemented experiment compares
men's XC freestyle interval-distance individual forecasts with the source's
extra gated period/elevation mean additions versus zero extra additions.
Automatically fitted features/coefficients, data, split boundaries, settings,
participant order and seed policy are identical between arms. Conditions may
still enter automatically selected features: the second arm does not mean
“ignore all conditions.”

## Commands

From the blog repository root, using a new output directory outside source/public
surfaces (temporary directories or internal `evaluation/` / `research/` trees):

```bash
python3 -m pipelines.model_lab plan --output /tmp/model-lab-plan-unique
python3 -m pipelines.model_lab fixture --output /tmp/model-lab-fixture-unique
python3 -m unittest discover -s tests/model_lab -p 'test_*.py' -v
python3 -m unittest discover -s tests -p 'test_model_lab_contract.py' -v
```

Fixture execution requires R4.5.1 (tested), dplyr, mgcv, leaps and jsonlite, plus
Python3.12 (configured CI; local Python3.14.7 tested). No Python dependency install is
needed. Two small actual GAM fits run on 96 generated synthetic rows, followed
by three eight-entrant events per arm at 64 joint-rank simulations. R fit calls
typically take milliseconds here; the fixture is not a production benchmark.
The dedicated CI job requires these packages and all integration tests without
skips. General Python discovery runs the fast contract tests only; the R suite
is intentionally in its own non-package directory/job.

The source object in `experiment.json` must be present for integrity verification:
`git fetch --no-tags --depth=1 origin <source_revision>` if using a shallow clone.
No script downloads athlete data or invokes hosted prediction workflows.

## Implemented, with actual production declarations

`pipelines/model_lab_adapter.R` parses the exact pinned
`content/post/cross-country/drafts/race-picks-simulation.R` and loads only a named
function allowlist plus literal data declarations (`race_types`, points curve,
GAM-sample count and thresholds). It similarly loads the literal `SPORT_PARAMS`
and `get_sport_params` declarations. It never sources either top-level script,
reads `.env`, writes production logs, runs their top-level fits, or loads old RDS
optimization results. A top-level file-write poison regression verifies this.
Python verifies source/config and adapter/runner integrity around every call.
R runs with `--vanilla` and one BLAS/OpenMP thread; source/config Git blobs,
package versions, RNG kind and thread environment are retained.

The actual `get_sport_params`, production previous-points/percentage preparation,
`train_points_gam` (BIC regsubsets → positive-coefficient filtering → REML GAM),
`build_athlete_distribution` and `simulate_race_positions` execute unchanged.
Each arm independently trains from the same permitted training rows and fit
seed. Selected features and fitted coefficients must match; neither is supplied
in the manifest. Simulation observer hooks capture actual raw counts and RNG
state without additional draws. Identical pre-ablation distributions and
simulation-start RNG states are checked. The candidate changes only the explicit
condition mean contribution/related reporting fields and reapplies the source's
0–100 mean bound; SD, histories, GAM fill and remaining fields stay equal.

The first `selection` receipt records actual source configuration lookup with
**fixed shared settings, no new hyperparameter search**. Automatic feature
selection occurs inside each fit. Calibration is explicitly frozen identity,
not an undisclosed calibrator fit. The selection/calibration/final event scores
exercise disjoint synthetic roles but do not choose/adopt a model. All three
roles are synthetic fixtures, not historical or prospective validation results.

Training uses only its training window and source label-availability cutoff;
fixture inference reuses the frozen training history, validated separately
against each pre-event cutoff, plus retained as-of condition features. A real
online/post-training history materializer is not implemented. The fixture supplies `Period`/altitude as explicit synthetic feature
state. It does not reuse the production full-season period relabeling to claim
causal availability. All current outcomes stay outside R fit/predict requests.
Imputation/real source materialization and causal feature/rating-state adapters
are **not** operationally certified by this finite synthetic input demonstration.

## Receipts, ledger and metrics

Every execution writes an immutable experiment, input hashes, fixture evidence,
source/adapter/runner hashes, distinct stage request/response transcripts,
parameter-selection receipts, training split/label-availability receipts,
automatically selected feature/coefficients hashes, newly fitted RDS artifacts,
identity-calibration receipts, final raw counts/probabilities and a hash manifest.
No stage output can overwrite another. Model bytes, fit transcript, learned
metadata, source/config and training rowset must agree before prediction.

`attempts.jsonl` appends before each stage, terminates failed/aborted stages, and
keeps all six frozen event×arm cells even on preflight/adapter failure. Cohort,
input/source/model hash, stage overlap, availability, retention, status and joint
count failures block the scope; no successful-only subset becomes accepted
metrics. Outputs must use a new directory and cannot enter repository
`content/`, `data/`, `static/` or other source/publication trees.

`report.json` contains paired event metrics and separate per-role summaries:
entry-mean binary win/podium Brier and log loss (eps1e-7), fixed-decile ECE,
classified-pair ranking error by podium probability (forecast ties half error),
entrant/target/ranking coverage, and fit/inference latency. Summaries are equal
event means, **not optimizer pooled-entry scores**; log loss includes negative
entrants and is not diagnostic winner-only log score. DNS/DNF/DSQ stay as known
zero targets; unresolved outcomes fail, without survivor renormalization or fake
finish ranks. Positive classified places can resolve an unknown status string;
unknown-status and unresolved counts are distinct. One synthetic event per role
has no uncertainty interval or predictive/power claim.

## Real execution stays disabled

```bash
python3 -m pipelines.model_lab real --registration /path/to/registration.json
```

This rejects: there are no independently approved registrations in the
source-owned `approved_registrations.json`. A caller's `approved: true`, invented
hash or caller-controlled trust key cannot authorize execution. Even a hash in
that registry is necessary **but insufficient** in this version: the real backend
still rejects unconditionally until reviewed implementation supplies all missing
adapters. The registry is a future source-review control, not implemented
cryptographic receipt authentication. No flag enables real fits here.

Outstanding adapters/gates: independently reviewed registration and input-vintage
bindings; authentic retained field/start/availability receipts; prefix-generated
rating/feature state or an explicitly scoped noncausal sensitivity design;
separate real fit/tuning/calibration/final-access receipts; a complete real event
registry; prespecified subgroup/block uncertainty, power and latency/coverage
thresholds. Supplied accepted Elo/K and current parameter-generation chronology
remain uncertified. Current parameters are used only as pinned shared source
settings in fixtures; no claim that they were selected in synthetic past windows.
The MODEL-LAB-01 proposed numeric margins remain unapproved.

Any future first real trial must preregister the same narrow ablation and freeze
other axes. No automatic adoption follows from a score. A shipped structural
configuration/fitted-artifact version would need E's independent review,
user-controlled release and retained prior version for rollback. Only an approved
shipped-model explanation with exact validated evaluation binding may feed public
Model Zone. This PR creates no public summary, page, route, navigation, parameter
publication, or deployment mechanism.

The dedicated fixture CI checks the declared PR head rather than GitHub's merge preview. An advancing main may change production declarations; the fixture does not rebind its pinned experiment automatically. A port to changed production code requires a reviewed manifest/source-pin update and fresh fixture evidence.
