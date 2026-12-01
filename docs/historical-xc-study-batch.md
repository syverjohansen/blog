# Internal historical pilot batch adapter

This extends the merged215 diagnostic and merged216 frozen planner. It does not
change `study-proposal.json`, production declarations, metrics, settings domains,
calibration or rating policy. It is a **six-race DEVELOPMENT PILOT**, not an
accuracy/adoption study. Trondheim is already seen; Jan–Mar2026 is unscored and
not sealed. There is no website, workflow, public tuning UI or automatic model
promotion. The separate strict Model Lab real backend remains disabled.

## Default: no-fit planning

Run from the reviewed blog checkout with dependencies from
`pipelines/requirements-integration.txt` and `requirements-model-capture.txt`.
R stages additionally need R, dplyr, mgcv, leaps and jsonlite.

```bash
python -m pipelines.historical_xc_batch plan \
  --plan /path/to/merged216-frozen-v2/plan.json \
  --history /path/to/pinned/men_chrono.csv \
  --elevation /path/to/pinned/elevation.csv \
  --run-id historical-pilot-UNRELEASED \
  --output /private/tmp/new-private-pilot-inputs
```

This reads metadata and hashes only: zero preparation-loss learning, GAM fits or
simulator draws. It independently rematerializes the complete frozen plan from
source/history bytes and compares the result, checks event elevation metadata,
and binds plan/proposal/history/elevation and actual runtime file hashes. Outputs
are outside the source/site repository, in a new0700 directory; input JSON is
read-only. Large history files are referenced and verified, not copied. No
original retained-roster/prospective eligibility requirement is relaxed: this
is the separately authorized conditional-on-recorded-classified-field track.

The production declaration hash remains the frozen hash in the proposal because
that file is unchanged. The Python batch/legacy helper, changed R adapter, crypto
and evidence helper have **separate actual runtime hashes**. The materialized Git
revision is checked on execution too. Rematerialize after a merge/revision change;
never relabel the edited adapter with an old file hash. Content hashes establish
consistency, not authentic execution, trusted timing or compute approval.

## Manual release and guards

**There is no real-data release file in the repository or this deliverable.**
Only after source review/user merge and a fresh root computation release:

```bash
python -m pipelines.historical_xc_batch execute \
  --work /private/tmp/new-private-pilot-inputs \
  --release /private/path/root-issued-release.json \
  --release-sha256 INDEPENDENTLY_SUPPLIED_EXACT_SHA256 \
  --recipient-public-key /private/path/existing-reviewed-public-recipient.pem \
  --public-output /private/tmp/new-local-review-packet
```

The release is a closed JSON document with schema
`nordicnumbers.manual-study-compute-release/v1`, exact `run_id`,
`inputs_file_sha256`, `plan_sha256`, `proposal_sha256`, `runtime_sha256`, `budget`,
`purpose: one_conditional_field_development_pilot_no_adoption` and
`retry_policy: none`. Its expected byte digest is a separate explicit manual
input. A boolean such as `approved:true`, stale receipt, changed runtime/input,
missing release or mismatched digest cannot enable execution. This is an
out-of-band human release interface, **not** a signature/authentication system;
self-generating a matching document is not independent authorization.

The execute supervisor guards the entire Python/R worker process tree:3600s
wall cap,4GiB monitored RSS (not a hard address-space cap),0.1s polling. R children
also use the existing1200s wall/CPU-if-supported guard, same RSS threshold and
one-thread environment. One R child at a time; no retries. The direct real worker
requires the supervisor parent/session handshake. The low-level R-stage test API
can explicitly omit that handshake for tiny synthetic fixtures; it is not a
released real-data entry point. Process-group timeout/memory kill behavior is
covered by existing no-R guard regressions. Caps are not runtime estimates. The
prior actual one-event2.435s/~460MiB observation is not extrapolated.

Each launch first runs a minimal isolated Python bootstrap (no site hooks) in
the target PID. A private
pipe gates exec: the parent atomically publishes and verifies ownership, then
sends the exact versioned ACK and closes its pipe end. Only exact ACK+EOF before
the shared monotonic wall deadline allows exec. No worker/stage imports or target
code run before this commit; parent death/registration failure, cancellation,
missing/partial/extra/malformed ACK or expiry before ACK prevents target execution.
The registered PID/start identity survives exec. A missing inherited registration
fails closed instead of creating a detached ownership scope.

Nested guards retain separate sessions and share a private0700 launch registry.
Cancellation stops the owned tree to prevent new work, checks PID/start identities
before signalling across sessions, waits/reaps the direct child, and confirms no
active registered/observed descendants remain. Non-child descendants are reaped
by their parent/OS; any pending zombies are reported separately and cannot run.
The same cleanup runs after monitor exceptions, keyboard cancellation and a clean
parent exit with an active stage. An unrelated process is never a cleanup target.
If termination cannot be confirmed, private state is `termination_unverified`;
there is no terminal/public failure sealing or implied retry permission.

## Exact stages and artifacts

The recipe stays frozen: six earlier selection dates, six later pilot dates,
fourH10/24×half180/730 vectors, five preparation half-lives, source intrinsic SD
floor5, shared fill1/scale1/min5/max100, identity calibration,1000 simulations and
seed recipe from the proposal. These reconstructed settings are not original
historical production defaults or adopted uncertainty fixes.

1. Revalidate actual input bytes and the external v2 plan. Learn preparation
   decay only from the bound rows before2021-12-12; retain all five losses/counts,
   objective and deterministic winner in the existing v2 receipt.
2. At each selection date, prepare all strictly earlier-date rows with the same
   merged215 lag/normalizers/prefix-period reconstruction; retain the source's
   ten-season window. Current/same-date results cannot enter history, predictor
   state or maxima. All retained fields, including non-evaluation competitors,
   contribute to historical rating-channel normalization. A GAM fill does not
   eliminate that full-field Elo dependence.
3. Load only allowlisted actual production function/constant declarations. Fit
   source automatic BIC/positive-coefficient-filter/REML once per date, with no
   hand-picked features/weights or current `sport_params` fallback. Persist one
   immutable byte-hashed RDS plus prepared CSV, request, output/progress/resource
   receipts, prefix/fit seed/rowset/source bindings and actual fit sample count.
4. Reuse that same cache for four baseline configuration forecasts. Each child
   receives a complete vector and resets fill seeds per qualified source ID and
   the common simulation seed. All24 cells must succeed with the frozen whole
   observed field; no refits per vector, restricted field or successful subset.
5. Recompute the existing equal-event podium Brier-entry-mean objective, then
   win Brier and ID ties. Retain full external v2 selection evidence and lock the
   winner before the first pilot fit. Verify actual model/prepared/request/output
   bytes, preparation losses and forecast-count scores; receipt self-hashes alone
   do not pass. Revalidate the full deterministic receipt before pilot events.
6. At each later origin, refit source features/coefficients only on that prefix
   using the locked settings. Build components/fills once; remove only the extra
   mean adjustment in the other arm. Assert identical cached fit, base mean/raw
   SD/history counts/fill arrays and RNG states before/after both simulations.
   Earlier pilot outcomes may enter later training prefixes, never settings
   reselection. No fitted calibrator or new K rule is introduced.

Budget: **12 actual GAM fits,24 selection simulator calls,12 pilot simulator
calls**. Pilot arms share six forecast-stage dispatches, so the R process count
is12 fit +24 selection +6 paired forecast =42. Progress receipts distinguish
actual execution state from parent validation status; if a second arm fails,
the first can remain execution-completed while the event validation fails.
The50-cell ledger includes preparation, selection lock,12fits and36simulations.
Pending/unverified/failed cells are preserved; partial failure, timeout or byte
mismatch yields null aggregate metrics and no unplanned retry.

The all-F R CSV inference trap is explicitly guarded: ID/date/technique/distance/
city retain character types (`F` cannot silently become logical `FALSE`).

## Saved verification, metrics and private retention

```bash
python -m pipelines.historical_xc_batch verify --work /private/tmp/completed-pilot
```

No R fits/draws/deserialization run in this verifier. It rechecks the source/input
and complete artifact index, reconstructs prefix inputs and preparation losses,
recomputes both settings winners and per-event scores from retained integer rank
counts. It checks all five threshold bounds/nesting/sums, probabilities, component
weighted means/population SD/floor, history/fill cardinality, declared applied SD,
cohort, settings, seeds, RNG/mean-only parity and the complete ledger. It compares
saved pilot events and aggregate/cluster resampling results, not just receipts.

Results retain paired per-event win/podium Brier **entry means**, binary log loss
with1e-7 clipping, ten fixed-bin ECE and classified-pair mean-rank accuracy from
merged215. Aggregate scores are equal-event means; differences are no-extra minus
current. Weekend-block percentile resampling is descriptive with only six races;
no power or shipping margin is certified. Fill/complete-history/fallback/missing
subgroups report counts/gate frequency and entry losses under the same full-field
probabilities, without renormalization. Empty subgroups are null, not zero loss.
Coverage and latency remain explicit. DNS/DNF/DSQ/unknown participation coverage
is not measured; any unknown/non-numeric row in a declared observed event rejects
that event/study, rather than silently dropping it.

Existing reviewed `model_capture_crypto.seal/recipient` encrypt the private tar
(training rows, RDS/coefficient-bearing models, raw counts, labels, requests and
logs); no new crypto, private-key read or plaintext fallback. Private work stays
0700 and originals remain in place; the encrypted packet is a separate new local
review directory. The closed summary projects aggregate metrics/status/provenance
only, with no IDs/raw rows/features/coefs/count arrays. Independent retention and
causal rating certification remain null/false. Nothing publishes or ingests this
packet into Model Zone. On failure the same retention path preserves the ledger
and partial private evidence; sealing failure leaves private originals intact.

## Validation and limits

`tests/test_historical_xc_batch.py` uses a complete synthetic twelve-date schedule
with a labeled no-fit/no-draw driver double, plus one tiny104-row actual source
GAM integration fit (eight synthetic IDs). The actual-source fixture reuses that
single cache through four settings and A/B/A repeats, verifies common RNG and
mean-only/component parity, rejects incomplete settings/refitting, and poisons
source top levels to prove declaration isolation. It is not real athlete output,
a historical score, or full-batch runtime proof. Negative cases cover release,
plan/input/source bindings, missing artifacts, changed saved seeds, retagged
nonwinners, integer counts, status/cohort/SD/RNG mismatch, cache mutation and
partial/second-arm failure. Existing merged215/216 regressions remain required.

The supplied historical Pelo/K generation vintage remains uncertified. Static
historical elevation, origin-prefix period reconstruction, placing-point target,
15/20km selection versus10km pilot era/distance shift, seen Trondheim and unknown
nonclassified participation are unchanged limitations. Independent input semantic
QA runs separately and can block acceptance if it finds a contradiction; this
implementation neither changes the frozen field nor certifies its semantics.
Any real batch, subsequent retry, statistical policy/adoption or public summary
requires its own root decision. This PR does not release computation.

The guard correction has fourteen **Python-only** lifecycle tests covering
real nested timeout/RSS/error/cancellation/clean-exit processes, PID safety, delayed/mismatched
registration, parent death before registration/ACK, expired launch and malformed
ACK/EOF controls. Child+grandchild late-marker checks and an unrelated live
process control remain required. Guard-only review/regression runs exclude the
actual-source GAM fixture; source integration fit evidence remains attributed to
the preceding reviewed head unless separately rerun.
