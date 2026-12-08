# Cache-only one-event paired rank smoke

This is an **unexecuted experimental runner**, separate from production. It targets
only Trondheim2025-12-07 men's10km freestyle interval and the111 recorded
classified identities from the prior benchmark. It is an exposed retrospective
algorithm contrast, not an original forecast replay, full starter evaluation,
causal2025 estimate, heldout test or adoption decision. Nothing in a workflow or
production caller invokes it. Alpine migration and current forecasts are unchanged.

## Single contrast and source

A0 is the source's final0/100 clip then random rank. B1 ranks the same latent X
before that final clip with the exact observed U. Both use one freshly fitted
source GAM, identical automatic BIC/positive-filter/REML selection, coefficients,
fixed settings, distribution history, stochastic fills, adjusted means and SDs.
No old fit RDS is reused and no mean adjustment/blend/feature/weight is changed.

The v1 model declaration is XC SHA256
`5c93ae0cac7b7951aec0407b537fadcb4adc4e9871e9d66635856065d9b5f284`;
parameters SHA256
`92081cd33d1a63f10ae06b68b18c9fe555e80c6e9aba7b73a43ad3fb8b925408`.
The prepared cache originated under the older benchmark declaration9cf562;
using this cache with the explicitly pinned5c93 model is a new registered smoke,
not an assertion the two full source files or old fitted models are identical.
The R guard verifies cached point targets against the loaded source placing
point table before fitting. All source/input changes require a new review.

`rank_smoke_load()` evaluates only named function/literal-constant declarations;
it never sources the production top-level scraper/script. The simulator port
retains its draw, scaling, SD clamp, count and result code. Exactly one finite
check is inserted before nonfinite replacement, latent X is captured at the
lower clamp, and the literal rank assignment calls the reviewed observer.
Unexpected declarations/filtering/nonfinite values stop instead of changing the
field. The learner/distribution bodies are unchanged. Tiny synthetic tests
compare the original and ported A0 dataframe and post-RNG state, source fills,
mean/SD and exact normal call counts; no GAM is fitted in those tests.

## Independently issued inputs and release

The CLI requires TWO externally hash-bound, owner0600 JSON documents:

1. Input authority `nordicnumbers.rank-smoke-authority/v1`: exact event/role,
   five absolute input paths/lengths/SHA256, separately established ordered-field
   digest, input-review receipt digest, five implementation hashes, exact R
   executable hash/version and installed package versions. `validate_authority`
   is the closed field/type contract. Root/operator supplies the expected authority
   digest independently; the runner does not generate or approve this authority.
2. Execution release `nordicnumbers.rank-smoke-execution-release/v1`: exactly
   `schema_id`, `execution_authorized:true`, `authority_sha256`, matching
   `source_hashes`, absolute `output_path`, integer `fit_count:1`, `retry:false`.
   Root supplies its expected digest separately. Hash matching binds bytes; it
   is not a cryptographic proof of human/root approval by itself.

The five input roles are `prepared_history`, `elevation`, `labels`,
`production_source`, `parameter_source`. V1 requires the exact old prepared
prefix153466...71c12bf, elevation06829...426bd8 and labels60ea0...3496 hashes
listed in `PINNED`, plus the model/parameter hashes above. No raw career CSV,
preprocessing/rebuild path, identity admission or downloaded input exists here.
Current bytes must be authenticated before execution; old receipt hashes alone
are insufficient. If only a new preparation is available, register its new hashes
and review a new input profile; never claim it recovered the old bytes.

The fixed cache has24,015 rows,4,847 target-route fit observations, maximum date
2025-12-06 and all dates strictly before target. Exact elevation is186m/period1.
Python validates hash/FD stability and basic cache metadata; R independently
validates dates/route/target-points before the single fit. Labels establish the
ordered111 field, but only IDs—not heldout places/status—enter the R request.
The heldout labels are used by the supervised Python scorer after R completion.
Input paths are read once to verified snapshots; model consumption uses private
copies and post-execution hashes must agree. Source files are hash-bound too.

Implementation source hash keys: `paired_rank_one_event.py`,
`paired_rank_one_event.R`, `paired_rank_geometry_r.R`,
`paired_rank_geometry.py`, `base_rank_R_4_5_1.txt`. R4.5.1 and
`dplyr1.1.4/mgcv1.9.3/leaps3.2/jsonlite2.0.0` are pinned for this local prototype;
there is no install fallback. Before real execution, root must independently
approve the exact executable/packages/source and field receipt.

## Execution, enforcement and private retention

From repository root, only after root has released exact input reads AND the
one compute attempt (no command below was executed against real data here):

```
python3 -B -m pipelines.paired_rank_one_event \
  --authority /ABSOLUTE/authority.json --authority-sha256 ROOT_PIN \
  --release /ABSOLUTE/release.json --release-sha256 ROOT_PIN --execute
```

The new output leaf must be outside Git under an owned0700 parent, with reserve
2GiB plus128MiB artifact headroom. A release-hash reservation and append-only
attempt precede any cache/model work. The supervisor monitors its worker and R
child in one process group throughout copying, fitting, verification and scoring:
300s wall,1GiB process-tree RSS,128MiB private output; exceeds/errors terminate
the group and reap the direct worker without retry. The RSS guard polls50ms and can overshoot;
it is not an address-space hard limit. Tests use tiny Python children to verify
success and wall/memory/output termination, never a model. Native-library thread
environment variables are1, one fit/R child runs sequentially, and no parallel
model work is launched. Exact thread scheduling is not an OS affinity guarantee.

Worker TMPDIR is inside the guarded private output. Snapshots are0400, newly
written evidence/model files0600, directories0700. The worker rechecks release
and supervisor/group context before input bodies. No key, provider/network,
SMTP, deployment, scheduler or raw public export is involved. Failed private
files are retained; nothing auto-deletes or retries them. A later reviewed
retention/encryption step must preserve private artifacts; this runner does not
upload them or claim independent retention.

Fit RNG is seeded20261201 and must not advance unexpectedly during the learner;
fill seed is+1; simulator seed is+2. Source fill normals are recorded/capped1998,
the one simulator normal call has111000 values (111x1000), and the observer
consumes111000 original ranking uniforms in1000 column calls. B1 adds zero
random values/fits. Exact fit/fill/simulation pre/post states and the actual normal vectors/call order are retained; only
finite full-field parity is supported. Packages, missing/fallback cases and
full111 order are checked. No adaptive retry, extra seed or hyperparameter search.

The private result retains fit RDS, distributions, X/U/ranks/counts and source A0.
Python independently reconstructs column-major X from the recorded normal values and source SD/mean, then reproduces both arms with kernel229 and validates integer
counts, thresholds and count/N probabilities before scoring. Win/Podium entry-mean
Brier and fixed-bin ECE use the full111 classified field. Winner log loss is
categorical because counts sumN and the sole winner is established; zero winner
probability is `value:null,infinite:true`, never an unreported epsilon clamp.
No Top10 loss, confidence interval, calibration fitting or power claim is made.

## Remaining gate and vintage limits

The old retention `source_work` locator currently lacks the expected cache and
label/request files by bounded metadata inspection. That is not global absence.
No real cache/elevation/label body was opened for this source work. The next input
unit must locate another authenticated retained cache or register a fresh bounded
preparation with new hashes; source acceptance does not authorize either read.
A fresh model fit is mandatory; postdated cache/model metadata cannot prove a
historical fit. The March20,2026 parameter vintage postdates this2025 event,
supplied historical ratings/K are uncertified, elevation/source availability is
retrospective and the field excludes unrecorded starts/statuses. Those limits
remain identical for both arms and cannot support prospective model-skill claims.
The separate proposed Dec10–13 collection cohort is not this smoke's heldout.
