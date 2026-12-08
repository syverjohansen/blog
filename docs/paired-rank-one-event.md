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
   digest, input-review receipt digest, six implementation hashes, exact R
   executable hash/version and installed package versions. `validate_authority`
   is the closed field/type contract. Root/operator supplies the expected authority
   digest independently; the runner does not generate or approve this authority.
2. Execution release `nordicnumbers.rank-smoke-execution-release/v2`: exactly
   `schema_id`, `execution_authorized:true`, `authority_sha256`, matching
   `source_hashes`, absolute `output_path`, integer `fit_count:1`, `retry:false`, `backend_sha256`.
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
`paired_rank_geometry.py`, `rank_linux_envelope.py`, `base_rank_R_4_5_1.txt`. R4.5.1 and
`dplyr1.1.4/mgcv1.9.3/leaps3.2/jsonlite2.0.0` are pinned for this local prototype;
there is no install fallback. Before real execution, root must independently
approve the exact executable/packages/source and field receipt.

## Execution, enforcement and private retention

The default is **unsupported/fail closed**, before authority/cache reads or child
launch. macOS and ordinary unprivileged CI cannot execute this runner. There is
no polling fallback, automatic sudo, install, container, service or host setup.
The Linux backend has NOT been provisioned or kernel-tested in this source unit.

A separately reviewed operator setup must supply Linux cgroup-v2 with already
activated memory/pids/cpuset/cpu controllers and Landlock ABI>=3 (x86_64/aarch64).
The explicit, currently UNEXECUTED helper is
`deployment/rank-linux/provision-envelope.py`. It requires root, an existing
unprivileged worker account, new dedicated paths and a pre-enabled parent; it
never enables global controllers or creates accounts/services. Root must approve
its command/host and verify a tiny actual kernel probe before releasing inputs.
A partial setup failure leaves its paths for operator inspection, with no automatic
rollback/unmount/removal. No helper command has been run here.

The root-owned source/config/control path ancestors must all be root-owned and
non-writable by group/others; sticky `/tmp` is deliberately unsupported. The
controller does not automatically elevate privileges. It drops the worker's
UID/GID/groups permanently before exec, enables no_new_privs, confines filesystem
mutation to the dedicated output via Landlock, and denies hardlinks, symlinks,
namespace/mount/control escape syscalls via seccomp. Reads remain allowed, so the
host must be a dedicated reviewed environment with no accessible private keys or
unrelated sensitive files. The runtime is not an adversarial multi-tenant service.

Kernel controls are checked before work and between phases:
`memory.max=1GiB`, `memory.swap.max=0`, `memory.oom.group=1`, `pids.max=1`,
one effective cpuset CPU, `cpu.max=100000 100000`, no child cgroups. `pids.max=1`
forbids additional processes **and threads**, independent of BLAS environment
variables. A library requiring an extra helper/thread fails instead of weakening
limits. Three direct sequential tasks prepare, fit via Rscript, and verify;
there is no Python worker spawning an R child. The controller is outside the
compute cgroup and performs bounded metadata/control IO only; the kernel memory
peak is explicitly the workload's peak, not a claimed whole-host/controller peak.

Private output must be a dedicated tmpfs mount, size<=128MiB, at most16 inodes,
mode0700 owned by the worker, nosuid/nodev. Every child inherits a hard
RLIMIT_FSIZE of8MiB minus4KiB. With16 inodes this leaves64KiB for the root-only
attempt marker/terminal status outside the mount, keeping retained logical file
payload <=128MiB including that control reserve. Sparse allocation, inherited log
writes and burst writes have kernel limits; no file-count or output-size polling
is used as the limiter. Hardlinks/symlinks are denied. R JSON is gzip-compressed;
its verification has an additional32MiB decompression bound. Oversize inputs,
RDS/output, inode exhaustion, or R temporary-file requirements fail without retry.
The16-inode layout is intentionally tight and still needs an actual R capability
probe; no model has been run to assert compatibility.

A root-owned release-hash reservation and append-only JSONL phase ledger precede
any cache copying. Input snapshots0400; private new files0600; dirs0700. The
shared300s deadline covers all three phases; cgroup.kill is used on normal parent
exit, errors and deadlines. Cleanup requires BOTH cgroup.events populated0 and
empty cgroup.procs, independent of parent/session membership. Cleanup can take an
additional bounded2s verification; failure raises CleanupFailure and never claims
empty. Kernel memory.peak/events are reported; polling only checks deadline/control
drift. Root-only terminal status is best effort even on output exhaustion; disk
or host loss can prevent durability. SIGKILL/power-loss controller survival is NOT
claimed. Failed private artifacts are retained, no deletion/retry/upload.

Only after exact source, backend, runtime, data and compute releases:

```
python3 -B -m pipelines.paired_rank_one_event \
  --backend /ROOT_CONTROL/backend.json --backend-sha256 ROOT_PIN \
  --authority /WORKER_PRIVATE/authority.json --authority-sha256 ROOT_PIN \
  --release /WORKER_PRIVATE/release.json --release-sha256 ROOT_PIN --execute
```

The documents are worker-owned0600 and accessible to the unprivileged phases.
The backend is root-owned hash-bound metadata. Source bundle and R executable
are root-owned, immutable to the worker. The output mount is fresh/empty and its
mount ID/device/inode are independently bound. No provider/key/network access is
part of this runner; operational host isolation remains a release prerequisite.
Tests use fake kernel interfaces and one harmless ordinary Python child, never
mount/cgroup operations, sudo, or model fits. The original detached/burst probes
now reject before Popen when the required backend is absent; that proves fail-
closed behavior, not successful Linux kernel enforcement on this Mac.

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
