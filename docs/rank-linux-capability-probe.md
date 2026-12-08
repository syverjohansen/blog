# Manual hosted Linux capability probe

This source unit is unexecuted. It grants no model/input/fit authority. It reuses
merged PR298 backend bytes unchanged (`53528ddf...ca725`) and provisioner
(`57fc6973...205e2`). It does not alter production, automatic learned feature
selection, existing source/math, forecast workflows or the Testing Zone display.

`.github/workflows/rank-linux-capability-probe.yml` has **workflow_dispatch only**.
It has no schedule, push/PR trigger, secrets, provider calls, installs, package
fetch, model files, real data, fits or random draws. Normal PR CI runs only the
new offline tests. The workflow is inert until merged and separately released
for one manual dispatch. `reviewed_revision` must equal the actual dispatch SHA;
a mismatch skips the job and produces NO capability evidence.

## Future operator mechanics (not run in this change)

After source review/merge and a root-issued ONE-probe release, identify the exact
merged source SHA, then manually dispatch the workflow at that same branch/tag:

```
gh workflow run rank-linux-capability-probe.yml --repo syverjohansen/blog \
  --ref main -f confirmation=SYNTHETIC_ONLY -f reviewed_revision=EXACT_MAIN_SHA
```

The isolated ephemeral `ubuntu-24.04` job has contents:read, credential-free pinned
checkout, serialized concurrency, and an8-minute whole-job timeout. No secrets
are requested or passed. The explicit root controller uses `sudo -n env -i` with
only fixed PATH/LANG; sudo failure stops the job without a probe. It selectively
stages three source files under root-owned `/srv/daehl-rank-probe-RUN-ATTEMPT/`;
no repository dataset/model source is copied into the worker environment.

It uses the already existing `nobody` UID/GID and one available affinity CPU;
there is no account creation. The **already enabled** cgroup-v2 parent at
`/sys/fs/cgroup` must expose cpu/cpuset/memory/pids. Missing controllers are
reported and stop the attempt; no global controller activation, alternate
parent, systemd service or weaker configuration is attempted. Landlock ABI>=3,
seccomp, mount capability and root-protected ancestors must satisfy the existing
backend. A clean hosted VM is assumed, not a multi-tenant deployment.

For each case, the unchanged helper creates one fresh exact cgroup and private
128MiB/16-inode tmpfs. Limits remain1GiB memory/swap0/one task-thread/one CPU and
the unchanged hard file-size bound. Every case uses the reviewed `run_phase`
preexec/drop-UID/Landlock/seccomp/cleanup implementation. The shared workload
budget is300s; each synthetic case has a shorter deadline (20s,1s for the kill
case). Setup/teardown and bounded cleanup/wait time are additional and bounded
by the job timeout. There is no retry or alternate host. Cases stop on the first
failure/incompatibility; unexecuted cases do not become passes.

## Fixed synthetic cases

1. Basic child completion, then verified empty cgroup.
2. Fork refusal under pids.max1, with a new pids.events max event. If unexpectedly
   allowed, the grandchild attempts setsid and sleeps; group cleanup still runs
   and the case fails. No successful detached-grandchild creation is assumed.
3. Thread creation refusal with a new kernel task-limit event.
4. Bounded intentional allocation until kernel OOM at the unchanged1GiB limit;
   requires a new oom_kill event, failed process and verified cleanup. No smaller
   pretend limit is substituted. Peak is charged cgroup memory, not controller RSS.
5. Burst/sparse per-file refusal, hardlink refusal and inode exhaustion, with
   independent root stat-only bounds on retained synthetic files. Payloads are
   discarded with the dedicated mount after the metadata is collected.
6. Deadline cleanup of the independently session-isolated direct task.
7. Early parent exit followed by mandatory group kill/empty verification.
8. Rscript startup, private tempdir and tiny synthetic file/gzip layout at the
   runner's16-inode ceiling. Requires exact R4.5.1 and marker. No R package install,
   real source functions, model fit, prediction or RNG. Stock hosted R may be
   absent, incompatible, or need extra processes/threads: this is a real failure,
   never a reason to raise pids.max. This does not certify model-package versions.

The internal child CLI independently checks actual Linux cgroup membership,
limits, no_new_privs/seccomp, affinity and output quota before any synthetic
allocation. It cannot be used as an unbounded standalone memory probe.

## Cleanup and evidence

Root writes an initial bounded synthetic report before provisioning each case,
then an atomic replacement after its outcome. Cleanup uses cgroup.kill and both
membership interfaces before normal (not lazy/force) unmount and cgroup removal.
A cleanup failure remains failed/unverified; no surviving task is labelled empty.
Preexisting attempt paths are untouched. Only newly created exact attempt paths
are eligible for cleanup. No external process, old evidence or catalog is removed.

Only the <=64KiB synthetic `report.json` is copied/uploaded, retention14days.
Private synthetic payloads and logs are not artifacts. Report fields include
source pins/revision, case outcomes, kernel stats, limits, cleanup, errors/stage,
R version and zero model/data/provider counts. SIGKILL/VM loss can leave a starting
case or no report; that is incomplete evidence, not success. Ephemeral VM teardown
is the final host boundary, not a claimed durable cleanup receipt.

At present all actual kernel/R capabilities remain **UNPROVEN**. Even a successful
probe does not authorize real input reads/fits: runtime packages, authenticated
prefix/elevation/ordered labels, exact resources/attempt and compute release are
separate prerequisites. Old source/cache/evidence packets stay immutable.
