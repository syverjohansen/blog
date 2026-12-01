# Pipeline modernization: reproducible execution and modular workers

**Updated:** 2026-11-30 19:55 UTC
**Parent:** [Master](BLOG-MASTER.md)
**Current status:** Reframed around reliable hosted pipelines, responsive T3 coordination and measurable prediction quality. Belvedere dogfooding and target Airflow packaging are deprioritized, not active next gates.

Current next actions are in [prediction accuracy](BLOG-PROJ-prediction-accuracy.md), [agent coordination](BLOG-AGENT-COORDINATION.md) and [daily reliability](BLOG-PROJ-daily-pipeline-reliability.md). Keep useful contracts, immutable inputs, bounded artifacts and safe publication. A storage migration, Catalog registration or DAG deployment is not required to start evaluation.

The specialist threads and orchestration manifests are proposals; do not report them as implemented. Code/recovery state belongs in the master/current reliability checkpoint. No predictive gain has yet been established by the recent correctness repairs.

## Historical plan retained below — November 14–16

The following statuses, approval gates, scope exclusions and next actions describe the earlier dogfood slice. They are not the current work queue. The paused company DAG must not be resumed as part of this effort.

# Historical Belvedere modernization plan

**Parent:** [BLOG-MASTER.md](BLOG-MASTER.md)

**Area:** [BLOG-PIPELINES.md](BLOG-PIPELINES.md)

**Dogfood:** [BLOG-BELVEDERE-DOGFOOD.md](BLOG-BELVEDERE-DOGFOOD.md)

**Status:** In progress; Catalog/Planner dogfood complete, unsafe compiled DAG
paused before execution, local Alpine parity proven, and a manual-only GitHub
Actions parity workflow prepared but not yet run remotely

**Current daily operations:** See
[BLOG-PROJ-daily-pipeline-reliability.md](BLOG-PROJ-daily-pipeline-reliability.md)
for the later hosted-workflow checkpoint and reliability backlog. This document
retains the broader modernization roadmap and earlier dogfood history.

**Created:** 2026-11-14

## Goal

Modernize Nordic Numbers from a coupled shell-and-Git automation chain into
reviewable, reproducible, observable pipelines, using the Belvedere product as
the design and execution control plane.

The project is complete when the agreed production pipeline families run with
versioned contracts, durable evidence, safe publication gates, and a tested
rollback path. It is not complete merely because a generated DAG runs once.

## Why this project exists

The current system successfully automates a complex five-sport workflow, but
its control plane is difficult to reason about:

- two repositories are mutated by one scheduled flow;
- platform-specific scripts duplicate hundreds of lines;
- many subprocess outputs are suppressed;
- generated data, site rendering, commits, and pushes share a failure domain;
- runtime dependencies and file contracts are partly implicit; and
- there is no immutable run manifest tying code, inputs, transformations,
  outputs, and publication together.

See the [research baseline](../research/pipeline-modernization-baseline-2026-11-14.md)
for evidence.

## Scope

### In scope

- current-state discovery and Catalog modeling;
- one Alpine race-prediction shadow pipeline;
- explicit input/output/schema/run contracts;
- isolated Python and R execution;
- parity comparison against current outputs;
- Catalog lineage and Visuals;
- durable Learning Hive evidence;
- a staged plan for results, recap, season, championships, and publication;
- product findings found while dogfooding.

### Still out of scope for Slice 1

- changing model mathematics or parameters;
- moving all five sports at once;
- automatic publication, commits, or pushes;
- disabling cron/GitHub Actions;
- deleting generated files or historical outputs;
- production Catalog or orchestrator writes; and
- broad cleanup of the dirty blog working tree.

### Runtime and ownership decision

- The laptop is a development and manual-control surface, not an always-on
  production worker.
- The existing DigitalOcean Droplet remains untouched while hosted parity is
  proven. It mirrors the local repositories and is not an intermediate
  transfer or validation hop.
- GitHub Actions is the first hosted shadow runner because both repositories
  are publicly readable and the expected workload fits the personal-account
  allowance. The first workflow is manual-only and cannot publish.
- The current Droplet cron remains the production rollback until a hosted run
  matches the accepted local evidence. A schedule or cutover requires a
  separate approval after that proof.
- Moto currently supplies disposable S3-compatible transport tests; MinIO is
  the planned interactive local object store.
- Personal production will use private object storage and hosted ephemeral
  jobs in an account controlled for the blog.
- Company Belvedere and `s3://ski-blog/` are temporary dogfood infrastructure
  only and must not become a production dependency.
- Parquet plus DuckDB/Polars is the first production data path. PostgreSQL is
  deferred until a dynamic API, shared identities, or centralized run state
  demonstrates a concrete need.

## Delivery slices

### Slice 0 — Baseline and contracts

Status: complete for repository/document inspection.

- Map current entrypoints, data boundaries, side effects, and rollback path.
- Establish PARA handoffs at `~/blog/daehl-e`.
- Define the first shadow slice and approval gates.
- Record existing dirty state and avoid overlapping changes.

Stop condition: human accepts or adjusts the first vertical slice.

### Slice 1 — Alpine Catalog and Investigate

- [x] Define the object-storage/optional-PostgreSQL/Catalog boundaries.
- [x] Draft the Alpine logical dataset and lineage manifest.
- [x] Implement deterministic trigger, failure-gate, contract, and Hugo smoke tests.
- [x] Add the test pipeline to pull-request and `main` CI.
- [x] Parameterize the Alpine simulation runtime without changing its defaults.
- [x] Execute R -> Excel -> JSON -> Hugo in a disposable workspace and compare
  the result with the accepted athlete sets and row counts.
- [x] Replace direct CSV consumption in the shadow gate with a content-addressed
  Parquet snapshot and temporary legacy-R materialization boundary.
- [x] Emit a versioned run manifest binding code, input schemas/digests, tasks,
  output digests, quality gates, and publication status.
- [x] Implement S3-compatible immutable upload, manifest-last commit,
  verified atomic download, versioning enforcement, and run-manifest upload.
- [x] Exercise the real snapshot and run manifest through a versioned local S3
  endpoint without production credentials or publication.
- [x] Stage the bounded snapshot and run manifest manually in the private
  company-development bucket `s3://ski-blog/` (`us-east-1`); object-list
  verification remains pending.
- [x] Register only the stable Alpine assets listed in the dogfood Area.
- [x] Run Investigate with bounded sample/metadata evidence.
- [x] Define schemas, freshness, key identity, and quality checks.
- [x] Record product gaps before planning a pipeline.

Stop condition: accepted investigation handoff with asset/run identifiers and
no production mutation.

### Slice 2 — Plan and compile a shadow pipeline

- [x] Use Pipeline Planner to create tasks for read, validate, rating update,
  prediction, Hugo candidate render, and parity manifest.
- [x] Review the graph and reject hidden publication/Git side effects.
- [x] Compile with Compilation Agent and retain the resulting product evidence.
- [x] Produce a repository-bound shadow artifact using the real materializer,
  R simulation, converter, validation/parity functions, Hugo smoke path, and an
  always-run manifest finalizer. The unsafe deployed DAG remains paused.
- [x] Add an atomic checksummed bundle builder, mocked failure tests, Python
  syntax checks, and a dependency-graph import test.
- [ ] Run a real Airflow import against the exact target version and prove the
  scheduler/worker bundle installation plus shared filesystem before requesting
  redeployment.

Stop condition: reviewable compiled artifact with explicit runtimes,
parameters, retry behavior, and no invented credentials.

Canonical product findings and the next-compilation acceptance criteria are in
`~/cf/coordination/handoffs/BELVEDERE-SKI-BLOG-DOGFOOD-2026-11-16.md`.

Local remediation checkpoint (2026-11-16): 27 offline unit tests pass, the six
deterministic trigger scenarios and fixture Hugo build pass, and the real fixed
Alpine integration passes at 250 simulations in 76.65 seconds. The generated
outputs match the accepted 26-men/27-ladies athlete sets and render a 239,747
byte candidate page. The exact bundle builder produced a 359-file checksummed
runtime directory. No S3, deployment, publication, or Git mutation occurred.

### Slice 3 — Isolated parity runs

- Run against fixed logical dates and isolated outputs.
- Compare schemas, row counts, keys, model/version metadata, and checksums where
  deterministic.
- Explain intentional differences; do not normalize them away silently.
- Exercise failure, retry, missing input, and stale input paths.
- Capture Catalog lineage and Visuals.

Stop condition: at least three representative dates pass the agreed parity
matrix, including a no-race date and a failure/retry case.

### Slice 4 — Controlled publication

- Split rendering from publishing.
- Restrict writes to declared generated paths.
- Require an approved output manifest.
- Add idempotency, rollback, and a canary schedule.
- Keep the current shell job available during the canary period.

Stop condition: explicit human approval after canary evidence; no automatic
cutover from local success alone.

### Slice 5 — Expand and retire duplication

- Apply the proven contract to the other sports.
- Add relay/team branches as explicit graph paths.
- Migrate weekly recap, results, season, and championship pipelines.
- Consolidate macOS/Ubuntu behavior behind runtime adapters/configuration.
- Retire old scripts only after their replacement and rollback are proven.

Stop condition: each retired entrypoint has a replacement, evidence, owner,
and documented recovery procedure.

## Slice 1 acceptance matrix

| Concern | Required proof |
|---|---|
| Inputs | Catalog identity, schema, freshness, and bounded preview status |
| Identity | Stable athlete, race, sport, gender/category, and logical-date keys |
| Reproducibility | Exact repository commits, runtime versions, parameters, and input versions |
| Isolation | No writes to current production paths and no Git mutation |
| Quality | Null, duplicate, range, date, and referential checks with quarantine |
| Lineage | Raw schedule/results/startlist through ratings and prediction outputs |
| Parity | Schema, row/key coverage, selected numeric tolerances, and checksums where deterministic |
| Failure | Typed failure, retained manifest/evidence, bounded retry, no partial publish |
| Visuals | Freshness, task status, quality, and current-vs-shadow comparison are understandable |
| Resume | Learning Hive workspace/run can be reopened with the same evidence |

## Decisions

1. **Start with Alpine.** It exercises the core pipeline with less branching
   than sports with relay/team paths, making product and migration failures
   easier to distinguish.
2. **Shadow before refactor.** The first value is an explicit contract and
   evidence trail; changing model code at the same time would make parity
   failures ambiguous.
3. **Keep publishing separate.** A correct prediction run must not imply an
   authorized public-site or Git write.
4. **Model datasets logically.** Cataloging thousands of dated/transient files
   would make lineage noisy and hide the stable business contracts.
5. **Use manifests as the handoff.** Each stage should pass a versioned,
   inspectable artifact rather than depending on directory state.

## Tradeoffs and what to revisit

- Starting with one sport delays broad feature coverage, but produces clearer
  product findings and a reusable migration contract.
- Keeping Git-backed generated data during the shadow phase preserves rollback
  and easy diffs, but does not solve repository growth or artifact retention.
- Logical Catalog assets keep discovery usable, but file-level debugging may
  still require a bounded manifest that points to physical partitions.
- Airflow is the documented Compilation Agent target; revisit the execution
  choice if local R/Hugo packaging or short-lived event runs make another
  runtime materially simpler.
- Revisit partitioning, retention, and multi-sport concurrency after measured
  run sizes and durations exist. Do not design those from file counts alone.
- Keep the compiled artifact portable: Belvedere may design and compile it,
  but local and personal-production execution cannot require company services.

## Open decisions for the human

- Which personal object-storage provider and hosted ephemeral runner should own
  production after the company-development dogfood is complete?
- Is Alpine the preferred first sport, or is there a higher-value event/date
  that should justify a more complex first slice?
- Should the compiled target be Airflow immediately, or should the first
  compilation remain an artifact-only validation?
- Which current outputs are authoritative for numeric parity when simulations
  contain randomness?
- What publication mechanism should ultimately replace broad `git add .` and
  direct pushes to `main`?

## Exact next action

Keep the deployed DAG paused and the DigitalOcean cron unchanged. Review and
commit `.github/workflows/alpine-shadow.yml`, then manually run **Alpine Shadow
Parity** for `2026-03-25` at 250 simulations. Compare its uploaded
`nordicnumbers.pipeline-run/v1` manifest with
`artifacts/alpine-run-manifest-local.json`: all seven stages must pass, the
accepted 26-men/27-ladies sets and row counts must match, Hugo must render, and
publication must remain disabled. Do not add a schedule or publication step
until that hosted parity evidence is accepted.




> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
