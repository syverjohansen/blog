# Nordic Numbers: master handoff

**Last updated:** 2026-11-29 UTC

**Version:** 0.7

**Status:** Hosted five-sport workflow rollout is under daily reliability
hardening. The separate Belvedere/Airflow dogfood DAG remains paused.

## Current hosted-pipeline checkpoint

Read [Daily pipeline reliability](../BLOG-PROJ-daily-pipeline-reliability.md) for
the November 28 results / November 29 forecasts checkpoint, verified failures,
prioritized risks and exact recovery sequence. The known Nordic-combined stale-history issue is fixed and all five November 29
forecast producers and public combined-post verification have succeeded. The
broader reliability backlog remains.

The hosted GitHub Actions workflows now cover the five sport lifecycles.
The local shell and Airflow descriptions below retain earlier modernization
context; they are not a current daily-run status report.

## Historical modernization checkpoint (November 14–16)

Nordic Numbers is split across two repositories:

- `~/ski` owns scraping, race schedules and results, Elo/chrono computation,
  model inputs, and a large amount of generated tabular state.
- `~/blog/daehl-e` owns the Hugo site, R simulations, generated JSON/content,
  and the shell scripts that coordinate both repositories.

The daily control plane is currently `master_automation.sh`, triggered by cron
or a self-hosted GitHub Actions runner. It pulls both repositories, scrapes
schedule changes, conditionally runs results, predictions, weekly recaps, and
annual processing, then stages and pushes generated changes. This works, but
orchestration, transformation, publication, and source-control mutation share
one failure boundary.

The first modernization slice is Alpine. Its deterministic control-plane test
is implemented: six calendar scenarios, explicit dependencies, failure
blocking, fixture contracts, and an isolated Hugo render run locally and in
CI. A separate real-data gate now executes the production R simulation,
Excel-to-JSON conversion, contract/parity checks, and Hugo render entirely in a
    temporary workspace. The next adapter slice replaced mutable CSV inputs
with immutable Parquet snapshots and emit a versioned run manifest. That slice
is now complete locally: CSV exists only at the temporary R compatibility
    boundary. Non-production S3 upload/download verification is implemented and
    proven against a versioned local S3 service. On 2026-11-15 the bounded Alpine
    bundle was uploaded manually to the private company-development bucket
    `s3://ski-blog/` in `us-east-1`. Catalog, Investigate, Planner, Compilation,
    and Airflow deployment dogfood followed on 2026-11-15–16. The generated DAG
    was discoverable but did not faithfully package or invoke the real repository
    runtime, so it remains paused with zero runs. A corrected repository-native
    DAG, mocked failure suite, and checksummed runtime-bundle builder now pass
    locally; target Airflow parsing, shared storage, and worker R/Hugo packaging
    remain unproven. The canonical product evidence is recorded in
    `~/cf/coordination/handoffs/BELVEDERE-SKI-BLOG-DOGFOOD-2026-11-16.md`.
It must not publish the Hugo site, commit generated files, or push either
repository.

The detailed evidence and proposed architecture are in
[pipeline-modernization-baseline-2026-11-14.md](../../research/pipeline-modernization-baseline-2026-11-14.md).

## Areas

| Area | Document | Responsibility | Status |
|---|---|---|---|
| Pipelines | [BLOG-PIPELINES.md](../BLOG-PIPELINES.md) | Scheduling, data contracts, execution, publication | Baseline mapped |
| Data platform | [BLOG-DATA-PLATFORM.md](../BLOG-DATA-PLATFORM.md) | Object storage, optional query read model, versioning, retention, serving | Target defined |
| Belvedere dogfood | [BLOG-BELVEDERE-DOGFOOD.md](../BLOG-BELVEDERE-DOGFOOD.md) | Product coverage, evidence, findings, and gates | End-to-end dogfood reached Airflow; unsafe DAG paused |

## Active projects

| Project | Goal | Status | Next gate |
|---|---|---|---|
| [Daily pipeline reliability](../BLOG-PROJ-daily-pipeline-reliability.md) | Correct, observable and recoverable daily results/forecasts | In progress | November 29 release complete; next multi-event catch-up and overall daily status |
| [Pipeline modernization](../BLOG-PROJ-pipeline-modernization.md) | Replace the opaque daily shell chain with reviewable, observable, compiled pipelines while preserving outputs | In progress | Validate the local bundle inside the target Airflow runtime before redeployment |

## Architecture at a glance

```text
Race sources
    |
    v
Cataloged raw schedules/results/startlists
    |
    v
Validated sport pipelines -> Elo/chrono snapshots -> simulations
    |                                             |
    +---------------- lineage --------------------+
                                                  v
                                versioned prediction datasets
                                                  |
                                                  v
                                  Hugo rendering and publication

Control plane: Learning Hive run/evidence state + Pipeline Planner
Execution: Compilation Agent output, initially in shadow mode
Inspection: Investigate before planning and after failures/drift
Presentation: Catalog lineage and Visuals for run/data quality
```

### Runtime boundary

- The laptop owns development, inspection, and manual control, but is not an
  always-on production worker.
- Local interactive development will use MinIO; disposable storage tests
  currently use Moto.
- Personal production will use private object storage plus hosted ephemeral
  jobs so schedules continue while the laptop is offline.
- Company Belvedere and `s3://ski-blog/` are temporary dogfood infrastructure,
  never the blog's production storage or runtime.
- Parquet in object storage is canonical. DuckDB/Polars produces bounded Hugo
  projections. PostgreSQL is an optional later read model, not a prerequisite.

## Non-negotiable migration rules

1. Preserve UTC semantics and sport-specific behavior.
2. Treat `~/ski` data products and `~/blog/daehl-e/data` outputs as datasets
   with explicit contracts, not incidental files.
3. Separate compute success from publication and Git mutation.
4. Require an output manifest, checksums, row counts, schema checks, and source
   lineage for parity runs.
5. Keep current scripts as the rollback path until repeated shadow runs pass.
6. Do not read or copy local secret files into Catalog, prompts, evidence, or
   compiled artifacts.
7. Do not apply catalog decisions, deploy DAGs, or enable scheduled publication
   without an explicit human approval checkpoint.

## Historical workspace state (baseline inspection)

- `~/ski`: branch `main`, clean at inspection time, commit
  `2a0f99cfa0229e701855130002e072de54e62167`.
- `~/blog/daehl-e`: branch `main`, commit
  `9464a17e9bb9b83c0d986e1ec80fa1e70134784e`, with pre-existing local changes
  in `content/post/optimization/backtest-engine.R`,
  `content/post/optimization/param-optimizer.R`, and `next-prompts.md`.
- The existing blog repository changes were not modified by this baseline.
- `~/cf/coordination` is itself heavily modified and was used read-only as the
  documentation/product reference.

## Exact next action

For hosted daily operations, follow the [reliability project's next actions](../BLOG-PROJ-daily-pipeline-reliability.md#next-actions-and-sequencing).

For the separate Airflow dogfood workstream, keep the deployed `ski-blog` DAG
paused. Validate the checksummed local bundle
inside the target Airflow image and resolve the shared filesystem, worker R/Hugo
prerequisites, and bundle installation mechanism before requesting another
deployment.




> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../../research/evidence/doc-persist-20261201/README.md).
