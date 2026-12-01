# BLOG-DATA-PLATFORM: storage and serving area

**Parent:** [BLOG-MASTER.md](BLOG-MASTER.md)

**Status:** Optional storage/serving proposal retained from the earlier modernization work. It is not a deployed personal production data platform or a prerequisite for prediction evaluation.

**Updated:** 2026-11-30 19:55 UTC

**Current authority:** Accepted histories and schedules remain in the ski repository; generated site/recap products are published through the blog repository, with hosted evidence/artifacts and Cloudflare deployment. The Parquet/object-store architecture below is a proposed migration, not a claim that production has already cut over. Belvedere/company S3 is not a production dependency. Follow [master](BLOG-MASTER.md) for current priorities.

## Purpose

Own the durable storage, identity, versioning, retention, and serving contracts
for Nordic Numbers. Pipeline orchestration belongs in
[BLOG-PIPELINES.md](BLOG-PIPELINES.md); this Area defines where data lives and
which copy is authoritative.

## Capacity finding

The current local footprint is dominated by generated artifacts and Git
history:

| Repository/path | Size at 2026-11-14 |
|---|---:|
| `~/blog/daehl-e` | 8.5 GB |
| `~/blog/daehl-e/.git` | 5.3 GB |
| generated `public/` | 2.2 GB |
| tracked `static/` | 653 MB |
| `~/ski` | 11 GB |
| `~/ski/.git` | 7.8 GB |
| `~/ski/elo` working data | 3.2 GB |

Deploying both full Git histories plus a Hugo build consumes roughly 21.7 GB
before runtimes, caches, logs, operating-system files, or database storage.
Increasing the Droplet disk would postpone rather than remove the coupling.

## Proposed target architecture (not current production)

```text
External race sources
        |
        v
Private object storage (immutable raw snapshots)
        |
        v
Ephemeral pipeline job -> curated partitioned Parquet -> model products
        |                         |                         |
        |                         v                         v
        |               Optional PostgreSQL        Public JSON projection
        |                  read model                       |
        v                                                   v
Catalog + lineage                                  Object storage/CDN
                                                            |
                                                            v
                                                 Stateless Hugo deploy
```

The pipeline job is short lived: a hosted scheduler or CI runner starts a
container, processes one bounded run, records its manifest, publishes an
accepted artifact atomically, and exits. The developer laptop is a development
and manual-control surface, not an always-on production runtime.

### Proposed storage responsibilities

- **Private object storage:** raw snapshots, curated Parquet, model artifacts,
  prediction versions, run manifests, and evidence.
- **DuckDB/Polars in the pipeline job:** read Parquet and produce validated,
  bounded website projections without requiring a continuously running query
  service.
- **Optional managed PostgreSQL read model:** add only when live relational
  queries, a dynamic API, shared identity resolution, or centralized run state
  creates measured value. It is rebuildable from canonical object-store data
  and is not the sole copy.
- **Public object storage/CDN:** versioned JSON and static assets consumed by
  the website.
- **Catalog:** metadata, schema, ownership, quality, discovery, and lineage—not
  bulk storage.
- **Git:** code, tests, schemas, manifests, small authored Markdown, and
  configuration. No historical CSV/Excel/JSON products or generated `public/`.
- **Droplet/runtime disk:** replaceable checkout/container and bounded scratch
  space only.

## Object layout

```text
private/raw/{sport}/{dataset}/ingested_date=YYYY-MM-DD/...
private/curated/{sport}/{dataset}/season=YYYY/sex=M|L/...
private/products/{sport}/{product}/logical_date=YYYY-MM-DD/run_id=.../...
private/manifests/pipeline={pipeline_id}/run_id={run_id}.json
public/data/{sport}/{product}/{logical_date}/{publication_version}/...
public/assets/{digest}/{filename}
```

Use immutable versioned keys. A versioned publication manifest selects the
accepted release; rollback changes the pointer instead of rewriting data. A
future PostgreSQL read model may mirror this pointer but is not required for
the first production slice.

The implemented shadow adapter enforces this contract before any real-account
use: the bucket must already exist with versioning enabled; objects carry
SHA-256 and snapshot identity metadata; Parquet objects are written before the
manifest commit marker; mismatched keys are never overwritten; downloads are
verified in staging and exposed atomically; and bucket creation, policy changes,
public ACLs, and publication are outside the adapter's authority.

## Format decisions

- CSV remains an import/export format, not the durable analytical format.
- Store tabular historical/curated data as compressed Parquet for typed schemas,
  column pruning, and efficient Polars/DuckDB reads.
- Use JSON only for bounded browser-serving projections.
- Preserve the original raw source response/file before normalization.
- Emit one run manifest for every terminal outcome, including failures.

## Immediate deployment guardrails

Before the storage migration is complete:

1. Do not clone full Git history onto a new Droplet.
2. Do not build the site inside the long-lived serving directory.
3. Build an artifact in CI or an isolated workspace and deploy only the
   accepted artifact.
4. Set explicit disk and output-size budgets; fail before filling the disk.
5. Keep logs outside Git with rotation and retention.
6. Use `hugo --cleanDestinationDir` for disposable build destinations.
7. Disable or bound unused giant feed/search outputs before production rollout.

## Environment and ownership boundaries

| Environment | Storage/runtime | Purpose and boundary |
|---|---|---|
| Laptop development | Filesystem plus local S3-compatible storage; Moto is implemented for tests and MinIO is the planned interactive local service | Develop, replay, and inspect without cloud or company dependencies. It may stop whenever the laptop is closed. |
| Automated tests | Disposable Moto today plus an isolated Hugo workspace; MinIO may be added when a real server boundary is useful in CI | Exercise events, retries, failure gates, storage transport, and website rendering from a clean state. |
| Company Belvedere development | Temporary company S3 shadow data and Belvedere services | Dogfood Catalog, Learning Hive, Investigate, Pipeline Planner, Compilation Agent, and Visuals with bounded non-sensitive data only. Never a production dependency. |
| Personal production | Private S3-compatible object storage and hosted ephemeral jobs in an account controlled for the blog | Durable raw/curated/product data and unattended execution while the laptop is offline. Provider is not yet selected. |
| Website delivery | Static Hugo artifact and CDN/host | Serve only accepted website assets; do not hold the analytical history or pipeline scratch state. |

Storage endpoints, bucket names, credentials, Catalog identities, and runtime
bindings must be configuration. Compiled pipeline artifacts must remain
exportable, versioned in the blog repository, and runnable without company
Belvedere or company S3 access.

### Current company-development shadow

- Bucket: `s3://ski-blog/`
- Region: `us-east-1`
- Scope: the bounded Alpine snapshot and final run manifest only
- Reported state: upload completed manually through the AWS console on
  2026-11-15; the private bucket and region were verified, while the object
  listing has not yet been independently verified
- Retention: remove the shadow objects after the dogfood evidence is captured,
  subject to the company's normal approval and retention process

The company bucket must not receive the broader historical archive, personal
production credentials, or live website publication output.

## Personal production provider decision

No personal production object-store or job-runner provider has been selected.
The selection must satisfy the S3-compatible transport contract, versioning,
least-privilege access, lifecycle/retention controls, recovery needs, and a
hosted schedule that does not depend on the laptop.

A DigitalOcean block-storage Volume is useful only for bounded runtime
scratch/cache that must survive a Droplet replacement. It should not become the
new primary data lake: it attaches to one Droplet at a time and volume
backups/snapshots are a separate responsibility.

If PostgreSQL is later justified, use a managed service rather than placing
another stateful database on the already constrained Droplet.

## Migration order

1. Prove the test pipeline in CI.
2. Approve personal bucket/environment names, hosted runner, and retention policy.
3. Create shadow storage with least-privilege credentials.
4. Backfill one Alpine dataset and compare CSV versus Parquet.
5. Register the shadow assets in Catalog and run Investigate.
6. Compile the Alpine shadow DAG and run parity tests.
7. Add an interactive local MinIO profile alongside the existing disposable
   Moto transport test.
8. Prove the same portable job against personal shadow storage and a hosted
   ephemeral runner.
9. Switch website reads to versioned public JSON/CDN paths.
10. Expand sport by sport.
11. Stop generating new data in Git.
12. Plan Git history cleanup as its own reviewed, reversible migration.

## What to revisit

- Bucket count and raw/curated separation after real access patterns exist.
- Whether PostgreSQL is needed at all; size it only after live relational/API
  or shared-control-plane requirements are measured.
- Cold-storage retention for old raw snapshots and model artifacts.
- Whether a query engine or lakehouse catalog is needed; Parquet plus
  Polars/DuckDB is deliberately the smaller first step.
- Multi-region backup only after recovery objectives are explicit.

## Exact next action

In the Belvedere UI, manually register `s3://ski-blog/` as a development S3
Storage Service using the platform runtime's IAM identity, not personal access
keys. Test the connection, then create a manual-review Alpine discovery job.
Do not apply discovery proposals until their dataset boundaries and schemas
have been reviewed. Personal production provider selection and PostgreSQL
provisioning are separate later decisions.



> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
