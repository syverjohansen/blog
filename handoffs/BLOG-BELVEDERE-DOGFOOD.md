# BLOG-BELVEDERE-DOGFOOD: product dogfood area

**Parent:** [BLOG-MASTER.md](BLOG-MASTER.md)

**Status:** Inactive/deprioritized by user on 2026-11-30. The earlier deployed DAG remains paused; no further dogfood or Airflow deployment is a current next gate.

**Current direction:** [Prediction accuracy](BLOG-PROJ-prediction-accuracy.md) and [T3 agent coordination](BLOG-AGENT-COORDINATION.md). Everything below records historical product evidence; do not mistake its earlier next actions for current authorization.

**Environment:** Company Belvedere development only; temporary dogfood data, not personal production

## Purpose

Use a real, heterogeneous Python/R/Bash/Hugo workload to exercise the whole
Belvedere product while improving Nordic Numbers. This document is the durable
record of product coverage, run IDs, evidence, gaps, and exact next actions.

## Environment boundary

The company environment is a temporary proving ground for a portable pipeline,
not the hosting platform for Nordic Numbers. Only bounded, non-sensitive shadow
data may be placed there. The compiled artifact, contracts, tests, and run
manifests must be exportable to the blog repository and runnable locally or in
a personal production account without Belvedere or company S3 access.

Current staging location:

- S3 bucket: `s3://ski-blog/`
- Region: `us-east-1`
- Uploaded manually: 2026-11-15
- Intended contents: five Alpine Parquet datasets, `_manifest.json`, and
  `runs/alpine-run-manifest-final.json`
- Verification caveat: bucket privacy and region were verified; the uploaded
  object listing is user-reported and has not yet been independently verified

After dogfood evidence is retained, remove the staged data through the normal
company approval/retention process. Never place personal production secrets,
the full historical archive, or live website output in this bucket.

## Capability map

| Capability | Nordic Numbers use | Evidence to capture | Stop condition |
|---|---|---|---|
| Catalog | Register stable source, curated, prediction, and publication datasets | Entity IDs/FQNs, schemas, owners, classifications, lineage | Required assets are discoverable without cataloging every transient file |
| Investigate | Profile inputs, detect schema/quality gaps, and produce a bounded handoff | Investigation ID, cited assets/samples, limitations | Claims distinguish sampled evidence from metadata-only inference |
| Learning Hive | Preserve run identity, planner conversation, approvals, and evidence | Run/workspace IDs and immutable references | A later session can resume without reconstructing state from chat |
| Pipeline Planner | Design one reviewable sport pipeline with explicit tasks and contracts | Graph/version and accepted/rejected changes | Graph contains no publication or hidden Git side effects in Slice 1 |
| Compilation Agent | Compile the approved graph into a runnable orchestrator artifact | Compilation ID, code artifact, validation output | Artifact is understandable, parameterized, and does not invent credentials |
| Visuals | Show lineage, task health, freshness, quality, and output comparisons | Screenshots/export IDs and metric definitions | A failed or stale stage is identifiable without reading shell logs |

## Catalog scope for the first slice

Catalog stable logical datasets, not individual dated files unless the product
requires a file-level representation.

Recommended initial assets:

- Alpine race schedule;
- Alpine raw results and startlists;
- Alpine athlete/race identity mapping;
- Alpine Elo and chrono snapshots;
- Alpine prediction inputs and outputs;
- generated Alpine Hugo data/content bundle;
- a run-quality dataset containing parity assertions.

Explicitly exclude:

- local secret/config files;
- virtual environments and caches;
- archived/generated site trees as separate source datasets;
- raw logs as Catalog datasets;
- every Excel workbook as an independent business asset; and
- publication credentials or Git remotes embedded in prompts/artifacts.

## First Investigate brief

> Investigate the registered Alpine schedule, results/startlist, Elo/chrono,
> prediction, and Hugo output assets as one current-state pipeline. Identify
> schema and freshness contracts, duplicate or unstable identities, missing
> values, date/time assumptions, cross-repository handoffs, and the minimum
> lineage needed to reproduce one race-day prediction. Distinguish direct
> sample evidence from metadata-only inference. Do not propose publication,
> Git mutation, credential handling, or broad multi-sport migration.

## First Pipeline Planner brief

> Build a shadow Alpine race-prediction pipeline from the approved
> investigation handoff. Parameterize logical date and isolated output root.
> Read only declared Catalog inputs; validate schemas and freshness; update
> ratings in an isolated run workspace; produce Elo/chrono and prediction
> outputs; render candidate Hugo data/content; and finish with a parity manifest
> comparing the candidate to the current shell pipeline. Preserve source-to-
> output lineage and quarantine invalid records. Do not commit, push, publish,
> write into production paths, or process another sport.

## Compilation review checklist

- Tasks are small enough to retry independently.
- Python and R runtime requirements are explicit.
- No absolute developer-home path is compiled into the artifact.
- Credentials are referenced only through supported runtime bindings.
- Inputs and outputs are parameterized Catalog identities/locations.
- Retries do not double-publish or overwrite an accepted artifact.
- Publication and Git operations are absent from the shadow DAG.
- Logs preserve errors and structured metrics without leaking secrets.
- The output manifest is generated even on partial failure.
- Cleanup is limited to the run's isolated workspace.

## Dogfood finding template

### DF-N — Short title

- Severity: High | Medium | Low | Observation
- Capability: Catalog | Investigate | Learning Hive | Pipeline Planner |
  Compilation Agent | Visuals
- Status: Open | Fixed | Accepted
- Run/evidence: Stable identifiers and paths
- Observed: What happened
- Expected: What a customer needs
- Workaround: Safe temporary path, if any
- Next owner/action: Exact next step

## Approval gates

Explicit approval is required before:

- registering or applying metadata in a shared/production Catalog;
- compiling into or deploying to a shared orchestrator;
- scheduling any new pipeline;
- allowing the compiled artifact to write production blog data;
- committing or pushing generated output; or
- replacing/disabling the current cron path.

## Run ledger

No runs recorded yet.

| Date | Capability/run | Scope | Result | Evidence/findings |
|---|---|---|---|---|
| 2026-11-14 | Baseline only | Read-only repository/document inspection | Complete | [Research baseline](../research/pipeline-modernization-baseline-2026-11-14.md) |
| 2026-11-15 | S3 staging | Bounded Alpine shadow bundle in company development | Upload reported complete; Catalog registration pending | `s3://ski-blog/`, `us-east-1`; object listing not independently verified |
| 2026-11-15–16 | Catalog → Investigate → Planner → Compilation → Airflow | Alpine shadow consumer, no publication | Graph created and deployed, but compiled DAG failed repository/runtime fidelity review; kept paused with 0 runs | Canonical product evidence: `~/cf/coordination/handoffs/BELVEDERE-SKI-BLOG-DOGFOOD-2026-11-16.md` |

## Current product findings

The detailed event log and remediation contract live in the canonical
coordination handoff:
`~/cf/coordination/handoffs/BELVEDERE-SKI-BLOG-DOGFOOD-2026-11-16.md`.

The blog-side consequences are:

- the five intended snapshot datasets are discoverable after source-scope and
  stale-review cleanup;
- the accepted Planner graph is the expected linear shadow flow ending in an
  always-run manifest finalizer;
- the deployed `ski-blog` Airflow DAG is not runnable against this repository;
- Compilation Agent did not verify or package the real materializer, R
  simulation, Excel converter, validation/parity behavior, or Hugo smoke path;
- claimed repaired files/tests were not delivered into this workspace; and
- target worker R/Hugo availability, shared persistent `OUTPUT_ROOT`, and
  runtime bundle installation remain unproven.

This is a product dogfood result, not permission to bypass Belvedere. Preserve
the Planner graph and deployment evidence, but implement/test any corrected DAG
in this actual repository before proposing another deployment.

Local remediation is now implemented in the repository: a thin Airflow adapter
calls the real snapshot, R, conversion, validation/parity, and Hugo code; task
reports and the final manifest are atomic; the finalizer uses all-done task
states and performs no S3 work; and a bundle builder records all packaged file
digests. Twenty-seven offline tests, deterministic gates, and the real 250-run
integration pass. This is reference evidence only—the target Airflow import,
worker runtimes, shared output mount, and installation mechanism are still
unknown, so the artifact remains not deployable.

## Exact next action

Keep the deployed `ski-blog` DAG paused. Validate the checksummed local bundle
inside the real target Airflow image, and resolve the shared worker output path,
R/Hugo prerequisites, and atomic installation mechanism. Do not request
redeployment until those target-specific results are reviewable.



> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
