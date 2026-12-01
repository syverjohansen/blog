# Nordic Numbers pipeline modernization: baseline research

**Date:** 2026-11-14

**Scope:** `~/ski`, `~/blog/daehl-e`, and the Belvedere/coordination guidance in
`~/cf/coordination`

**Method:** Read-only repository inventory, targeted source/document review,
and shell syntax validation

**Status:** Complete for planning; no live Belvedere or production pipeline run
was performed

## Executive finding

Nordic Numbers already has the ingredients of a real data platform: five sport
domains, scheduled ingestion, Python transformations, R simulations, curated
data, Hugo presentation, tests, logging, and generated-data publication. Its
main limitation is the control plane. Scheduling, mutable directory state,
cross-repository execution, rendering, and Git publication are encoded in
large shell scripts rather than explicit datasets, contracts, lineage, and
durable run state.

This makes it a strong Belvedere dogfood workload. The right migration is not
a wholesale rewrite. It is a sequence of shadow pipelines that make the
existing contracts visible, compare new and current outputs, and separate
compute from publication before any production cutover.

## Repository baseline

### `~/ski`

- Branch: `main`; clean during inspection.
- Commit: `2a0f99cfa0229e701855130002e072de54e62167`.
- Approximate non-archive inventory: 338 Python files, 34 R files, 40 shell
  files, 445 CSV files, and 540 Excel workbooks.
- Sport modules: Alpine, Biathlon, Cross-Country (`ski`), Nordic Combined, and
  Ski Jumping, with relay branches for applicable sports.
- The repository includes `elo/python/test_harness.py`, which exercises
  scraper and simulation phases across sports and validates output presence.
- The test harness changes shared `TEST_MODE` configuration while it runs, so
  it was not executed during this read-only baseline.

### `~/blog/daehl-e`

- Branch: `main`.
- Commit: `9464a17e9bb9b83c0d986e1ec80fa1e70134784e`.
- Pre-existing modifications: `content/post/optimization/backtest-engine.R`,
  `content/post/optimization/param-optimizer.R`, and `next-prompts.md`.
- Top-level orchestration is large: `predict_script.sh` is 975 lines,
  `master_automation.sh` is 517 lines, and matching Ubuntu variants add another
  975 and 694 lines respectively.
- The repository tracks more than 3,100 files under `data/`, mixing application
  source, generated datasets, and publication artifacts in one Git lifecycle.
- All top-level shell scripts passed `bash -n`; `shellcheck` was not installed.
- `requirements.txt` pins core pandas/numpy/polars/date libraries but leaves
  many visualization, web, Excel, scraping, scientific, and utility packages
  unpinned.

### `~/cf/coordination`

- The PARA pattern is Master -> Areas and Projects -> dated Research ->
  Archive.
- The FLEURS dogfood handoff demonstrates the desired evidence style: stable
  Catalog/Investigate IDs, observed product gaps, an exact Planner prompt, and
  a compilation review gate.
- Current product documentation describes Pipeline Planner as the abstract
  graph/design layer and Compilation Agent as the producer of executable
  Airflow artifacts. Learning Hive is the durable service boundary for runs,
  proposals, and evidence; OpenMetadata is the catalog/lineage layer.
- The coordination working tree was already heavily modified and was used
  read-only.

## Current execution path

```text
cron or self-hosted GitHub Actions
              |
              v
     master_automation.sh
              |
      +-------+--------+----------------+----------------+
      |                |                |                |
schedule scrapers  score_scrape.sh  predict_script.sh  weekly/annual jobs
      |                |                |                |
      +----------------+------ ~/ski ---+----------------+
                               |
                         CSV/Excel state
                               |
                        R simulations + converters
                               |
                    JSON/Markdown/Hugo content
                               |
                         git add/commit/push
```

The master script defines home-relative blog/ski paths and a log directory
(`master_automation.sh:16-26`), pulls both repositories before processing
(`master_automation.sh:249-270`), chooses jobs from season/date conditions
(`master_automation.sh:327-386`), runs the selected scripts
(`master_automation.sh:399-433`), then broadly stages and commits blog changes
when no child result contains `FAILED` (`master_automation.sh:435-468`).

The self-hosted GitHub Actions workflow also invokes the master script and then
performs its own broad `git add .` and push (`.github/workflows/self-hosted-automation.yml:25-40`).
That means the scheduler, script, and workflow all participate in source-
control side effects.

## Strengths to preserve

- Clear sport-domain separation and recognizable pipeline families.
- UTC is treated as the operational time basis.
- Existing production behavior is documented in `HOW_TO_RUN.md`.
- Test-mode fixtures exist for all five sports.
- A cross-sport test harness and enhanced R logging have already been built.
- Core data libraries are at least partially pinned.
- The master script records per-child success/failure and keeps dated logs.
- Git history provides a practical current rollback mechanism.

## Key modernization findings

### 1. Compute and publication are coupled

A run that computes valid outputs can immediately stage unrelated changes and
push them. Publication needs its own reviewed task, declared path allowlist,
and idempotency key.

### 2. Directory state acts as the data contract

Scripts communicate through known paths and mutable files. A versioned run
manifest should bind logical date, source versions, schema, keys, row counts,
model parameters, and outputs.

### 3. Evidence is incomplete at task boundaries

Many Python/R invocations suppress stdout/stderr. A compiled pipeline should
retain bounded logs plus structured metrics and typed failures, while avoiding
secrets and huge raw dumps.

### 4. Platform behavior is duplicated

Large macOS and Ubuntu script pairs encode date/runtime differences by copying
whole orchestrators. Configuration and small platform adapters should replace
forked business logic after parity is proven.

### 5. Data assets are not modeled at the right level

Cataloging every CSV/Excel/JSON would create noise. Stable logical assets—race
schedules, results, startlists, ratings, prediction outputs, content bundles,
and run quality—should be the Catalog entities, with partitions/versions for
sport and logical date.

### 6. Reproducibility is weaker than rerunnability

Git commits exist, but a run does not explicitly record both repository SHAs,
input versions, R/Python dependencies, model parameters, random seeds, and
output checksums together.

### 7. Tests need an isolation boundary

The test harness is valuable, but it toggles shared configuration and invokes
real pipeline scripts. The modern pipeline should accept test mode, input
fixture root, and output root as parameters without rewriting shared state.

### 8. Calendar logic belongs in tested code/contracts

The shell orchestrator contains hand-rolled date handling and season rules.
These should become small unit-tested scheduling predicates, while the
orchestrator handles retries and task dependencies.

## Recommended target model

### Logical datasets

| Layer | Examples | Contract focus |
|---|---|---|
| Raw | schedule, results, startlists | source, retrieval time, schema, source identity |
| Conformed | athlete/race IDs, normalized events | stable keys, deduplication, referential integrity |
| Model state | Elo, chrono, parameters | model version, as-of time, reproducibility |
| Product | race predictions, recap, season/championship outputs | logical date, sport/event, quality thresholds |
| Presentation | Hugo data/content bundle | declared generated paths, render validation |
| Operations | run/parity quality | task status, counts, freshness, comparison result |

### Pipeline units

1. Schedule discovery and normalization.
2. Results ingestion and ratings update.
3. Race prediction by sport and logical date.
4. Weekly recap by sport/week.
5. Annual season rebuild.
6. Championship prediction/result processing.
7. Hugo render validation.
8. Explicit publication.
9. Parameter optimization as a separate research pipeline, not part of daily
   production automation.

## Belvedere dogfood opportunities

- **Catalog:** Tests whether a file-heavy local system can be represented as
  useful logical datasets rather than thousands of noisy assets.
- **Investigate:** Tests bounded preview, cross-repository evidence, schema
  drift, identity quality, and honest metadata-only limitations.
- **Learning Hive:** Tests durable resumption and immutable evidence for a
  long-lived migration spanning many runs.
- **Pipeline Planner:** Tests mixed Python/R/Hugo tasks, conditional schedules,
  per-sport branches, and explicit publication gates.
- **Compilation Agent:** Tests runtime packaging, task isolation, retries,
  manifests, and whether generated code avoids developer-specific paths and
  invented secrets.
- **Visuals:** Tests lineage across two repositories and whether freshness,
  quality, parity, and failure state are comprehensible to an operator.

## Recommended first vertical slice

Use Alpine race predictions because Alpine avoids relay/team branches while
still covering schedule, scraping, Elo/chrono, R simulation, conversion, and
Hugo output.

The slice must:

- run for an explicit logical date;
- read fixed, cataloged inputs;
- write to a unique isolated run directory;
- produce candidate rating/prediction/content outputs;
- emit a manifest even when a task fails;
- compare against current outputs with declared numeric tolerances;
- preserve lineage and quality results; and
- stop before publication or Git mutation.

## Verification performed

- Confirmed repository roots, branches, commits, and working-tree state.
- Confirmed none of the three scoped repositories contains its own
  `.codegraph/` index.
- Inventoried source/data files and top-level orchestration scripts.
- Read the current blog runbook, workflow definitions, core orchestration
  entrypoints, dependency file, test harness outline, PARA guidance, and FLEURS
  dogfood handoff.
- Ran `bash -n` across all top-level blog shell scripts; parsing passed.
- Did not run the production automation or test harness because both can
  mutate shared repository/config state and access live sources.
- Did not start Belvedere or apply Catalog metadata because an environment and
  mutation approval were not specified.

## Files created by this research

- `~/blog/daehl-e/handoffs/README.md`
- `~/blog/daehl-e/handoffs/TEMPLATE.md`
- `~/blog/daehl-e/handoffs/BLOG-MASTER.md`
- `~/blog/daehl-e/handoffs/BLOG-PIPELINES.md`
- `~/blog/daehl-e/handoffs/BLOG-BELVEDERE-DOGFOOD.md`
- `~/blog/daehl-e/handoffs/BLOG-PROJ-pipeline-modernization.md`
- `~/blog/daehl-e/handoffs/archive/README.md`
- `~/blog/daehl-e/research/README.md`
- `~/blog/daehl-e/research/archive/README.md`
- this baseline

## Next action

Review and approve or adjust the bounded Alpine shadow slice. Then perform only
Catalog registration and Investigate in a named non-production environment,
record the stable IDs and findings, and stop for contract review before using
Pipeline Planner.
