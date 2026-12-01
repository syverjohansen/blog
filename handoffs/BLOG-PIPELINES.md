# BLOG-PIPELINES: pipeline operations area

**Parent:** [BLOG-MASTER.md](BLOG-MASTER.md)

**Status:** November 30 recovery verified live; remaining integration and reliability work continue. Prediction accuracy and modular T3 execution are current priorities; Belvedere is not required.

**Updated:** 2026-11-30 19:55 UTC

**Current responsibilities:** GitHub Actions executes hosted jobs; accepted ski histories feed blog generation; Cloudflare serves the site. Result consumers must select final classifications rather than qualification/start-list positions. Separate Startlist/Results fields now exist in SJ/NC schedules. Shared profile display code in blog #201 still awaits merge even though the generated repair is live. See [agent coordination](BLOG-AGENT-COORDINATION.md) for the proposed worker split and [prediction accuracy](BLOG-PROJ-prediction-accuracy.md) for independent evaluation. Source/math correctness, publication correctness and predictive quality have separate acceptance evidence.

**Current operating checkpoint and risk register:**
[BLOG-PROJ-daily-pipeline-reliability.md](BLOG-PROJ-daily-pipeline-reliability.md).
The shell/runtime descriptions below retain the earlier modernization baseline;
use the linked project for current failures, remaining risks and recovery work.

**Scope:** `~/ski`, `~/blog/daehl-e`, scheduling, generated data, and publish
boundaries

## Purpose

Keep the Nordic Numbers data and publishing pipelines correct, reproducible,
observable, and recoverable. This is an ongoing Area; individual migrations or
fixes belong in `BLOG-PROJ-*.md` projects.

## Historical shell pipeline baseline

| Pipeline | Current entrypoint | Schedule/trigger | Primary outputs |
|---|---|---|---|
| Schedule refresh | sport `race_scrape.py` / `weekend_scrape.py` | Daily preflight | Race schedule CSVs |
| Results and ratings | `score_scrape.sh` | Daily during season | Updated results, Elo, chrono, ranks |
| Race predictions | `predict_script.sh` | Race days | Simulation spreadsheets, JSON, Hugo posts |
| Weekly recaps | `recap_script.sh` | Mondays in season | Weekly recap datasets and posts |
| Season rebuild | `season_script.sh` | May 1 | Full historical rebuild and site tables |
| Championships | `run_champs_predictions.sh`, `champs_script.sh` | Manual/event-driven | Championship predictions and summaries |
| Site publication | embedded Git operations / `deploy.sh` | After successful compute | Commits pushed to `main` |
| Parameter optimization | R scripts under `content/post/optimization` | Manual, long-running | Candidate model parameters and backtests |

## Historical operational baseline

- Time basis: UTC.
- Sports: Alpine, Biathlon, Cross-Country (`ski` internally), Nordic Combined,
  and Ski Jumping.
- Languages/runtimes: Bash, Python, R, Hugo.
- Cross-repository dependency: blog orchestration executes code and reads data
  directly from `~/ski/elo/python`.
- Main intermediates: CSV and Excel; publication data is mainly JSON and
  Markdown/Hugo content.
- Rollback today: Git history plus rerunning scripts. There is no explicit run
  manifest binding source versions, input snapshots, code commits, and outputs.

## Risks to remove incrementally

1. **One large side-effect boundary.** Pull, scrape, compute, render, stage,
   commit, and push occur in one scheduled flow.
2. **Mutable inputs and outputs.** Many scripts update files in place; a rerun
   is not clearly bound to an immutable input snapshot.
3. **Suppressed evidence.** Many child commands redirect output to
   `/dev/null`, which makes a successful shell exit a weak proof of data
   correctness.
4. **Platform forks.** macOS and Ubuntu copies of large scripts can drift.
5. **Implicit contracts.** File paths and column expectations substitute for
   versioned schemas.
6. **Broad Git writes.** `git add .` makes unrelated local edits part of the
   publication risk surface.
7. **Environment coupling.** Absolute home-relative paths and a shared virtual
   environment make execution hard to reproduce elsewhere.
8. **Partial dependency pinning.** Core Python libraries are pinned, while many
   visualization, scraping, storage, and ML packages are not.
9. **Testing side effects.** The existing test harness toggles shared test-mode
   configuration and exercises live scraper/simulation paths rather than an
   isolated immutable fixture run.

## Target contracts

Every compiled pipeline run should emit a small machine-readable manifest with:

- pipeline and run IDs;
- sport, event/race identity, and logical date;
- `ski` and blog commit SHAs;
- input Catalog entity IDs and versions/checksums;
- task status, start/end time, retry count, and error category;
- output paths, schema version, row count, checksum, and quality assertions;
- model/parameter version;
- publication decision and approver, when applicable; and
- lineage from raw inputs through ratings/simulations to published assets.

## Desired pipeline boundaries

```text
discover schedule -> ingest raw -> validate -> update ratings
                                      |             |
                                      |             +-> curated rating snapshot
                                      v
                              build predictions -> validate outputs
                                                       |
                                                       v
                                              render Hugo content
                                                       |
                                               explicit approval gate
                                                       |
                                                       v
                                                   publish
```

Compute stages must be rerunnable without publishing. Publication must consume
an already-validated output manifest and touch only declared generated paths.

## Operating checklist

Before changing a production pipeline:

1. Record both repository commits and working-tree status.
2. Identify inputs, outputs, network calls, and current side effects.
3. Define parity assertions before changing implementation.
4. Run in an isolated output location.
5. Compare schemas, row counts, key coverage, and deterministic checksums where
   appropriate.
6. Record the Belvedere/Learning Hive run and evidence in the dogfood Area.
7. Keep publication disabled until the Project gate explicitly enables it.

## Deterministic test pipeline

The first control-plane harness is `pipelines/test_pipeline.py`. It replaces
calendar waiting with an explicit logical date and a scenario matrix covering
race-day predictions, day-after results, Monday recap, quiet in-season days,
May 1 annual rebuild, and off-season behavior. It also verifies that a failed
producer blocks the website handoff and builds a tiny fixture site with the
production Hugo theme/layout/shortcode stack.

Run all gates with:

```bash
python3 pipelines/test_pipeline.py all
```

The real Alpine model handoff is also covered:

```bash
python3 pipelines/test_pipeline.py alpine-integration \
  --logical-date 2026-03-25 --n-simulations 250
```

It executes the production R simulation, Excel-to-JSON converter, contract
checks, baseline-shape comparison, and Hugo render in a disposable workspace.
The simulation now accepts explicit input/output roots, logical date, run ID,
seed, iteration count, and logging/environment controls while preserving its
existing defaults. This run exposed and fixed a hidden coupling where disabling
enhanced logging also prevented startlists from loading.

The gate now treats a content-addressed Parquet bundle as the authoritative
input. `pipelines/alpine_snapshot.py` converts the five current CSV sources to
typed, Zstandard-compressed Parquet, records full schemas/row counts/source and
object digests, and rejects altered objects. CSV is materialized only inside a
temporary compatibility directory consumed by the existing R script. A
`nordicnumbers.pipeline-run/v1` manifest binds that snapshot to code revisions,
parameters, task results, product digests, quality gates, and the explicitly
disabled publication decision.

`pipelines/s3_snapshot.py` implements the remote handoff through an
S3-compatible API. It requires bucket versioning, writes the five Parquet
objects before the snapshot-manifest commit marker, stores SHA-256 and identity
metadata, refuses mismatched existing keys, downloads atomically, and verifies
all content before exposing it. The pipeline-run manifest is stored separately
under `private/manifests/pipeline={pipeline_id}/run_id={run_id}.json`. Standard
boto3 credentials are used; secrets are never CLI arguments or report fields.

## Next action

Select or create the named non-production private bucket, enable versioning,
and provide a least-privilege credential through the runtime secret store. Then
run the already-tested round trip against that endpoint before Catalog
registration. No public bucket or publication permission is needed yet.



> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
