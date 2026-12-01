# Nordic Numbers handoffs

This folder is the durable coordination layer for the ski analytics and blog
system. It follows the same PARA convention as `~/cf/coordination`:

| Type | Location | Purpose | Naming |
|---|---|---|---|
| Master | `BLOG-MASTER.md` | Executive checkpoint and links | One canonical file |
| Projects | `BLOG-PROJ-*.md` | Time-bound work with a clear finish | `BLOG-PROJ-{name}.md` |
| Areas | `BLOG-*.md` without `PROJ` | Ongoing responsibilities | `BLOG-{area}.md` |
| Research | `../research/*.md` | Evidence and investigations | `{topic}-{date}.md` |
| Archive | `archive/`, `../research/archive/` | Completed or superseded material | Preserve; do not delete |

Current direction: prediction quality, trustworthy data and readable model exploration. Belvedere is deprioritized. Start with [master](BLOG-MASTER.md), [current worker registry](active-workers.json), [Model Zone](BLOG-PROJ-model-zone.md), [prediction accuracy](BLOG-PROJ-prediction-accuracy.md), or [daily reliability](BLOG-PROJ-daily-pipeline-reliability.md).

A-D own implementation lanes; E personally executes independent code reviews. Root coordinates priorities and release. Old review delegation/hub-only descriptions in historical logs are superseded. The [coordination document](BLOG-AGENT-COORDINATION.md) distinguishes current checkpoint from history. The FantasyXC interactive team builder remains a separate planned feature linked in the master.

These files are a dated snapshot. Further orchestrator edits require an explicit documentation refresh; remote copies do not auto-update. A generic dispatcher is still proposed, not running. Earlier recovery was verified live; current UI/exporter/evaluator source work is not universal production verification.

The [comprehensive prediction methodology reference](BLOG-PREDICTION-METHODOLOGY.md) has been personally reviewed by E; use it for source-pinned model equations and behavior across sports and formats.

## Reading order

1. Read [BLOG-MASTER.md](BLOG-MASTER.md).
2. Read the relevant Area document.
3. Read the active Project and its linked Research.
4. Follow the exact next action rather than reconstructing state from shell
   history or logs.

## Document lifecycle

1. Put a new investigation in `../research/{topic}-{date}.md`.
2. Fold stable findings into an Area or create a time-bound Project.
3. Add new Areas and active Projects to `BLOG-MASTER.md`.
4. Update the relevant documents after each meaningful implementation or
   evaluation checkpoint.
5. Move completed or superseded documents into the matching `archive/` and
   update the master. Do not delete historical evidence.

Use [TEMPLATE.md](TEMPLATE.md) for a short continuation handoff. Project and
Area documents may be longer when they are the canonical record.



> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
