# DOC-PERSIST-01: portable handoff snapshot

Captured **2026-12-01 12:35:19 UTC**, from allowlisted canonical documentation and public-safe receipts. Base: `c21caef39d7e8b6e46ec54b9b3b57f0cdfd6da6d`. This is repository documentation, not a website page or a live task feed. Later orchestrator edits require an explicit refresh; this snapshot does not synchronize them automatically. Historical statements about PRs, running tasks and publication retain their original checkpoint dates, even where a later entry supersedes them.

Start with the [handoff index](../../../handoffs/README.md), [master](../../../handoffs/BLOG-MASTER.md), or [reviewed methodology](../../../handoffs/BLOG-PREDICTION-METHODOLOGY.md).

## Content and preservation

- [Source/copy manifest](source-manifest.json): exact input and output hashes, sizes, logical source IDs, capture time and transformations. Every allowlisted source was rehashed unchanged at the end of capture. The original 400-source packet, raw data, model/capture artifacts and private key/payload directories were neither read nor copied.
- The methodology's canonical final hash is `d999d3af52e5c9a425cc510479f29835db323aeb5937dc3500df188c9f3756f0`; E's approved pre-finalization content hash is `6bf7f1d8c726d89068fb73a3fea69ebb1383c5160b7a68a11afa424fd22b405d`. Packaging changes **only five link destinations**, preserving its prose, equations, parameters and source citations. Three small diagnostic receipts are copied; the fourth evidence link reuses the identical existing scenario JSON instead of duplicating it. The fifth points to E's portable report.
- [Finalization receipt](../prediction-reference-finalization-20261130/finalization.json) and [original status-only patch](../prediction-reference-finalization-20261130/metadata-only.patch) distinguish E's reviewed body from root's final metadata. Workstation locations in the receipt/patch are represented by logical origin handles. The patch records the original finalization; it is not a patch against the portable document's changed links.
- [E's personal review](../prediction-reference-portable-20261201/E-PREDICTION-REFERENCE-02/report.md) includes its small integrity, validation and deterministic-check receipts. The large frozen source packet is not bundled; GitHub source citations remain pinned.
- Other handoffs retain their dated operational content. Packaging adds snapshot notices, replaces obsolete local-only persistence instructions, fixes a dead registry anchor, and replaces machine paths with logical evidence handles. Those handles are **not download URLs or available filesystem paths**. The external FantasyXC coordination document is explicitly not bundled.
- Necessary linked modernization/recovery notes and small recovery receipts are included. The 3.9 MB public recap HTML is omitted; its original hash remains in the original checksum receipt. The source manifest separately records portable output hashes for any path-normalized JSON. Historical recovery is not a new live verification.

[Packaging diff](packaging-metadata.diff) shows source-to-copy changes; source workstation prefixes are normalized in this diff for portability. Whitespace-only cleanup outside the methodology is included. No mathematical or model-policy revision is authorized by this packaging task.

## Verification

Run `python3 research/evidence/doc-persist-20261201/check_snapshot.py` from the repository root. It checks copied-file hashes, every local Markdown link and fragment in the packaged documents, and the public-safe path boundary. An optional `--canonical-methodology PATH` compares the source against its expected hash and verifies that the portable methodology differs only in the five approved link destinations. It reads only that explicitly supplied document.

See [link and integrity results](validation.json). No model fitting, simulation, site generation, workflow change, merge or publication is part of this documentation task.
