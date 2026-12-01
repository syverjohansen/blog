# Blog UI and prediction experience

**Updated:** 2026-11-30 20:04 UTC
**Parent:** [Master](BLOG-MASTER.md)
**Status:** User-created worker running; initial scope coordinated, no result accepted yet.

Worker: [Blog Prediction UI Usability Audit](t3-thread://v2/f1305825-f4d0-4139-859a-d573d6769f82/49cf2e82-c037-49e4-83da-e781c6fdf184).
Isolated checkout `ui-checkout`, branch `codex/ui-prediction-audit`, base `99818a7be057452a2055dca71b7018ef8c689975`.
Evidence root: `research/evidence/2026-11-30-ui-audit` in that checkout.

## Goal and first slice

Audit race picks, race results, athlete pages and weekly recaps at desktop 1280×800 and mobile 390×844. Prioritize demonstrated usability problems and keep model/data semantics intact.

The bounded first implementation covers remaining predicted-winner visibility on detail pages, sport-section jump links and full-name wrapping on homepage/detail. Use existing `% win` semantics; no new model explanation or confidence measure is approved. Check prior #194 preview behavior before duplicating a fix. Return a small PR, browser screenshots/verification and remaining findings; do not merge or publish.

## Reported follow-up findings

Missing venue/discipline labels, unclear probability units/Participation semantics, Elo movers placed above finishing order, unexplained Summer/Break rows and recap Low/High Range. These are worker-reported observations pending the final evidence/priority report.

A later coordinated data contract may add stable forecast event identity, venue/discipline, start-list/source provenance and explicit generated/source-as-of timestamps. Do not infer them from sport/gender, filenames or modified dates. The orchestrator coordinates the contract with model and data-quality owners before implementation.

For task boundaries and current worker links, use [agent coordination](BLOG-AGENT-COORDINATION.md). Read shared source checkouts without editing them; all UI implementation stays in the isolated checkout.


UI release checkpoint: PR [#202](https://github.com/syverjohansen/blog/pull/202) merged by user at 2026-11-30 20:16:18 UTC as `1fe63e5c082b6518f294875c8340a0f8363992fc`. Main CI and Cloudflare production deployment were still in progress when checked. Prior isolated render/browser evidence remains valid for the PR head; production live verification is pending.


> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
