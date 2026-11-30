MODEL ZONE FIRST RELEASE — 2026-11-30

Base: 1fe63e5c082b6518f294875c8340a0f8363992fc
Branch: codex/model-zone
Implementation and public payload contract: docs/model-zone.md

Evidence:
- import-validation.json: both supplied Draft2020-12 schemas and semantic attribution/arithmetic checks
- evaluation-source-verification.json: exact frozen17event/22cohort values and intervals preserved
- attribution-tests.txt:17 counterexample/positive tests
- hugo-render.txt: bounded production-template build,21pages
- hash-gate-negative-test.txt: intentionally invalid manifest rejected by Hugo
- render-checks.json:37server-rendered variants,22diagnostic cohorts, no-JS detail availability, fragments/IDs
- browser-verification.json: desktop/mobile/filter/keyboard observations
- screenshots/: browser PNG evidence
- evidence-manifest.json: payload and screenshot SHA256s

No fits, model generation, merge, production writes or workflow changes. Earlier PR202 UI evidence remains unchanged.

Known limitation: current audited fitted coefficients/selected terms/latest-run receipts are not retained. The source snapshot, original Nov29 reconstruction and C historical diagnostic refer to different evidence versions. Source-generated unretained per-run exports need a distinct reviewed adapter from trusted retained-run receipts. No historical metric attachment by family/sport/date.
