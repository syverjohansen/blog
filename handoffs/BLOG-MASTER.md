# Nordic Numbers: master handoff

**Updated:** 2026-11-30 22:43 UTC
**Version:** 0.10
**Direction:** Improve trustworthy data, forecast evaluation and understandable model exploration. Belvedere is deprioritized. This T3 thread orchestrates; implementation workers own fixes, and E - Ski Review personally reviews code in the existing E thread. No background review agents are authorized by the current user preference. User controls merges and production publication.

## Read first

- [Live worker registry](active-workers.json): tasks, artifact paths, review assignments and release heads.
- [Agent coordination](BLOG-AGENT-COORDINATION.md): result/evidence contracts and chronological checkpoint log; newer entries supersede older status.
- [Model Zone](BLOG-PROJ-model-zone.md): current user-directed undergraduate-statistics redesign and scenario explorer.
- [Prediction accuracy](BLOG-PROJ-prediction-accuracy.md): original audit scope and evaluation constraints; current task states are in the registry.
- [Daily reliability](BLOG-PROJ-daily-pipeline-reliability.md): verified recovery evidence and operational risk history.

This is a dated repository snapshot of the canonical handoffs. Ongoing local edits are not automatically synchronized; see the snapshot receipt in README.md. A proposed generic dispatcher is not implemented.

## Current release state

Checked directly against GitHub at the timestamp above.

- Ski [#163](https://github.com/syverjohansen/ski/pull/163) MERGED as `9dc47efe328f8998f6ab4f5f0a21ce97725390f5`: candidate-only Alpine duplicate cleanup tool/tests/map/docs. Independent source and integration reviews passed. No cleaned histories/rating streams were installed or replayed.
- Ski [#161](https://github.com/syverjohansen/ski/pull/161) merged the original final-classification guard version as `f99673eba48fae8ef93cc512dcb9cf6b6184ba4d`. Review corrections were pushed afterward and are in MERGED [#162](https://github.com/syverjohansen/ski/pull/162), head `2f0095648f2388fbe0a5ed07cd500f3e059286a1`; CI passed. Corrections merged as `5034096435eccc877fa557f403356a63a33584ab`.
- Blog [#203](https://github.com/syverjohansen/blog/pull/203) merged the original Model Zone as `b6da8767adcffc6ebae501114c01a7324f38519b`. Review corrections are MERGED [#204](https://github.com/syverjohansen/blog/pull/204), head `3388e2898b9edaf59012e4d206403835a505ee0b`; all seven checks including preview passed. Corrections merged as `006556ac8a6f6775a79173a35f037f109b372695`. Production/live verification is not claimed here.
- Blog [#201](https://github.com/syverjohansen/blog/pull/201) shared Summer display MERGED as `69f5280ec98158032344778631501adb249094b4`. Blog UI [#202](https://github.com/syverjohansen/blog/pull/202) merged as `1fe63e5c082b6518f294875c8340a0f8363992fc`.
- Ski [#159](https://github.com/syverjohansen/ski/pull/159) and blog [#196](https://github.com/syverjohansen/blog/pull/196) remain OPEN: general archive identity/catalog integration. Missing-catalog prediction fail-open finding must be resolved before source integration; then source159 precedes workflow196 and hosted verification.
- Blog [#200](https://github.com/syverjohansen/blog/pull/200) remains OPEN: guarded reuse of matching validated weekly artifacts. No stale reuse after source/model changes.

No automatic merges or production publication are authorized for workers. No root PR watches are active.

## Reviewed prediction methodology reference

[Full prediction methodology](BLOG-PREDICTION-METHODOLOGY.md) is complete as a pinned source reference and personally approved by E after revisions. It covers all five sports, team/relay/mixed formats, specialized forecast products, equations/parameters/adjustments/evaluation and known limits. Review and finalization hashes are retained in `../research/evidence/prediction-reference-finalization-20261130/finalization.json`. This is not proof of predictive improvement or universal runtime correctness.

## Current work and review ownership

1. **Model Zone PR [#205](https://github.com/syverjohansen/blog/pull/205):** MERGED as `cc3ea43d03e48ebc34e2ce7194bd7f3d03d72091`, head `a548ff8046816a2796ed94d3b65dbdfd85674911`. Native Hugo statistics-article styling, last menu entry after Games, equations/charts and partial scenario explorer. Earlier independent reviews cleared its bounded corrections; all seven checks passed at the last CI check. Merged by user; production/live verification remains separate.
2. **Evaluator PR [#206](https://github.com/syverjohansen/blog/pull/206):** MERGED as `533cc87ecacb9278a45b31d187cbd7d6cfb67722`, current head `bedea079ce58a8b8dc9d2dd4fca553e139d43762`. Prior reviews found partial-source team/individual routing gaps. C delivered general missing-field/three-valued correction. **E personally completed `E-PR206-bedea07` with no bounded blockers**, against parent `8df1200ee136ca238faf5e099270f02148bb355b`. Report: `ski-artifacts/reviews/E-PR206-bedea07/report.md`; all seven checks passed before user merge. Real numerical/operational proof remains separate. The previous background re-review task was cancellation-requested at the user's instruction. Do not start replacements or duplicate E's review.
3. **XC exporter PR [#207](https://github.com/syverjohansen/blog/pull/207):** MERGED as `8ce9ba3ea15f4d145bef00f8eb95d933feab4ca5`, non-draft, head `8549c9d0fd6c047889904d812dce8138b1267b61`. B integrated corrected run evidence exporter/workflow and dedicated 24-test no-skip CI gate. Earlier independent source-integration review cleared this pinned head; all eight hosted checks passed. Merged by user. No real fitted run, hosted failure-retention proof or full athlete capture has run.
4. **Scenario data:** DATA-SCENARIO-01 frozen at `ski-artifacts/audit/model-zone-scenarios-20261130`, SHA `6a0b1900cc11483408b6e2f597c8a2cbeef771f5d7732c55f4096a34cd6b25b2`. All 84 Ruka reference rows retained under future Davos assumptions; not official Davos entries or an issued forecast. Only 8 fully scored, 76 lack real GAM/fill contributions, one reference identity unresolved. No mixed scored/unscored rankings or invented probability changes.

E's direct review/report queue: `ski-artifacts/reviews/REVIEW-QUEUE.md`. E owns its queue and independent findings; root owns canonical handoffs, CI/release checks and assignment routing. E must review personally, not merely track delegated reviewers. Earlier delegated reports are retained evidence, not a policy for future assignments.

Original audit/evaluation exports remain immutable. The 17-event/1,221-entry retained-output diagnostic is small, with unverified exact starts, and is not current-code causal replay or proof of improvement. Current PR states were checked directly at the updated time above; CI pass statements refer to their recorded checks, not a new hosted model run.

## Next gated phases

- Finish E’s direct PR206 review and worker corrections as needed. User merges reviewed source changes. Then implement/verify a bounded publication-disabled current fit/capture to provide genuine model and full-field athlete contributions; CI/source approval alone is insufficient operational proof.
- Resolve coherent Alpine raw/stream/observation repairs and the rating rebuild policy. Candidate removes exactly369alias observations with retained bytes unchanged. Legacy global-max season counts affect K in potentially much earlier seasons; accepted rating-generation provenance is unknown. Observation cleanup does not authorize a full legacy rebuild.
- Fix SJ Age/Exp metadata only after reviewed DOB evidence and explicit experience convention. Current guarded scope tool makes0edits;406rows remain unresolved.
- Then test period shrink/ablation, sparse-history pooling and actual event-parameter routing with clean chronological evaluation. Do not adopt a change because its explanation seems plausible.
- Separately validate/rework hosted XC team classifier probability coherence and evaluate a joint model candidate. Team forecasts do not share all individual-model mechanics.
- Complete missing-catalog identity guard/integration and remaining reliability fixes. User goal remains reliable daily operation without manual troubleshooting.

## Internal Testing Zone

Explicit user requirement: Testing Zone is internal development tooling, not part of the website or navigation. It compares shippable model designs with automatic feature/weight fitting inside chronological training boundaries. Public Model Zone receives only reviewed model explanations and validated performance summaries. See [prediction accuracy](BLOG-PROJ-prediction-accuracy.md).

## Separate FantasyXC feature

The interactive FantasyXC team builder remains planned separately from Model Zone: complete eligible pools, valid roster/budget, editable personal start probabilities, expected team points and uncertainty, browser-local controls and reset. Canonical original scope: Interactive FantasyXC team builder (external coordination reference `handoffs/NORDIC-NUMBERS-MODERNIZATION.md`, line612; not bundled). Team uncertainty must use joint outcome information or explicitly justified covariance assumptions, not summed standard deviations. This work has not been assigned or replaced by Model Zone.

## Earlier verified production recovery

Ski160 merged as `a42b30e8d8d07fcd71d97bf00fb11825999ade98`: distinct SJ/NC Startlist/Results and strict finals.358SJ classified places/Elo repaired;138NC places already matched. Athlete publication75f8bcc4 and recap99818a7 deployed and live-verified:185publicJSON byte matches,24recap tables/1331rows, Summer candidate checks across20911athletes/80581rows/388435ratingvalues. These establish that recovery's publication correctness, not predictive improvement or current universal health.

[Retained recovery evidence](../research/evidence/2026-11-30-pipeline-recovery/README.md). [Earlier master](archive/BLOG-MASTER-2026-11-29.md). [Pipelines](BLOG-PIPELINES.md). [UI project](BLOG-PROJ-ui-prediction-experience.md). [Inactive Belvedere history](BLOG-BELVEDERE-DOGFOOD.md).


> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
