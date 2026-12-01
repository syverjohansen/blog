# Model Zone

User-authorized November 30, 2026. Public route: `https://www.daehl-e.com/models/`.

The user wants a place to see the latest models by sport and event (for example ski jumping large hill), selected variables, weights/parameters, measured performance such as Brier scores, and expandable athlete inputs and adjustments such as period bumps.

## Acceptance

- Discoverable Model Zone navigation and responsive sport/event browsing across all five sports.
- Identify actual invoked model route and audited revision; distinguish production, historical examples and experiments. Candidate predictors, selected fitted terms, nonlinear effects and simulation parameters are distinct concepts. No invented coefficients or universal linear weights.
- Expand athlete breakdowns tied to exact model/event/run: input values, weighted history/base, period/altitude/fill contributions and final score/uncertainty where retained. Missing is distinct from zero. First evidence-backed example is original Nov29 Amundsen/Klæbo arithmetic, clearly historical.
- Show performance with definition/normalization, cohort dates and sample size, uncertainty, outcome/forecast provenance and diagnostic limitations. Existing 17-event retained-production evaluation does not measure current-code replay or prove improvement.
- Unknown fitted terms/receipts and unretained athlete contributions display clear unavailable states. Audited snapshot is not claimed to be latest hosted model.
- Versioned data contract and validation prevent joining current model cards to unrelated historical scores. Public-safe source links; no local machine paths in UI.
- Meaningful bounded Hugo/data attribution checks and mobile/keyboard verification; reviewable PR, no automatic merge/publication.

## Assignments

D owns page/navigation/templates, consumer validation and first-release PR in the isolated blog checkout. B owns public registry and historical athlete example export under `research/model-zone-20261130` in the bootstrap project. C owns diagnostic metric export under `evaluation/model-zone-20261130`. Workers coordinate the exact schema directly. Original audited artifacts remain immutable.

## Remaining release scope

Per-run instrumentation and retention are required to fulfill continuous tracking of the latest fitted variables/coefficients and athlete contributions for all sports. A static audit snapshot alone does not complete that requirement. The initial PR must expose this distinction and define the ingestion contract. The orchestrator must scope the compatible producer/export integration after that contract is concrete. No heavy fits/simulations are needed to build the page; no new model policy is adopted by this feature.

Operational readiness for prospective evaluation remains unresolved. Registration-v0.1 margins/sample floors are proposals, not approved accuracy claims and not public badges.


First-release checkpoint: [blog #203](https://github.com/syverjohansen/blog/pull/203), head `970c803228ef2195028d4b8c9c42203a00519965`, base `1fe63e5c082b6518f294875c8340a0f8363992fc`. Worker reports17 meaningful tests plus schema/hash-gate/render/mobile verification. Independent delegated review running (see active-workers.json). Latest fitted state/automatic run producer integration remains outstanding under RUN-EXPORT-01; current cards say Not recorded and historical scores remain separate. No merge or production publication.


Independent review corrections pushed as `3388e2898b9edaf59012e4d206403835a505ee0b`: pin reviewed archive event/run/model/variant/publication artifact binding, derive/check outcome coverage and partitions, harden mandatory future-run identities and UTC timestamp types.19tests, lint and schema/semantic checks pass; static public payloads unchanged. Review report is `ski-artifacts/reviews/PR203-970c803` (file). No second delegate requested for these direct fixes. Hosted CI pending; no merge/publication.


Model Zone release ancestry correction: PR203 merged970c803 at20:47:25 as b6da8767, before3388e2898b review corrections were pushed. Root opened [blog #204](https://github.com/syverjohansen/blog/pull/204) with only those corrections; public JSON unchanged. No automatic merge/publication. Main does not yet contain the corrected import guards; no live verification claimed.


## User-directed redesign: MODEL-ZONE-UX-02

The user rejects the audit-first page as unreadable. Intended audience: undergraduate statistics student. Model Zone must be last in the top bar immediately after Games. Main page must teach actual equations, parameter/history weights and visually show what drives athlete scores, with period/elevation what-if controls and dated current athlete comparison. Implementation versions/source manifests belong in secondary technical details, not the main learning flow.

D owns redesign/navigation/interactive visualizations; A owns DATA-SCENARIO-01 current accepted-data fullfield input export; B supplies exact actual invoked math while continuing exporter corrections. Working supported XC event explorer first; other event routes must not imply supported scenario math without evidence. Show current snapshot date and event assumptions, not the old original athlete pair as current. Separate score/rank sensitivity from recalculated win probabilities; probability claims require coherent fullfield computation. Missing fit/fill contributions are unknown, not zero; complete-history subsets must be explicit, without silently dropping sparse roster members. Existing diagnostics remain secondary and clearly historical. No model policy changes/heavy fits are part of UX redesign.

Acceptance: nav last afterGames; readable equation with symbols/units/term explanation; visually interpretable history/component contributions; responsive athlete comparison; period/elevation change+reset with exact source-formula parity tests; names/keyboard/mobile checks; technical lineage unobtrusive but retained. Reviewable separate PR from current main preserving earlier review corrections.


Visual direction correction: user says current Model Zone looks vibe-coded and unlike the existing Hugo statistics blog. UX02 must reuse native theme typography/content width/spacing/colors/link and table conventions; use a restrained statistical article structure with equations, conventional tables, labeled charts and integrated compact controls. Remove dashboard card/pill/gradient/shadow styling where inconsistent. No new brand/design system. D must compare existing methods/statistics page styling and redesigned desktop/mobile evidence. Functionality and honest scenario semantics remain required.


DATA-SCENARIO-01 coverage checkpoint: current prepared primary/elevation history produces only8/84complete-history athletes (18required),76need actual fitted GAMfill contributions, includingAmundsen16/18. This is prototype coverage, not fulfillment of full current-athlete explorer. Preserve84reference members, no unsupported totals/zero fills, no ranking mixed scored/unscored athletes. Any comparison ranks are explicitly within8supported subset. Need reviewed exporter integration and bounded actual fitted current-run receipt to close coverage; no heavy job started. Cached committed elevation history is stale; actual hosted primary-to-elevation helper on ownedcopies is the declared lineage. Scenario field is Ruka reference, not officialDavosentries.


Frozen DATA-SCENARIO-01 payload SHA `6a0b1900cc11483408b6e2f597c8a2cbeef771f5d7732c55f4096a34cd6b25b2` at `ski-artifacts/audit/model-zone-scenarios-20261130`. Public copy allowlist: scenarios.json, parity-cases.json, validation-receipt.json, public-manifest.json.84reference rows,8fullyscored/76sparse,83resolved/1identityunresolved (reference340). Worker5060checks and independentRprocess byte reproduction; root verified scenario hash, independent semantic review remains part of upcoming UI integration review. All altitude gates inactive, so control must not invent a change. Actual source-called period effects and supported-subset mean order only; no fullfield ranking or win probabilities. Full fitted export required to fulfill broader user explorer.


UX02 delivered [blog #205](https://github.com/syverjohansen/blog/pull/205), base006556a/head3676701a29487035f9dc82ca047dbce7e8564d87. Worker nativeHugo/navafterGames/equations/visuals/partialscenario implementation,8JS+8import+19preserved tests and bounded render/browser evidence. Separate independent review running; no merge/publication. Actual fullcurrentathlete coverage still outstanding (8/84only). Evidence `research/model-zone-ux-20261130` in isolated UIcheckout.


PR205 independent review requests2P2fixes: team-model weighted-history explanation is incorrect for actualteam route; mobilechart labels too small despiteboundedlayout. D assigned both corrections and targeted perrouteexplanation/renderedlabelsize+mobile proof.35boundedtests passed, but do not cover these findings. Full8/84scope gap remains. No merge/publication.


PR205 correction head a548ff8046816a2796ed94d3b65dbdfd85674911 delivered. D reports actual11route explanation branches,14CSSpxfixedchartlabels/focusablescroll,11Node/31Python,3203901280browserproof and exactscenarioreset; publicdataunchanged. Focused independent re-review running, hostedCIpending atdelivery. No merge/publication or fullcoverage claim.


CorrectedPR205heada548ff8 independentreview passedbothP2s, no boundedblockers.11Node/27Python/37variantbranches/13hashes independentlyverified;browserproofinspectednotrerun. NonblockingP3teamfallbackwording remainsfollowup. Report deliveredEreviewhub.8/84partialcoverage stilloutstanding; source/UIapproval notfullfeaturecompletion.


## CI refresh, season transition and improvement measurement

User requests ongoing automatic coverage beyond the fixed84-athlete prototype and next-season continuity. This section is a required follow-up plan, NOT implemented/proven by the merged source exporter or capture-only runner.

### Refresh and publication contract

Use successful accepted results/ratings/startlist updates to trigger or enqueue the relevant sport/event forecast and explanatory export. Derive participant membership from retained event/roster evidence, not the fixed84reference set or names. Stable IDs plus reviewed crosswalks; unresolved identities retain visible status. New/sparse athletes use actual declared fitted/fallback behavior and exported contributions; never require manual page creation or zero unknown fills. Scheduled reconciliation detects missed triggers. Serialize heavy jobs, deduplicate identical input/model/event hashes, and scope reruns to changed dependencies.

Retain immutable per-run model/event/season/roster/source artifacts. Automated schema, binding, coverage, component reconciliation, probability/count, numerical parity, privacy and website build checks precede pointer/publication changes. Latest-valid pointers are per actual sport/event/season and exact run, updated together only on success. Failures preserve the prior valid snapshot/date and expose stale/failed status plus actionable notification; a last-valid artifact is not silently current. Producer timestamps remain distinct from independently retained evidence. First implementation coverage is XC individual; other sport/team paths require explicit adapters and checks, not inherited claims.

### Next season

Resolve season from authoritative schedule/accepted event metadata. Validate accepted end-of-season/rollover state and archive the finished season; keep prior runs immutable and prevent mixed-season model/forecast/roster joins. Generate new-season rosters, accepted features, actual fitted artifacts and model explanations automatically from the reviewed training/update policy. Crosswalk returners and newcomers using stable identity evidence, not fixed lists. Run rollover, missed-season/returner, newcomer/sparse-history and late schedule-change fixtures. Model/hyperparameter/calibration changes require explicit reviewed versions and independent evaluation; calendar rollover must not silently adopt a new statistical policy. Legacy global-K dependency and cross-sport rating provenance gates remain unresolved for broad rebuilds.

### Knowing whether predictions improve

Retain baseline and candidate forecasts before each event from the same allowed input availability/roster, record ALL attempted events/statuses and compare against accepted official outcomes afterward. Define fitting, online-state updating, tuning/calibration and held-out evaluation policies before results, respecting actual production rolling refits rather than retrospectively claiming a frozen model. Candidate may run shadow-only. Measure paired event win/podium Brier (declare normalization), winner log loss, calibration and ranking error, with field/identity/DNS/unknown/failure coverage. Compare current accepted model and simple baselines on the same eligible cohort. Report uncertainty and dependence by meeting/weekend, subgroup regressions and operational failure/latency; no broad accuracy claim from a few races or a favorable training metric. Use confidence/power and reviewed practical margins; historical proposed numeric margins/floors remain unapproved. CI validates math/contracts; scheduled evaluation collects real outcomes and produces a human-reviewed adoption report. Model Zone performance updates only against exact evaluated model/run/cohort bindings. No automatic promotion merely because CI is green.


Public/internal boundary: user explicitly confirms Testing Zone is internal tooling and must NOT become a website page or navigation item. Public Model Zone explains shipped models and their validated evaluation; the separate FantasyXC builder supports reader team selection. Internal model experiments/reports remain outside the site.


> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
