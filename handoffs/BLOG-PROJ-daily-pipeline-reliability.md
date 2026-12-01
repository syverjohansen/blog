# BLOG-PROJ-daily-pipeline-reliability: reliable daily results and forecasts

- **Type:** Project
- **Status:** In progress; unresolved daily-run and data-freshness risks remain.
- **Updated:** 2026-11-30 19:55 UTC.
- **Parent:** [BLOG-MASTER.md](BLOG-MASTER.md)
- **Area:** [BLOG-PIPELINES.md](BLOG-PIPELINES.md)
- **Related project:** [Pipeline modernization](BLOG-PROJ-pipeline-modernization.md)
- **Scope:** `syverjohansen/ski` accepted results, identities and ratings;
  `syverjohansen/blog` hosted workflows, forecasts, site publication and combined
  Race Picks. This project does not change the separate paused Belvedere/Airflow DAG.

## Current checkpoint — November 30 (authoritative)

This section supersedes dated checkpoint/status statements in the incident history below. Production verification is complete for the November 30 athlete/SJ/recap repair; this does not certify later daily releases or close every reliability risk.

- Source ski #160 is merged as `a42b30e8d8d07fcd71d97bf00fb11825999ade98`: explicit Startlist/Results URL separation in SJ/NC and strict final classification checks. Reconciled all eight affected SJ finals / 358 places and replayed their ratings. All 138 NC Ruka places already matched.
- Athlete publication `75f8bcc4b0` and recap `99818a7be0` deployed. All 185 changed public JSON files matched candidates byte-for-byte; all 24 public recap tables / 1,331 rows matched. Five-sport Summer display checks covered 20,911 histories, 80,581 rows and 388,435 available rating values.
- Blog #201 remains OPEN: the generated display repair is live, but future main-based publication needs its shared code. Blog #200 remains OPEN for guarded weekly artifact recovery.
- General XC identity work remains OPEN: ski #159 before blog #196, followed by hosted/public verification. Do not claim that integration is already running on main.
- Retained [verification evidence](../research/evidence/2026-11-30-pipeline-recovery/README.md) supersedes temporary-only references. The one-off deployment follow-up completed and was disabled; no PR watches or active scheduled follow-ups remain.
- User deprioritized Belvedere. The next analytical priority is [prediction accuracy](BLOG-PROJ-prediction-accuracy.md), with the [proposed three-worker T3 model](BLOG-AGENT-COORDINATION.md). The user-created workers are now running; see the coordination registry. Correct publication does not establish better forecast accuracy.

## Objective and completion criteria

Make daily operation correct, observable and recoverable without manual
investigation of each child workflow. A successful daily release must prove:

1. Accepted results cover the expected completed events through the explicit cutoff.
2. Forecasts use the intended accepted-history revision and exclude target-day/future results.
3. Required forecast fragments exist for the explicit prediction date.
4. Publication contracts and Hugo rendering pass against the actual generated data.
5. The expected commit deploys and its public data is verified.
6. Waiting, failed and incomplete states are visible, with a bounded recovery path.

A dispatched child, green individual job or successful commit is not sufficient
evidence of the complete daily release.

## Historical operating checkpoint — November 29

This is a dated observation, not a claim that every subsequent daily run is current.

- Results cutoff under repair: **2026-11-28**. Prediction date: **2026-11-29**.
- XC sprint finals were repaired to use the separate final pages: Oskar Opstad
  Vike first among 75 classified men; Linn Svahn first among 69 classified women.
  Published places and pre/post-race Elo were checked against repaired histories.
- Ski-jumping's November 28 results were accepted and published. Pia Stütz is
  retained as canonical women's ID **570**; FIS competitor **273020**, code **220170**.
  Her identity-review [issue #175](https://github.com/syverjohansen/blog/issues/175)
  was closed after successful result processing.
- Nordic-combined's November 27 and 28 results were accepted in chronological
  order. Site publication remains blocked at the checkpoint below.
- All five November 29 forecast fragments now exist: **Alpine, XC, biathlon,
  ski-jumping and Nordic-combined**.
- [Blog #180](https://github.com/syverjohansen/blog/pull/180) and
  [#181](https://github.com/syverjohansen/blog/pull/181) are merged. NC site
  publication [46211020768](https://github.com/syverjohansen/blog/actions/runs/46211020768)
  and forecasts [46211064915](https://github.com/syverjohansen/blog/actions/runs/46211064915)
  succeeded. SJ forecasts [46210445285](https://github.com/syverjohansen/blog/actions/runs/46210445285)
  also succeeded.
- **The confirmed NC stale-input issue is fixed and hosted verification passed.**
  The retained production artifact's prepared men's history reaches November 28;
  the model received byte-identical history; its checksum matches the report.
  All 50 entrants passed forecast validation. Other sports still need the
  systematic freshness audit described by REL-01.
- Combined publication [46211385410](https://github.com/syverjohansen/blog/actions/runs/46211385410)
  succeeded and committed all five sports as
  `b17f08b36840333878ba880ddbdf30da48a69472`. **Cloudflare deployment succeeded;
  the public page was fetched and verified to contain the November 29 title
  and all five sport sections.** Live URL:
  https://www.daehl-e.com/post/race-picks/20261129/ . This daily release is complete;
  the reliability-hardening project and remaining risk register are still active.

## Prioritized risk register

Effort estimates are rough engineering estimates including meaningful verification.

| ID | Priority | Weak point | Failure mode | State / estimated effort |
|---|---|---|---|---|
| REL-01 | P0 | Forecast history freshness | A successful model run can use obsolete ratings or omit newly accepted athletes. | Known NC/SJ paths fixed and hosted verification passed. Audit other sports and add uniform freshness enforcement. |
| REL-02 | P0 | NC single-event replay boundary | Multiple events on one day or a missed daily run block automatic catch-up. | Confirmed restriction; 1–2 days. |
| REL-03 | P0 | No overall daily completion signal | Coordinator can succeed while children fail; combined publication can return success while waiting. | Confirmed behavior; 1–2 days. |
| REL-04 | P1 | Separate runtime/data/publication contracts | Code, checkout lists and validators disagree; fixture CI passes while the production path fails. | Repeated observed failures; #180 addresses two instances. Shared-contract work: several days. |
| REL-05 | P1 | Sport-specific identity behavior | Renames, transliterations and missing metadata can block results or produce provisional identities. | Persistent-ID/historical-results protection is not uniformly wired across sports; several days. |
| REL-06 | P1 | Source readiness and page interpretation | A startlist, qualifier, incomplete classification or delayed result is mistaken for accepted results or blocks the chain. | XC sprint boundary hardened; audit other acquisition boundaries and add readiness retries. |
| REL-07 | P2 | Date/revision/runtime drift | Stages choose different dates or revisions, overlap, or fail during dependency installation. | Explicit lifecycle parameters, revision propagation and execution-environment hardening remain. |

### REL-01 — Fresh accepted histories for every forecast

**Evidence at discovery:** The NC forecast workflow read cached
`elo/python/nordic-combined/polars/excel365/{men,ladies}_chrono_elevation.csv`.
The men's accepted history at
`relay/excel365/men_chrono.csv` includes November 28 results; the forecast file
contained no actual races after March 15. #181 now prepares NC inputs from
accepted histories; hosted evidence confirmed the fix. Ski-jumping demonstrated the
same failure family: a reviewed Pia alias existed, but its stale forecast
history did not contain her canonical identity.

**Required change:** Build isolated model histories from authoritative accepted
results, enrich them with venue metadata, and use the same prepared files for
identity matching, required-input checks and model execution. Record their
checksums and accepted-source revisions. Do not mutate accepted histories to
prepare a forecast.

**Acceptance:** A newly accepted athlete and changed rating reach both matching
and the model. Target-day/future results are excluded. A stale cached table cannot
be silently selected. The exact packaged workflow passes using the prepared files.

### REL-02 — Ordered, resumable multi-event catch-up

**Evidence:** `.github/workflows/nordic-combined-results-update.yml`, step
`Enforce supported replay boundary`, rejects an acquisition containing anything
other than one event. November 27 and 28 had to be dispatched separately. Two
same-day events cannot be separated by the date cutoff alone.

**Required change:** Enumerate supported missing events and replay/promote them
in chronological order, checkpointing each accepted event. Preserve unsupported
format and ambiguous-identity guards rather than weakening them.

**Acceptance:** Two same-day events and a two-day backlog complete automatically;
reruns are idempotent; an unavailable final does not corrupt prior accepted work.

### REL-03 — One release status across the child workflows

**Evidence:** `nordic-numbers-nightly.yml` succeeds after dispatching the sport
workflows. `combined-race-picks.yml` treats `status=waiting` as a successful job
and skips publication. This occurred while multiple required sport fragments
were missing.

**Required change:** Track one daily release with explicit event coverage,
results cutoff, prediction date, sport/stage states, source revisions and output
watermarks. Distinguish ready, waiting, failed, committed and publicly deployed.
Add a deadline alert naming missing producers and a bounded retry/recovery path.

**Acceptance:** A failed child or overdue missing fragment cannot leave the
operator believing the complete daily release succeeded. Waiting before the
publication deadline remains a normal, visible state.

### REL-04 — One contract, tested against the actual runtime and candidate

**Evidence:** Recent failures included missing Python modules in bounded
checkouts, different assumptions about unstarted women's seasons in generation,
artifact validation and smoke tests, and a global Alpine proxy check applied to
independent men's/women's sources.

**Required change:** Define runtime dependencies, required artifacts, valid
empty states and source modes in one contract per sport. Test the exact
workflow checkout and run captured production fixtures through all downstream
gates. Avoid tests that only assert text exists in YAML or use permanently
nonempty historical fixtures.

**Acceptance:** Cover staggered season starts, newly accepted athletes, team and
mixed events, multiple source modes, delayed/cancelled events and changed helper
imports. Generate, validate, render and verify publication candidates together.

### REL-05 — Consistent, persistent athlete identity

**Evidence:** Westgård/Westgaard and Skistad splits required reviewed aliases;
`STUETZ` did not previously normalize to `Stütz`. Ski-jumping now retains a
registry of 121 compatible source-ID mappings from the failed November batch
and can fall back to historical result comparisons.

**Required change:** Share the resolution policy across sports and forecast/
result stages: trusted source ID first; compatible metadata; unambiguous name
variants; multiple supporting historical results when needed. Persist confirmed
mappings and expose unresolved identities and metadata conflicts in the review
queue/daily status.

**Acceptance:** A renamed athlete retains the same canonical ID and rating
history. Ambiguous matches stay blocked; similarity alone never establishes an
identity. Legacy DOB conflicts remain visible and are not automatically cached.
For example, Kjersti Græsli's reviewed ID remains authoritative while a bad legacy
birth year is reported.

### REL-06 — Event readiness and source-phase checks

**Evidence:** XC's scheduled sprint URL correctly supplied qualification
startlists but was incorrectly used for accepted final results. Other sports
still have their own parsers and completion rules; equivalent mistakes must be
checked rather than assumed fixed globally.

**Required change:** At every acceptance boundary verify official completion,
event identity and intended phase, not just a table with numeric entries.
Retain raw source evidence and checksums. Classify unavailable results, source
outages, cancellations and parse failures separately, with bounded readiness
retries and reviewed exclusions where appropriate.

**Acceptance:** Start order never becomes finish order. An unavailable final
leaves accepted history unchanged and produces a clear waiting state.

### REL-07 — Explicit dates, revisions, overlap and dependencies

**Evidence:** Results cutoffs often default to America/New_York dates, while
publication/prediction stages often derive UTC dates. Some children receive
`ski_ref=main` and resolve a new revision independently. Concurrency locks are
workflow-specific. Python/R packages are installed during hosted jobs.

**Required change:** Derive results cutoff and prediction date once and pass
both explicitly. Bind the lifecycle to accepted-data and code revisions, with
safe freshness checks before publication. Coordinate overlapping manual,
nightly and forecast runs. Pin runtime dependencies and cache/build reproducible
execution environments. Define how corrected forecasts supersede an existing
same-date artifact safely.

**Acceptance:** Replaying an old run does not silently change its date or
inputs. An older overlapping run cannot overwrite newer accepted outputs, and
dependency installation does not routinely consume the publication window.

## Verification and recovery evidence

- XC sprint repair: [ski #155](https://github.com/syverjohansen/ski/pull/155), merged.
- NC replay/test fixes: [ski #154](https://github.com/syverjohansen/ski/pull/154)
  and [blog #176](https://github.com/syverjohansen/blog/pull/176), merged.
- Persistent SJ identities: [ski #156](https://github.com/syverjohansen/ski/pull/156)
  and [blog #177](https://github.com/syverjohansen/blog/pull/177), merged.
- Publication fixes: [blog #178](https://github.com/syverjohansen/blog/pull/178), merged.
- Fresh SJ forecast preparation and NC artifact validation:
  [blog #179](https://github.com/syverjohansen/blog/pull/179), merged.
- Runtime packaging/final smoke fixes:
  [blog #180](https://github.com/syverjohansen/blog/pull/180), merged.
- Fresh NC accepted-history inputs: [blog #181](https://github.com/syverjohansen/blog/pull/181), merged; hosted forecast verification passed.
- Accepted NC catch-up: [November 27](https://github.com/syverjohansen/blog/actions/runs/46206104696)
  and [November 28](https://github.com/syverjohansen/blog/actions/runs/46206203421), both succeeded.
- Accepted SJ results: [run 46207668151](https://github.com/syverjohansen/blog/actions/runs/46207668151), succeeded.
- Alpine November 29 forecasts: [run 46208692855](https://github.com/syverjohansen/blog/actions/runs/46208692855), succeeded.
- Latest NC publication failure: [run 46209440878](https://github.com/syverjohansen/blog/actions/runs/46209440878), final smoke rejected the empty women's table.
- Latest SJ forecast failure: [run 46209440904](https://github.com/syverjohansen/blog/actions/runs/46209440904), bounded blog checkout omitted the history helper.
- Local #180 verification: **473 blog tests passed with actual NC current tables
  overlaid**, NC publication contract plus all **11 Hugo routes passed**, and a
  real November 29 SJ R simulation produced validated workbooks for **61 men and
  57 women**, with **250 simulations** and zero unresolved startlist identities.
  These are local proofs; hosted success and public deployment still need checking.

## Next actions and sequencing

1. Retain the now-verified repair through blog #201; user controls merging. Complete ski #159 → blog #196 identity integration and blog #200 recovery integration as authorized, then verify their actual merged execution.
2. Follow the prediction-accuracy worker briefs for the new causal baseline, model explanation audit and data-quality audit. Do not treat passing publication tests as forecast-evaluation evidence.
3. Keep the accepted-history cutoff and final-page contracts in all future recovery work. Reuse expensive model artifacts only when their code/input hashes match.
4. Reassess REL-01–REL-07 against current code and hosted evidence before scheduling further reliability work. The risk register below records discovery-era gaps; later repairs may supersede individual statements. Do not rerun an old failure's repair sequence merely because it remains in the historical log.
5. Use asynchronous bounded workers and external completion tracking to keep the orchestrator responsive. Belvedere/Airflow is inactive for this effort.

Existing production reruns remain authorized in this session; PR merges are user-controlled. Predictive changes need independent evaluation before adoption. No unrequested platform redeployment or broad working-tree cleanup is authorized.

## Maintenance rule

After each meaningful change, update the risk ID's status and record the PR,
accepted-source revision, hosted run URL and publication/deployment evidence.
Do not mark a risk closed solely because unit tests pass or one child job is green.

## Recovery implementation — November 29

REL-02 and REL-03 implementation is in blog PR #187: https://github.com/syverjohansen/blog/pull/187. Awaiting merge and hosted verification; neither risk is closed. The supervisor uses dated receipts, per-stage bounded recovery, durable state in closed machine-maintained issues, and one incident/email for persistent incomplete releases. The NC batch runner replayed actual Nov 27–28 results in one pass and produced all four histories byte-identically to accepted source. Operational details and limits are versioned in docs/daily-release-recovery.md in that PR. Last night's newer failures are being investigated separately.

## November 29 overnight failures and repair PRs

- Blog #187 (https://github.com/syverjohansen/blog/pull/187) adds release recovery; it now forces XC site refresh after a result commit so reruns cannot skip repairing publication. Latest offline suite: 492 tests.
- Ski #157 (https://github.com/syverjohansen/ski/pull/157) reuses Alpine historical IDs, adds the two reviewed name-form aliases, and supports verified historical World Cup newcomers at 1300. All five reported identities were found in historical data. Source results suite: 24 tests; archived 128-row acquisition replays and a fresh 55-row full update closes all gaps without changing accepted files locally.
- Blog #191 (https://github.com/syverjohansen/blog/pull/191) fixes preceding-UTC-day cutoffs, validates/retains complete published SJ/NC forecasts on repeat polling (including crossing midnight), passes Alpine reference inputs, and recognizes AIN neutral athletes in site metadata. Source #157 must merge first; #187 is independent. Blog suite: 479 tests; both real failed forecast artifacts now retain published bytes; all 8,301 current XC athlete metadata entries validate.
- The actual scheduled coordinator 46238375933 began 2026-11-29 07:31 UTC despite its 00:15 schedule. Its current-NY-date cutoff included unfinished November 29 races. Native GitHub cron delays remain an external dependency; an independent missed-run watchdog is still needed to detect a scheduler-wide outage before a supervisor can execute.
- NC recovery succeeded through schedule 46327877970, results 46328069120, site 46328153523, and forecast/no-races 46328285136.
- XC recovery 46327873993 committed results, then failed at site metadata on AIN. After #191 merges, rerun XC with as_of=2026-11-29 and force_site_refresh=true. Alpine publication also awaits the source/blog merge pair.
- Existing Nov29 Race Picks remain published. These PRs are not yet verified on merged production; do not close REL-02/03/05/07 based only on offline tests.

Public NC November 29 race 3 verification: production JSON at https://www.daehl-e.com/python/nordic-combined/excel365/M/2027/race_3.json was fetched after recovery; every athlete ID, place, and pre/post Elo was compared against accepted source main. The recovery is verified publicly, not only by a green workflow.

## Merged production recovery — November 30 UTC

Ski #157 merged as 1de019c; blog #191 as cfcdb023 and #187 as 597a14bd. Latest failed runs were inspected again and predate those merges. Merged supervisor run https://github.com/syverjohansen/blog/actions/runs/46339305087 completed successfully and reported recovering (not release-complete), with no escalation problems. It persisted attempt 1 for Alpine, XC, and Biathlon before dispatch. Recovery cutoff is explicitly 2026-11-29, and XC carries force_site_refresh=true. SJ and NC were already ready.

Outstanding recovery runs: Alpine 46339342574; XC 46339346063; Biathlon 46339349473. Biathlon refresh establishes the newly dated receipt; it was not a new identity failure. Background completion watches are active. Verify their source/site output and rerun the supervisor after completion before marking the release recovered.

Merged recovery progress: Biathlon run 46339349473 succeeded with dated cutoff artifact biathlon-results-2026-11-29-46339349473. XC run 46339346063 succeeded and published blog commit 50421c7547859e1fbd5d8b3e029f781c0563c7c0 from ski 1de019c. Cloudflare deployment was still running during first public verification; the initial 404s/old lookup reflect the pre-deployment site and are not accepted as verification. A bounded background public check is active. Alpine remains in progress.

Alpine recovery 46339342574 succeeded and published blog f678fe7877b6fa1ff40257b7e067a028d6d90af2; source main advanced to f389d18. Supervisor recheck 46340148493 reports waiting, with no additional actions or problems: four sports ready and XC downstream roster evidence 46339885888 still active. No races are scheduled for Nov30. Public XC/Alpine verification still awaits Cloudflare; bounded checks and the roster-evidence completion watch remain active. Do not report the full release complete from the supervisor job's green execution status alone.

XC public recovery verified: November 29 race 3 contains 80 men and 70 women; every athlete ID, place, and pre/post Elo matches accepted source. Athlete 3483279 (VOLKOV Sergey) publishes as Individual Neutral Athletes/ain, and the neutral flag asset is live. This closes public verification of the AIN publication repair. Alpine public verification and final downstream/supervisor checks remain outstanding.

XC roster evidence 46339885888 succeeded and dispatched individual prediction run 46340535724, now watched. At this check, Alpine Cloudflare deployment f678fe7 remained in progress and its Nov29 race JSON was not public yet; XC's 150 results were reverified. No new producer failure was found.

Merged public verification completed successfully: XC M/2027 race 3 = 80 and L/2027 race 3 = 70; Alpine M/2027 race 4 = 28 and L/2027 race 5 = 27. All 205 athlete IDs, places, and pre/post Elo values match accepted source. Neutral-athlete metadata and ain.svg are live. NC's earlier 47 results were also verified. Public recovery of Alpine and XC is complete; only the downstream XC prediction chain and final supervisor complete-status check remain.

## Weekly recap lifecycle gap — November 30

Weekly recap had zero hosted runs: its workflow_run hook did not start after the explicit prediction chain. Blog PR #193 (https://github.com/syverjohansen/blog/pull/193), head 18cf6d9b, adds explicit Monday dispatch plus Monday cron, current-week Monday recovery input, and supervisor checks of missing/active/public weekly recaps. It also uses accepted SJ relay history, cutoff-isolated histories for all sports, successful Sunday results receipts, complete sport coverage, and retained per-sport model logs. A separate main publication checkout prevents recovery-branch code from entering main with generated content.

500 offline tests and changed-workflow actionlint passed. Actual prepared inputs for Alpine, XC, SJ, and Biathlon (both sexes) all reach Nov29, and four dated successful results receipts were verified. Recovery run https://github.com/syverjohansen/blog/actions/runs/46447311080 is running the repaired branch for 2026-11-30 and may publish only validated recap content/data. The lifecycle code still awaits PR merge. Continue through hosted generation, publication, and public verification; do not mark weekly recap recovered solely on these preflight tests.

Weekly lifecycle PR #193 merged as 4ac3a445. Recovery run 46447311080 is already executing the same repaired code (18cf6d9b) with a separate publication checkout; no duplicate run was started after merge. At merge verification it remained in bounded source checkout, with no failed step. Completion watch remains active. Generated recap and public verification are still pending.

### November 30 — forecast/identity audit and recap generation recovery

- Blog #194 (https://github.com/syverjohansen/blog/pull/194) removes the home/post-list six-winner cap. Actual Hugo-rendered Nov29 preview contains all nine metadata winners.
- Blog #195 (https://github.com/syverjohansen/blog/pull/195), head 50d48520, preserves XC Technique F as character. The original Sunday-only CSV was inferred as logical FALSE and selected Distance_Ms instead of Distance_F_Ms. It adds a deterministic logged seed, retained per-athlete calculation audits, and a guard against unresolved official roster IDs. Original published probabilities are preserved as historical output.
- Frozen Nov28-input reconstruction: Amundsen 88.13897 weighted WC points +10.14306 early-season adjustment =98.28203, Klæbo 89.13371 +0=89.13371; both simulation SD16. Period t-test p .00006303 versus .3804676. Original 84-person field yielded403/1000 versus191/1000 wins. Supporting 22-race histories per athlete and equations are versioned in docs/xc-forecast-audit-20261129. This explains the output, not a validation of the incorrectly pooled model.
- Svahn's season2026 Summer placeholder retains1773.95974; replay correctly regresses to1702.865779 before season2027. #195 makes profile Summer-row display consistent using .85*Pelo+.15*1300 without modifying accepted ratings.
- Ski #158 (https://github.com/syverjohansen/ski/pull/158), head d3a5d85, uses the existing Terenteva→Nepryaeva571 reviewed alias in the individual startlist builder and current prediction display name. The original run explicitly logged her official participation and then No ELO match. It also repairs provisionalIDs3483279→10554 Volkov,3501952→18660 Krouwel,3670343→17589 Turlybekuly against wider archive records. Six current result rows change identity/birthday/age; every rating/place/experience/currentnation and all archival bytes are unchanged. Metadata-only references are cutoff-bounded; their future rows never seed results or ratings. This repairs the examples; broader automatic archive candidate discovery remains open.
- Weekly recovery46447311080 failed generation for three concrete reasons: Biathlon Martin Uldal had five real Individual results but no GAM row (zero-length synthetic fill); XC standings MAKI versus Mäki failed transliteration; SJ aliases use canonical_sex rather than sex. Blog#195 and ski#158 fix those cases with regressions. The complete-sport gate correctly prevented an Alpine-only post. #193 is merged; earlier notes calling its successful generation pending remain superseded by this failed-run evidence.
- 503 blog tests,333 XC source tests and12 shared standings tests pass locally. New recovery https://github.com/syverjohansen/blog/actions/runs/46457969152 uses both fix branches with separate main content-only publication. Still pending hosted generation, public recap verification, PR CI and user merge. Do not mark these risks closed yet.

### November 30 — general XC archive identity path (supersedes targeted-only repair)

User explicitly requested a non-whackamole solution. Ski PR#159 https://github.com/syverjohansen/ski/pull/159 (01088e6) adds a date-bounded wider FIS/Russian identity catalog, automatic unique archive-name/sex resolution before newcomer creation, and durable FIS-code/page bindings with first method/date/evidence hashes. Existing rated history and raw archive identity are distinct: replay/promotion independently verify archive-only IDs, then use the existing private lower-tier Elo seed or1300 prior; raw archives never seed Elo. Official individual/weekend/Tour startlists retain FIS IDs and use the same registry/catalog. Likely duplicates/ambiguous IDs and contradictory supplied DOBs stop publication with review evidence; fuzzy scores never select an ID. Identity errors propagate instead of leaving stale CSVs usable.

Blog PR#196 https://github.com/syverjohansen/blog/pull/196 (457a0fd9) explicitly enables the catalog and commits the generated registry atomically with accepted results. Merge ski#159 before blog#196; code is reviewable and is not yet verified as a merged daily run. No existing rating/history edits are included.

344 XC tests and504 blog tests pass locally; changed-workflow actionlint and new-module unused-import checks pass. A holdout removed the three athlete aliases and their accepted rows: the general path still returned Volkov10554, Krouwel18660 and Turlybekuly17589 with archive_unique_name. Ten synthetic archive regressions cover unseen athletes, Russian-only records, nationality changes, future exclusion, ambiguous/near matches, stable-ID conflicts, preserved lower-tier seeds, shared FIS parser IDs and return under a completely changed display name using persisted binding.

Remaining boundaries: completely changed names without any prior stable-ID evidence still need evidence/review; team-result membership retains its separate contract. The new archive-root workflow argument is wired to individual daily results. PR CI and post-merge hosted/public verification remain pending; REL-05 is improved, not universally closed. Versioned contract: ski docs/xc-archive-identity-resolution.md.

### November 30 — weekly recap recovery published, deployment verification pending

Recovery46457969152 failed again before publication: Biathlon's prior fix assumed atomic Points while Place=0 made the vectorized converter produce list columns; XC's empty current-season Summer cohort generated list-valued features; SJ had the same sparse-history fill failure. Blog PR#197 https://github.com/syverjohansen/blog/pull/197 (f780eeaa) shares numeric history completion across all three sports, returns scalar zero for offseason/NA places, guards empty model training, and selects each active athlete's latest actual post-race ratings when the open season has no Summer row. Actual local generations for all three sports completed successfully. 505 tests and all PR checks passed.

Recovered Alpine tables came from run46447311080; both source-history hashes exactly match current accepted Alpine histories. All24 tables across4 sports passed the existing shape/nonempty contract plus finite-value and standings-probability bounds checks. Hugo rendered the real recap template with24 tables and all sport/week-date headings. A separate main-based publication checkout committed only the post and24 data files as bf73ecf9c7 and pushed main. No unmerged pipeline code was pushed. Expected public URL https://www.daehl-e.com/post/weekly-recap/20261130/ — first pre-deployment fetch still404. Continue Cloudflare/public verification before declaring live. PR#197 remains the permanent generation fix for future weekly jobs; hosted recovery run itself remains failed.

Weekly recap public verification COMPLETE: canonical https://www.daehl-e.com/post/weekly-recap/20261130/ returns HTTP200. Parsed the actual public HTML: correct November23–29 week, all4 sport headings,24 tables, and each of8 standings leaders matches the validated generated JSON. Production content commit bf73ecf9c7. PR#197 remains OPEN/MERGEABLE/CLEAN with passing checks and must be merged to retain these generation fixes for future weekly jobs. Today's recovered content is live; the older hosted recovery run remains failed and was not represented as successful.

### Continued hosted verification after publication

PR#197 remains open; user said Continue. Started hosted generation46476048437 with the repaired runtime, then found the source checkout still fetched whole archive folders. Those four folders contain202 files totaling1361MiB, while relevant flat inputs total192MiB. Canceled that run while it was still in source checkout, before any generation/publication. Head a5000032 narrows the workflow to explicit histories/schedules/elevation/alias files, including accepted SJ relay histories;8 workflow tests and actionlint pass. Model code remains f780eeaa, already verified on actual local inputs. Replacement hosted run https://github.com/syverjohansen/blog/actions/runs/46476643187 executes the latest head. Continue through generation, publication, and renewed public verification before reporting hosted recovery successful. Existing public recap bf73ecf9c7 remains live during this test.

### November 30: retained-model publication recovery

PRs #197, #198 and #199 are merged: numeric/sparse recap history fixes,
exact source input checkout, and bounded candidate Hugo rendering. The November
23–29 recap is publicly live; its 24 tables and 1,352 rows were verified against
the initially published local artifacts.

Hosted run 46476643187 passed all four sports' model generation and validation,
then was intentionally cancelled during its obsolete full-site render. Its
retention step succeeded; this run is cancelled, not an end-to-end success.
PR #200 adds explicit guarded `reuse_run_id` recovery. Local recovery from that
actual run passed all eight accepted history signatures and 24 artifact checks;
516 offline tests and actionlint passed. Hosted recovery run 46490145200 is now
executing from the PR branch. Publication still uses a separate main checkout and
copies only generated content/data. Final hosted/public verification follows.

Hosted recovery 46490145200 completed successfully: trusted artifact recovery,
all four sports/24 tables, bounded Hugo render (98 seconds), generated-data-only
publication, and evidence retention. Published main commit
`11d1161631ab4d06a7d40b2d41f6a71ec921be28`; Cloudflare deployment succeeded.
The canonical https://www.daehl-e.com/post/weekly-recap/20261130/ was fetched after
deployment and every header, row and visible value in all 24 tables matched the
retained hosted recovery artifacts: 1,352 rows verified. Recovery provenance and
24 payload hashes also matched the independent local recovery. PR #200 has all
seven checks passing and awaits the user's merge. No active PR watch was started.

### November 30: ski-jumping final-result corruption (source PR #160)

The user's November 29 screenshot exposed corrupt accepted result history, not
just a display error. All eight current-season individual schedule links point
to qualification pages. The old results parser accepted numeric start-list
positions without proving final classification semantics. The earlier green
site/recap checks established agreement with those accepted inputs and therefore
missed the underlying source error.

Ski PR https://github.com/syverjohansen/ski/pull/160 contains generic dated final
selection, qualification/start-list rejection, complete-season reconciliation,
batch identity lookup-method consistency, source receipts, and repaired accepted
men/ladies histories. All 358 classified finishers in eight FIS finals matched
existing identities and exact official places. Replay preserves earlier seasons
and November 20 mixed-event Elo; each individual Overall/hill update is zero-sum.
102 local tests and both hosted PR checks passed. Local production site generation
also matched all 358 places and before/after Elo values to repaired histories.

Source branch: fix/skijump-final-classifications, head 695eeaa. Live site still
uses old accepted data pending user merge. After merge: dispatch ski-jumping
site-data-update.yml, verify all eight public result tables and athlete current
ratings, then rerun affected weekly recap models from corrected inputs. Do not
reuse old recap model artifacts: history hashes changed. A branch-only site
publication was avoided because the next main-based job would restore corrupt
ratings. November 29 podiums: Embacher/Langmo/Hörl; Prevc/Fettner/Reisch.

Local retained evidence: temporary-artifact/jp-final-repair (official HTML/results),
temporary-artifact/jp-final-identity (all mapped identities),
temporary-artifact/jp-final-candidate (reconciled/replayed CSVs and receipt),
temporary-artifact/jp-final-site-candidate (generated site JSON). Source-repair receipt
is checked into docs/evidence/skijump-finals-20261130.json in PR #160.

### November 30: shared profile publication and explicit result URLs

User authorized fixing shared publication behavior, regenerating affected
histories, and live verification, and requested distinct start-list/result URLs.
Ski PR #160 now also appends Results to SJ/NC races.csv, preserves it in weekends,
retains paired finals in scraper serialization, prefers Results for acquisition,
and validates dated final selection and official classification semantics. Legacy
schemas remain readable; unverified future final URLs remain blank and resolve
when acquisition runs. Current completed finals all have explicit verified URLs.
NC's 48/43/47 Ruka classifications matched all 138 accepted places through existing
reviewed IDs; no NC result replay was needed. Source head 1f666df; both CI checks
passed. 112 SJ tests, 53 NC tests (one skip), plus 14 SJ and 10 NC schedule/shadow
and promotion tests passed with required scraper dependencies.

Blog PR #201 (dfc4a14f) shares offseason display across every sport and both full
profile chunks and latest-season overlays, deriving 85/15 regression from Pelo
without mutating model histories or discounting twice. 508 tests pass. Generated
all five sports from the pinned accepted/JP-repaired histories and verified
20,911 athlete histories: 80,581 Summer rows, 388,435 rating values, plus overlays.
Published only 185 generated JSON files to main as 75f8bcc4b03b9559eae1a1c52a451c8a3cc54cd8;
all six production GitHub checks pass, Cloudflare deployment/public hash check
pending at this note. PR #201's seven checks pass. Source/model histories and
pipeline code were not pushed to main by that generated-data publication.

Recomputed only SJ's weekly recap models from repaired accepted histories;
unchanged sports reuse byte-identical validated hosted artifacts. Actual R
calculation passed; six SJ tables validated; bounded Hugo render matched all 24
tables and 1,331 rows. Ready under temporary-artifact/jp-corrected-recap; awaiting the
athlete deployment before recap publication. Final public proof supersedes these
pending notes. PRs #160 and #201 still require user merge for future main jobs.

Published corrected SJ recap/post as blog main 99818a7be0 after all 24 candidate
HTML tables/1,331 rows passed. All six production GitHub checks pass for both
75f8bcc4b0 and 99818a7be0; Cloudflare checks remain in progress. Public Svahn
Summer row still old at last fetch, including cache-bypassing request; HTTP uses
max-age=0,must-revalidate, so do not claim live repair yet. Full live checks are
ready in temporary-artifact/verify-live-athlete-publication.py and the recap verifier.

Automatic bound-thread follow-up scheduled for 2026-11-30 19:50:05 UTC (14:50 EST),
one-off task scheduled-task:ad24cfe2-9e91-4d9e-ac38-2e52deca7a90. It will finish
production verification or continue deployment triage without requiring a user
prompt. No PR watchers active. PRs #160 and #201 are green and await user merge
for future main-based runs; generated data is already published.

### November 30: final production proof completed

Both Cloudflare deployments 75f8bcc4b0 and 99818a7be0 succeeded. The scheduled
follow-up verified all 185 changed public JSON files byte-for-byte against the
validated candidates (zero failures). Public recap HTML matched every header,
row and visible numeric value in all 24 tables / 1,331 rows. Live Svahn (L/3190)
Summer 2026 Elo is 1702.8657790261502. Live November 29 men's podium is Stephan
Embacher / Isak Andreas Langmo / Jan Hörl; ladies is Nika Prevc / Lisa Eder
(the existing canonical identity for Lisa Fettner) / Agnes Reisch.

Full public-file hash report: temporary-artifact/verified-athlete-publication/report.json.
Spot-check proof: temporary-artifact/verified-athlete-publication/spot-checks.json.
Public recap snapshot: temporary-artifact/jp-corrected-recap/live.html.

Ski PR #160 merged at 19:49:10 UTC as a42b30e8d8d07fcd71d97bf00fb11825999ade98.
Blog PR #201 remains open with all seven checks passing; it must merge so future
main-based site publication uses the shared Summer display rule. PR descriptions
were rewritten with actual deployed proof. The one-off follow-up task
scheduled-task:ad24cfe2-9e91-4d9e-ac38-2e52deca7a90 is disabled; no further run
is scheduled, and no PR watches are active.


> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
