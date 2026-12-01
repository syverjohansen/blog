# Prediction accuracy: model audit and independent evaluation

**Updated:** 2026-11-30 22:43 UTC
**Parent:** [Master handoff](BLOG-MASTER.md)
**Status:** Data-quality, model-research and independent-evaluation threads are running; see the [active registry](BLOG-AGENT-COORDINATION.md#historical-initial-worker-registry). No new accepted out-of-sample baseline or predictive improvement has yet been established.

## Current checkpoint

Initial audits and diagnostic scoring are complete. Evaluator source fixes are in PR206, head `bedea079ce58a8b8dc9d2dd4fca553e139d43762`, pending direct review by E (`E-PR206-bedea07`). XC individual exporter PR207 is source-reviewed and awaiting user merge, not yet a verified real hosted run. Model Zone redesign PR205 is source-reviewed but has only 8/84 fully scored reference athletes. No accepted predictive lift is established. See the master/registry for exact release status; initial briefs below are retained context, not new active assignments.

## Goal

Establish how the existing forecasts perform, explain their inputs and calculations, and adopt changes only when independent chronological evaluation supports them. Belvedere, Airflow and a storage migration are not prerequisites.

Recent final-result and identity repairs restore trustworthy inputs; shared Summer display and deployment work improve correctness/reliability. None of these changes has yet demonstrated predictive improvement through a controlled out-of-sample comparison.

## Three T3 worker threads

The user-created analytical threads have started. Use isolated implementation checkouts and appropriate pinned code/data snapshots; shared repositories remain read-only. Pin those revisions and note open PR dependencies before analysis. Start with these briefs; the orchestrator owns priority, dependencies, integration and release decisions.

### 1. Ski — Results and athlete data quality

> Read `blog-checkout/handoffs/BLOG-MASTER.md` and this project first. Audit the accepted results and athlete identities used by prediction pipelines across all five sports. Check final-result selection, identity continuity, returning athletes and season transitions. Produce prioritized demonstrated problems, evidence and regression cases. Own observed-data correctness; coordinate rating-formula changes with the prediction thread. Record exact code/data revisions and unresolved evidence. Do not merge or publish from this worker.

First deliverable: a bounded audit of the current accepted dataset and known pending identity integration, with concrete examples and severity. Existing SJ/NC final-result fixes and open XC PRs are starting evidence, not proof that all historical identities are correct.

### 2. Ski — Prediction model research

> Read the canonical master and this project. Audit how current forecasts are calculated: input cutoffs, Elo variants, features, training cohorts, simulation and probability calculations by sport/event. Reproduce and explain the Amundsen-versus-Klæbo November 29 forecast from original pre-race inputs where retained. Separate explanation of the original forecast from a reconstruction using later repaired data. Propose testable improvements and give them to the independent evaluator. Do not merge or publish model changes from this worker.

First deliverable: an inventory of actual prediction paths and a reproducible explanation audit. If original input artifacts are unavailable, document the limitation instead of presenting a reconstruction as the historical forecast.

### 3. Ski — Backtesting and forecast evaluation

> Read the canonical master and this project. Establish a reproducible chronological baseline for current pipelines. Pin code/data snapshots; prevent future-information leakage in ratings, features, training, parameter selection and probability calibration. Evaluate win/podium probability quality, calibration and ranking performance by sport/event. Independently test the researcher's candidates against the same baseline/splits; return improvements, regressions and uncertainty. Do not tune on the final test set or publish model changes from this worker.

First deliverable: an executable evaluation contract plus a bounded baseline report. Prefer retained pre-race forecasts. Label causal retrospective replay separately, and explain gaps in source availability or historical model reconstruction.

## Evaluation contract

- Declare the forecast target, participant field, DNS/DNF/DSQ handling, result source and availability cutoff.
- Use chronological train/validation/test windows. Fit parameter choices and calibration inside the allowed training/validation data. Hold the final test period out of selection.
- Freeze cohort inclusion, score definitions, source repairs and baseline revision so candidate comparisons use the same information.
- Use event-level win log loss and suitable binary/position Brier scores, calibration diagnostics and ranking error where supported. Define each metric before computing it; also report field coverage and exclusions.
- Compare to current production and simple declared baselines. Break results down by sport/event; report sample sizes and uncertainty. A few correct winners or an aggregate gain cannot conceal a substantial subgroup regression.
- Preserve forecasts, actual results, metric inputs and run manifests so another worker can reproduce the result.

## Candidate ideas, not accepted improvements

Race-type/technique specificity; returning-athlete and inactivity treatment; coherent probability calibration; fallback behavior for sparse histories; training-window and recency choices. Investigate these after the baseline is defined. Do not assume any will help.

## Completion and decision gates

The initial phase finishes with a reproducible baseline, a model explanation audit, a prioritized data-quality report and an agreed evaluation protocol. A model change requires independent held-out comparison, explained subgroup trade-offs, passing correctness tests and the existing release/approval process.

The evaluator is preparing a bounded Python baseline under its own artifact root and has reported optimizer leakage/scoring defects that still need pinned reproductions. The model worker recovered original forecast artifacts. Keep current progress and thread identities in the coordination registry. Existing optimizer code must pass the independent leakage audit before reuse as acceptance evidence.


User modeling-priority question: evaluate whether posthoc period/elevation adjustments and placing-points targets are statistically appropriate. Current inspected XC individual source uses fixed wc_points target, GAM primarily missing-history fill (N_GAM_SAMPLES=0), weighted history+separate unpooled t-test gated subgroup bumps, bounded Gaussian score draws ranked withinfield. Concerns: hardpvaluegate/smallathletesamples/unweightedtestvsweightedbump, overlappingconditionconfounding, fixedplacingpoints/fieldstrength/floor, boundedscoreties, futuredependenthistoricalPeriod. These are model experiments requiring prospective evidence, not solved by infrastructure source merges. No formula adoption; retain noadjustment/periodshrink/contextjoint/rankingtarget candidates for samecohort comparison. CapturePR208 is now directEreview, nofitstarted.


Usermodelingdirection: internalmodeltestingzone selects SHIPPABLEMODELDESIGN/structuralsettings (target,context-effects/pooling,history/inactivity,uncertainty/teamstructure), notmanualathlete/featureweighttuning. Everycandidatelearnscoefficients/selectsfeatures(andhyperparameterswhereapplicable) insidetrain/validationonly. Finalholdoutcannotinfluenceautomaticselection. CscopesboundedMODEL-LAB-01afterreferencechapter, firstcurrentvsnoadjustmentcomparison, nofullgrid/heavyfit/adoption. Experimentsneedversionedfit/input/attemptreceipts+pairedmetrics/coverage/operationalgates andhumanreviewpromotion/rollback; ModelZonecanpublishreadableresults. CurrentBIC/positivefilter/GAMselectionisactualbaseline, notassumedoptimal.


## Testing Zone is internal only

Explicit user clarification: Testing Zone is internal development/research tooling, NOT a website section, public page, navigation item or public weight-tuning UI. It compares shippable model designs through reproducible experiments while feature selection, coefficient fitting and permitted hyperparameter selection remain automatic inside the training/validation boundaries. It produces private/local or CI experiment artifacts and review reports. Only reviewed shipped-model explanations and validated performance summaries may feed the public Model Zone. FantasyXC team builder is a separate reader-facing feature. Do not expand website scope to include the Testing Zone.


MODEL-LAB-01 deliveredartifactcontract(inspector/9gate tests), notworkingmodelrunner. Path `ski-artifacts/evaluation/model-lab-20261130`; execution_authorized=false, adapters_implemented=false,0fits/nullmetrics. FirstXCmenDistance_F_Indcurrentextra conditionmeanbumpsvsnone,sameautofit/featureselection/settings/rosters/chronology/RNG. Conditionsmayremaininselectedfeatures; no-extra-meanadjustmentdoesnotmeanignoreconditions. Causalinput/retention/roster/adapters/finalregistration/powermarginsstillgates; internalonly/nowebsite/adoption.


The [comprehensive prediction methodology](BLOG-PREDICTION-METHODOLOGY.md) is complete as a source-pinned reference and personally approved by E after championship/readability/link revisions. Approval does not certify runtime/causal rating history/model skill; those limits remain explicit.


> Persistence snapshot captured 2026-12-01T12:35:19.699567+00:00. Task/release statements above describe their recorded checkpoints, not a live status feed. Workstation artifact handles are logical provenance references; unbundled evidence is not available from this checkout. See [snapshot receipt](../research/evidence/doc-persist-20261201/README.md).
