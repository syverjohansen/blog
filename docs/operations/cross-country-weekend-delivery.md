# Normal XC weekend delivery

`cross-country-weekend-shadow.yml` now owns acquisition/bundle construction and
calls one `cross_country_weekend_delivery run` entrypoint for the normal model and
its products. It does not dispatch a second daily model to create Race Picks.
The script never runs experimental arms or changes participation/model math.

The ordinary source hierarchy remains official fields first, then qualified
announcements plus the existing historical participation estimates. Known
no-history omissions and true unresolved source claims remain separate in the
existing participation gate. Unknown participation is not an invented entry;
finish probabilities stay conditional on the positive-q candidate pool. There
is no multiplication by an independently estimated starting probability.

## Workflow and durable status

After the existing qualified builder/runtime steps:

1. Verify the exact run date/count/seed, reviewed phase evidence, every modeled
   schedule row, strict-prior histories, full source/identity gate and runtime
   masks. Evaluate only the production R reader/route declarations on the actual
   runtime CSV. No GAM or MC occurs in this preflight.
2. Prepare the existing all-five export plan when a compatible native family is
   independently certified. Unsupported per-event transport stays pending.
3. Persist the model-start marker, then call the unchanged weekly R once using
   the same production environment, simulation count and seed. Configure one
   numerical thread and a 2700-second child wall timeout. Normal workflow remains
   limited to 45 minutes. The runner makes no hard RSS-containment claim.
4. Recheck source participation/history and validate the existing workbook and
   model manifest. Finalize unchanged matrices into canonical Race Picks JSON
   plus `cross-country-individual.md`.
5. Persist Race Picks readiness **before** optional price capture or optimization.
   Run the existing Fantasy price helper, bounded local decision-capture hook
   (failure stays visible/nonblocking), and unchanged DP only before a bound
   game deadline. Price/optimizer failure affects Fantasy alone. Build the normal
   standalone weekly candidate with available optional Fantasy products.
6. The workflow stages/publishes ready Race Picks independently, then renders and
   installs the standalone weekly product independently. It triggers normal
   combined aggregation after Race Picks publication. No Fantasy recommendation
   content is appended to Race Picks. All source/scope reports remain artifacts.

`$SHADOW_ROOT/delivery/status.json` has explicit pending/ready/failed states for
`race_picks`, `weekly`, `fantasy`, `market`, plus model invocation count and actual
timestamps. GitHub job success is not a claim that all products are ready.

The attempt directory is exclusive. A failed/active attempt is never retried
implicitly. A closed invocation only returns its same hash-checked outputs; it
never calls R twice. An already accepted first forecast causes a hold rather
than a fresh fit or silent replacement. Operators must reuse that forecast's
saved artifact to recover optional missing products. Local staging rechecks
candidate pins and the clock; Git publishes with a normal fast-forward push and
fails on concurrent updates, without rebasing generated content over a newly
accepted forecast.

This is source wiring, not proof of a successful new production run. There have
been no production dispatches/acquisitions/models for this implementation.

## Future phase/deadline input

No future event may reuse the retained Davos December 12 authority. The normal
workflow auto-discovers **only a Git-tracked reviewed file** at
`pipelines/cross_country_weekend_phases/YYYY-MM-DD.json`, with its hash taken from
the exact source checkout. Manual operation can select a tracked plan in that
same directory; its SHA256 is derived from the exact accepted Git HEAD (within
the ten-input workflow limit). The standalone CLI still requires an independent
expected SHA256. No remote URL, dynamic
script or fabricated native family is accepted.

Missing independent phase/deadline evidence produces `pending`, zero model
calls, and false product-ready outputs. There is intentionally no guessed
midnight deadline. A phase plan may certify the common weekly deadline and all
modeled rows while leaving an unsupported daily format unexported; weekly and
Fantasy can then proceed independently. It cannot certify a new model law merely
by naming a format.

Required plan fields:

- `schema_version: nordicnumbers.xc-weekend-phase-plan/v1`, exact `logical_date`,
  timezone-bearing `forecast_deadline_utc` before every modeled event/phase;
- `sources`: retained official FIS evidence with relative file path, official
  HTTPS URL and SHA256, all bound by the independently reviewed plan hash;
- `modeled_events`: exact one-to-one matches of every consumed individual
  weekend row: `sex`, `race_date`, `source_race_id`, `meeting`, `distance`,
  `technique`, `ms`, `earliest_phase_utc`. No dropping later Sunday rows;
- `families`: independently verified source-roster→final family mapping with
  `sex`, `race_date`, `qualification_roster_native_id`, `final_native_id`,
  `meeting`, `distance`, `technique`, `earliest_phase_utc` and explicit boolean
  `model_compatible`. Missing/unsupported families are not invented;
- optional `fantasy_deadline_utc`, backed by the reviewed actual game-selection
  evidence. Its absence/expiry holds recommendations, not Race Picks.

No real future phase plan is fabricated in this PR. A reviewed next-event
program/phase plan remains a concrete external readiness input. Source evidence
is not a certificate of model adequacy, particularly for Heat Mass Start.

## Commands

The normal workflow supplies these existing roots automatically:

```sh
python3 -m pipelines.cross_country_weekend_delivery run \
  --root "$SHADOW_ROOT" --blog-root "$GITHUB_WORKSPACE" \
  --data-root "$GITHUB_WORKSPACE/external/ski/elo/python/ski/polars/excel365" \
  --ski-repository "$GITHUB_WORKSPACE/external/ski" \
  --source-schedule "$GITHUB_WORKSPACE/external/ski/elo/python/ski/polars/excel365/weekends.csv" \
  --logical-date "$LOGICAL_DATE" \
  --phase-authority "$REVIEWED_PHASE_PLAN" \
  --phase-authority-sha256 "$REVIEWED_PHASE_SHA256"
```

Local `stage-races` and `check-weekly-publication` only stage/check closed
candidates. They never push, submit a team, send email or acquire information.
The workflow owns publication, retains ordinary safeguards and never claims a
late reconstruction is prematch. Deliberate historical reconstruction uses its
separate explicitly reviewed protocol, not this future-only runner.

## Optional derived market handoff

`admit-market` is a saved-input staging seam for the separately owned market
producer. It does not call an odds API, calculate fair probabilities, normalize
partial markets, publish, or alter model tables. Supply an independently pinned
`nordicnumbers.xc-derived-market-handoff/v1` JSON with exact `logical_date`,
pre-phase `captured_at`, and tables keyed by `final_native_id`, `target` (Win,
Podium, Top-10) and exact `model_json_sha256`. Each row carries an existing model
`id`, unchanged `model_percent`, `median_implied_percent` and `book_count`.
Unknown price cells must be null with zero books; matched IDs are unique. A
bookmaker threshold percentage includes bookmaker margin; no de-vigging,
full-field normalization or expected-return claim is made. Output uses actual
model display names and followed Odds-API.io attribution. A second handoff never
silently replaces the first.

Market collection, entrant matching and its independent evidence remain owned
by that producer. This PR stages a validated derived candidate; it does not add
an automatic market collector/downloader or silently write an already published
fragment. Market absence cannot block either normal XC product. Weekly recap
scoring against actual outcomes is a separate contract: retrospective tables
must not enter a genuine prematch cohort.

## Verification

The source fixtures use a fictional future four-row weekend, real production R
CSV/route declarations, supplied model outputs, real normal workbook validation,
canonical all-five export and actual combined aggregator. Only the model boundary
and already independently tested source gate are supplied: no fit, MC, real
history or HTTP. The optional-success case uses the real price join and DP with a
supplied catalog. Negative fixtures cover changed evidence/pins, the obsolete
Davos authority, missing Sunday binding, F→FALSE, duplicate attempts, original
forecast preservation, expired publication, missing Fantasy deadline and market
identity/model-hash changes. A PR-only job in the same YAML requires R4.5.1 and
runs these fixtures with no skips; the production job is manual-dispatch-only.

## Event/source readiness seam (source review 2026-12-14)

The normal workflow (including calls dispatched by existing upstream schedules)
still calls the same `cross_country_weekend_delivery run` entrypoint. No cron or
second scheduling orchestrator is added. It now writes `delivery/event-readiness-before.json` after the normal
independent participation/identity gate and actual typed route preflight, before
its single normal R invocation. It writes `event-readiness-after.json` after
output validation. The new shared `forecast_event_readiness.plan_event` is a pure
projection of **already admitted** facts, not an alternative roster validator,
format authority, acquisition job or orchestrator. A hash supplied by an arbitrary
caller is not an admission certificate; the XC caller first executes the existing
`validate_participation`, `inspect_runtime`, accepted-history checks and pinned
phase/schedule checks unchanged. Their failures stop before any model call.

Each event binds its sex/date/source-native identity, optional independently
verified final-native family, schedule hash, phase-plan hash, earliest modeled
phase, common generation cutoff and the exact gate/mask source binding. There is
no Davos fallback authority for future dates. Missing evidence is `pending`, not
an empty field or an invented phase. A single shared weekly call still requires
admitted inputs for **every** modeled schedule row; incomplete source coverage
persists a pending matrix and makes zero model calls. Splitting such a bundle into
independent event fits is outside this change.

Official fields take precedence. Only the existing qualified announcement plus
historical-participation gate can make the conditional fallback pool ready.
Unknown `p(start)` values remain unknown in that input receipt; existing weekly
participation estimation and simulation are unchanged. Place probabilities remain
conditional on the simulated positive-participation candidate pool; the planner
never multiplies Win by independent participation or renormalizes it. A failed
normal admission is not changed to ready by a format name or a social post.

`generation.state=ready` means inputs are ready to generate once, **not that a
forecast exists**. The independent Race Picks/Fantasy/market states stay pending
until their own normal output receipts pass. Unsupported daily phase transport
is explicitly separate from existing weekly model output; it does not certify
sprint progression, HeatMassStart or another unsupported phase law. Optional
Fantasy failure cannot suppress validated Race Picks. Market readiness remains
pending until the existing supplied-derived-market validator passes; no prices
are collected here, and its event-level receipt is updated only for matched
admitted events. The normal output/source pins include the planner and persisted
matrices; a repeated command still reuses a closed attempt without a second fit.

The pure seam can describe a retained first forecast with its actual generation,
cutoff, source and artifact hashes. A later official source may be selected for a
future plan, while the existing first artifact remains immutable. The actual XC
controller additionally retains its original pre-fit occupied-output and
publication destination guards: later official availability cannot overwrite the
accepted first forecast or silently trigger a model rerun. Later deliberate
forecast revisions would require a distinct versioned contract; this change does
not create one.

### Accepted-source coverage matrix

The audit is bound to Blog `8dc4e6d3a237628f467e7323fbd40b4788f2c0a4`.
This is a matrix of existing source contracts and remaining adapter gaps, **not**
a claim that any current event has ready inputs or forecasts. No schedules,
rosters, providers, accepted numeric histories or real forecasts were fetched or
run for this source slice. All actual event/product states start pending until
their own evidence passes; format names alone never produce a ready state.

| Sport / format | Existing normal source/entrypoint | Missing official source / limits | Products and planner wiring in this slice |
|---|---|---|---|
| XC individual Sprint / Distance, M/L | `cross-country-individual-predictions.yml` → `cross_country_individual_publication prepare` / normal daily R | Daily official-field contract remains official-first. The shared weekly path can admit qualified announced/projected pools through its existing independent gate, not arbitrary price-catalog names. | Actual shared planner wired into normal **weekly** controller, not a new daily model. Race Picks requires exact supported phase family/current export date; weekly/Fantasy independent; markets supplied only. |
| XC later-day individual / HeatMassStart / sprint phases | Weekend schedule + separately pinned phase plan; all modeled rows bound before fit | No final/qualifier inference from row order. Weekly generic-route output is not a certified heat/progression model. Unsupported daily transport remains unsupported/pending; future-day Race Picks is not auto-exported as today's event. | Existing weekly output may proceed under its unchanged normal model semantics. No new HMS or sprint-progression law, and no new fallback authority. |
| XC Tour / Final Climb | Existing separate tour/final-climb workflows/publication controllers | Not migrated by this slice. Their specific format/source checks remain necessary; generic individual compatibility is not asserted. | New planner not wired to these controllers; format-specific evidence remains pending here. |
| XC Team Sprint / relay / mixed relay | `cross-country-team-predictions.yml` → team publication prepare/runtime + requested-family boosting preflight | Official team/member identity and existing fallback-rating contracts remain. Nonmodeled mixed/provider-only teams must be disclosed, not turned into DNS or fabricated entrants. No team announced-roster admission added. | Race Picks via existing team controller; existing standalone team-Fantasy contract separate. New shared planner **not yet wired** to team controller. |
| Alpine individual M/L | `alpine-production-shadow.yml` → hosted-input resolution / `alpine_shadow_runner` / candidate publication | Existing actual-source identity/probability guards required. No announced fallback or automatic admission by discipline label. Alpine results/two-run recovery is independently owned, not resolved by this planner. | Existing Race Picks only after its normal guards; no Fantasy adapter introduced. Planner not yet wired. |
| Biathlon individual / relay / mixed / single mixed | `biathlon-predictions.yml` → `biathlon_prediction_shadow` categories + normal publication | Classifying M/L or relay category does not certify every discipline's scientific treatment. Current authorized Pursuit route is unchanged, including its starting-gap limitation; no new hold or gap model. No announced fallback added. | Normal Race Picks unchanged; market handoff separate; no Fantasy adapter introduced. Planner not yet wired. |
| Nordic Combined individual / team / team sprint / mixed | `nordic-combined-prediction-shadow.yml`, `nordic_combined_prediction_contract` category/same-category-history requirements | Official acquisition/normalization and all existing identity/history/category rules still required. Compact/multiphase/team model compatibility cannot be assumed from category parsing. Missing source stays pending; no generic projection invented. | Existing publication guard unchanged; no Fantasy adapter introduced. New planner not yet wired; team/mixed phase adapter remains a concrete gap. |
| Ski jumping individual / team / mixed | `ski-jumping-prediction-shadow.yml` → `skijump_event_predictions`; individual/category contract | Existing per-event native family and qualified field/team projection controls govern. Optional `project_teams` does not imply an unrestricted fallback for missing individual rosters. | Existing independent per-event publication preserved, including first-forecast retention. No Fantasy adapter introduced. Planner not yet wired. |

The cross-sport function deliberately does not decide these model/format
capabilities. Future integrations must derive explicit capabilities and source
receipts from each accepted controller; unsupported or unverified combinations
must remain so. This first source slice changes no other sport's scheduler,
model, publisher, result dependency, notifications or probabilities.

### Supplied-fixture validation

The future fixture uses 2031-01-04/05, native IDs 901–914 and a separately hashed
fictional official program. The normal source-admission boundary is supplied
(the real gate has its own replay tests); actual typed R reader/route checks,
normal one-call controller, workbook validator, all-five exporter, staging and
aggregator run unchanged with a **model-output stub**, not a real fit or Monte
Carlo call. A qualified fallback delivers Race Picks while Fantasy fails and
market remains pending. A newer official receipt becomes preferred in planning;
attempting to stage over the first forecast fails with all original bytes and
one-call count unchanged. Missing one event's source coverage and failed normal
admission both make zero model calls. No forecast publication is performed.
