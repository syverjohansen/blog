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
