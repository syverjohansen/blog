# Cross-country history authority

One accepted Ski source snapshot supplies canonical history. The artifacts below
are different stages of that lineage, not interchangeable databases.

| Stage | Actual producer and inputs | Output / authority |
|---|---|---|
| Official observations | Ski `cross_country_results_backfill.py` uses the accepted schedule and retains FIS response evidence under the isolated acquisition output. | Raw result rows, native FIS identifiers, source URL and SHA. Evidence of observations, not Elo or automatically accepted identities. |
| Identity and accepted Elo | `cross_country_results_update.py` composes existing `cross_country_results_identity.map_identities`, `cross_country_results_elo_replay.replay_results`, and `cross_country_results_promote.promote_results`. The Blog `cross_country_results_batch.py` authenticates and stages chronological promotions. | Ski `elo/python/ski/polars/excel365/{men,ladies}_chrono.csv`, including recorded pre/post Elo columns. Team histories are separate roles under `relay/excel365/`. Existing registry/alias APIs remain authoritative; this change adds no matcher or identity store. |
| Prediction-only supplemental Elo | `cross_country_prediction_elo_pipeline.py` composes lower-tier FIS acquisition, as-of identity classification and fixed-anchor replay. | `fis-prediction-ledger.csv`, a separately labelled fallback input. It is not a replacement canonical chrono or a site archive. |
| Elevation / model features | Blog `cross_country_individual_publication._materialize_elevation_history` joins canonical base history to the existing `excel365/elevation.csv`. | Disposable `*_chrono_elevation.csv` derivatives. Strict model prefixes retain only Date < query cutoff. IDs, ratings, dates and row order remain unchanged for retained rows. Rebuild from the bound base, never infer freshness from a derivative's filename. |
| Model-specific runtime | Normal individual `prepare_runtime` / `prepare_elevation_histories`; Tour workflow -> Ski `cross_country_tour_inputs.py` -> existing R model. | Query field and model inputs with their own logical date/cutoff, source snapshot and hashes. Existing registry/alias resolution and unresolved-review semantics are reused. A current site display date is not a historical model cutoff. |
| Site projection | `cross-country-site-data-update.yml` explicitly passes base `excel365/{men,ladies}_chrono.csv` to `pipelines.cross_country_site_data`; separate ranking inputs are `ranks/ski/excel365/*_scrape_update.csv`, plus team histories/finalized standings. | `static/python/cross-country/excel365` JSON: current tables, season archives, athlete histories, rankings. These are projections for display, not model training authority; display-specific offseason presentation does not rewrite base ratings. Existing exact-source input receipts remain in force. |
| Research / historical runs | Explicit source snapshots, prefixes and frozen reports in research artifacts. | Immutable evidence for their declared vintage/cutoff. Refreshing normal inputs does not retroactively rebuild or relabel research. |

## Confirmed gap and narrow correction

At Ski `e9d363d4fb9483153cf6b48b554a6cd7d15741dc`, the normal workflow
publishes base chronos, while Tour and the supplemental fallback still read old
tracked enriched files. The enriched men's last change was March 23; the base
pair changed December 14. ROOT independently observed 2027 base rows, but its
first base projection stopped before EOF; this source map does not certify a
complete current MAX/date or perform another body scan.

Reuse the existing elevation transformation through one portable resolver. Its
source-resolution manifest binds both base roles, existing lookup, exact source
revision when available, derivative hashes and explicit exclusive cutoff. The
site export carries the same base snapshot identity while retaining its distinct
display as-of. Old enriched copies are overwritten only as disposable runtime
outputs; canonical history is never rewritten. No new identity matching, rating
calculation, acquisition or publishing is part of preparation.

Implementation owner A owns the Blog resolver, existing preparation integration,
site provenance and relevant normal/Tour workflow wiring. B6 owns private top50
ID transport and T3 mock/Tour integration; it consumes the reviewed helper rather
than duplicating it. Neither owner changes the other's frozen research outputs.

## Acceptance slice

Tiny fictional bases contain prior-season history plus a new-season row and
same/future-date sentinels; an old enriched copy deliberately omits that season.
Run the real resolver / individual preparation and real site exporter. Verify
new-season source linkage, exact retained ID/rating/date/row parity, strict
model cutoff, equal base snapshot identity in both manifests, persisted JSON
readback and byte-stable repeat. Invalid source pins or tampered derivatives
must fail rather than silently use old files. Provider, actual model fit and
hosted publication are outside this source-transformation acceptance slice.
