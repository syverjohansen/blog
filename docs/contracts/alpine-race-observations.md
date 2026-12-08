# Alpine race display observations

This optional display adapter implements the confirmed two-run page semantics. Public race pages omit DNS1 only. DNS2 stays visible. FINISHED rows retain official final place; DNF2/DNS2/DSQ2 have a separate Elo order after finishers using completed run1; DNQ follows using run1; DNF1/DSQ1 share the bottom Elo group. The exporter **does not calculate** that order: it preserves the reviewed producer's order/group. No ordinal becomes a finish place or placing points.

The current legacy route reads accepted chrono CSVs. Without a reviewed observation manifest, that route remains unchanged and the page explicitly discloses classified-only coverage. A private v4 installation or candidate directory does not authorize this adapter, change ratings or publish data.

## Producer / consumer boundary

Producer: Ski `alpine_two_run_migration.observation_export`, schema_version `nordicnumbers.alpine-race-observations-manifest/v1`. Consumer: Blog `pipelines.alpine_race_observations`, called optionally by `alpine_site_data`.

The closed manifest has `schema_version`, `inputs`, `events`. Source-only `inputs` is exactly `{bundle_manifest_sha256:null,activation_authority_sha256:null}`. Non-null authority hashes do not activate ratings and reject in this v1 consumer. Any future identity/rating enrichment needs a separately reviewed typed contract.

Each event entry has `event`, `observations:{file,bytes,sha256}`, `observation_count`, `public_count`, `status_counts`. Event metadata is the closed native registry object: event_id/source_namespace/source_event_id/stage/sex/date/season/race/discipline/city/country/source_url. Routes require exact native final ID and explicit local sex/season/race, never an inferred Race ordinal or name/date-only match. Existing archive date/venue/discipline must agree; unresolved historical aliases block that overlay.

Each file is `observations/<sex>-<season>-<race>.jsonl`, relative to the manifest with no traversal or escaping symlink. File size/digest, row source/event consistency, unique native profile IDs and all counts must match. The manifest digest is mandatory. Source/parser digests are in each row, not fabricated into producer event metadata; all rows must agree.

The closed **28-field** source row is:

- event_id, source_namespace, source_event_id, stage, sex, date, season, race, discipline;
- official_place, result_status, run1_status, run2_status, run1_time, run2_time, total_time, run1_time_source;
- fis_competitor_id, fis_code, name, nation, elo_eligible, placing_points_eligible, elo_order, elo_group;
- source_sha256, parser_sha256, canonical_athlete_id.

Canonical identity is null in this source-only v1. Extra Elo/Points/ratings/legacy-resolution fields reject even if null. Native profile/code strings remain original source digits. The consumer neither resolves identities nor joins legacy CSV ratings into source observations. Terminal official places are null. Only FINISHED has placing-points eligibility; DNS1 has no Elo eligibility/order/group. DNS1 remains in input provenance and counts but is absent from public race rows. No numeric points are exported or inferred.

Public rows retain legacy field names `place/skier/nation/id/previous_elo/new_elo/change` for compatibility, alongside explicit official_place/status/order/native/run/provenance fields. `place` is official_place only; no synthetic terminal places. `id` and all rating values are null; rating_status is `not_recorded`, rating_receipt_sha256 null. The browser displays native FIS profile/code and avoids invented internal links. A future separately validated rating receipt may enable rating values under a new contract; this source PR does not claim corrected Elo or adopt K, a prior, state or a private install.

## Current and historical routing

The daily workflow conditionally consumes only `elo/python/alpine/polars/race_observations/manifest.json` from its accepted Ski revision. It checks the manifest's Git blob before computing the consumed SHA256; an untracked candidate, tampered file or missing tracked manifest fails. Both absent means legacy classified coverage with explicit disclosure. The full Alpine source subtree is already in sparse checkout. No private candidate lookup, automatic canonical write or migration activation is added.

`alpine_site_data --race-observations-manifest PATH --race-observations-sha256 SHA` overlays selected-season race JSON/summary only, while leaving legacy current tables, athlete histories, rankings, model inputs and rating calculations unchanged.

For separately authorized historical republishing into an **isolated candidate directory**:

```sh
python3 -m pipelines.alpine_race_observations --manifest /reviewed/manifest.json --sha256 SHA --output-root /tmp/isolated-race-candidate --season 2026 --season 2027
```

This command writes only manifest-listed race pages and each selected sex/season summary. Existing summary metadata should be copied into that isolated candidate first so unrelated races stay represented. Race0, other race files, athlete/state artifacts and unselected seasons are preserved. It is a builder, not an atomic publication transaction or live deployment command; the ordinary reviewed publication gate must validate/commit a complete candidate. No migration, replay, state installation, bulk historical publication or jobs have run here. A owns historical/native inventory, source binding, rating migration and the ordinary producer bridge; root releases actual data batches and republication separately after validation.

## Verified bounded bug

The published L/2027/race5 JSON has27rows, places1..27 with tie5, no native/status/order fields, and matches main byte-for-byte. Its last data change was the Nov30 legacy site export. The source-qualified131584 final (Killington Nov29) has62 observations:27FINISHED,3DNF2,19DNQ,12DNF1,1DNS1. Correct public projection is61. The existing browser renders all supplied rows; the omission is the data/export contract, not pagination. These source facts do not authorize old unresolved identity mappings or private-v4 activation.
