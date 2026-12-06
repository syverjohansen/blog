# Manual private window collector

`pipelines.odds_api_collector` coordinates the already-reviewed private adapter without modifying it. It does not schedule itself, upload artifacts, publish tables, grade bets, load a model or change forecasts. The API key is read only from `ODDS_API_KEY`, and only after explicit `--execute`. There is no key-file option or dotenv reader. No actual collector run has been performed as part of source preparation.

## Exact first profile and request budget

The checked-in `pipelines/resources/odds_api/next-week-20261207.json` selects the UTC interval `[2026-12-07T00:00:00Z, 2026-12-14T00:00:00Z)`. Maximum13charged request slots, including failures; maximum10race-price responses. Source validates a window of at most seven days, an integer3–13request budget and integer0–10race limit. The profile pins the unchanged adapter's exact SHA256.

Every manual run starts with these **fresh** captures, in this order:

1. Selected bookmakers. Require the actual account response's object/list/count agreement and one to30unique exact book names. No account selection changes.
2. Cross-country listing, `kind=race`, `status=pending,live`.
3. Biathlon listing, same filters.

Then select window events from those captured listings, not an old bookmakerCount receipt. Only future `pending` races with a positive current listing count are eligible; past/live/unpriced entries remain explicit holds. Choose deterministically by date/sport/provider ID; do not prioritize outcomes, athletes or prices. Before each price request, recheck the current clock and enforce the remaining budget. Capture all currently-selected books in one request per chosen race. A changed sport/date/kind/gender/discipline/status between listing and price response stops the run without retry. A positive listing bookmakerCount is not a guarantee that any selected book or intended market returns prices.

The profile therefore makes at most13requests (three discovery plus up to ten price requests), not13price requests. A failed preflight still conservatively charges a slot even if no HTTP call occurred. `race_responses_captured` and `priced_races_captured` are separate: an empty response is not a successfully priced race. Budget-uncollected races stay in the private outcome; no forecast intersection is constructed. Results remain a later, separately released adapter operation.

## Operator command, after source review and root release

With a securely injected environment key and an explicitly chosen private store:

```sh
python3 -B -m pipelines.odds_api_collector \
  --profile pipelines/resources/odds_api/next-week-20261207.json \
  --store-root "$ODDS_CAPTURE_ROOT" --execute
```

The root path variable above is not a credential. No key value belongs in this command. Without `--execute`, the collector exits before reading a secret or contacting the API. It rejects an already-closed window. Updating a later profile is an operator decision, not an automatic rolling schedule.

The store uses the adapter's trusted-owner, sticky-parent and FD-relative no-follow/path-stability controls. Each run has an exclusive private0700directory, a frozen plan/code/config hash before requests, per-step plans before IO, private capture child roots, per-step outcomes and a final outcome. Files are0600. Existing captures are neither overwritten nor deleted. Snapshot reads also use validated directory descriptors, owner/mode checks and snapshot/outcome hash agreement. A failure stops immediately; it writes one static sanitized private failure receipt where possible and distinguishes an undurable receipt failure. Earlier successful inputs and failed adapter attempts remain retained. The adapter's gzip bounds, key-echo protection,20second socket timeout (not total wall deadline), no redirects/retries and comparison-readiness=false behavior are unchanged.

Stdout contains only collector run ID/status/call counts/coverage counts. Prices, participant labels and raw response rows remain private. There is no raw GitHub artifact, website exporter or email path.

## Explicit identity plan; unknowns stay unknown

Omitting `--match-plan` leaves every canonical mapping unknown. There is no name matching or guessed FIS/IBU/internal-ID equivalence. An optional versioned plan contains `schema: daehl-e.odds-explicit-matches/v1` and an `events` array. Every entry requires:

- `binding`: the exact closed event-scoped binding from the [private adapter contract](odds-api-private-capture.md), with provider ID, exact event route/date metadata, opaque canonical IDs, review digest and per-athlete evidence digests.
- `source_event_identity`: `namespace` (`FIS:CC` or `IBU` consistent with sport), nonempty native `event_id`, `stage: final`, matching `canonical_event_id`, an HTTPS official-source `source_url`, and64hex `evidence_sha256`.

Missing source declarations, duplicate provider event bindings, qualification-stage substitutions, invalid digests, name-only entries and wrong source namespaces/hosts reject. Exact binding metadata must agree with the fresh listing before the price request, and the unchanged adapter rechecks against the price response. Unknown participants remain null even when another participant is explicitly mapped. Source hashes and a supplied plan are **declarations, not an independent authority loader**: verify the actual source/event/athlete evidence and review receipt before any comparison or persistent identity adoption. Private outputs label this distinction and always remain comparison-ready=false. The collector does not backfill canonical histories or allocate IDs.

## Actual readiness, and what must happen before scheduling

The December6manual connection succeeded with20selected account books and both sport listings. The two actual biathlon price reads returned Winner only: women1191had11books/48quoted native participants; men1192had7books/45participants. Top3 andTop10 were absent, all canonical mappings unknown, and full official fields unverified. These observations are not permanent coverage guarantees. This collector retains all supported markets if they actually appear, but performs **no comparisons**. Only Winner has actual current price evidence; do not enable a Top3/Top10 study until real snapshots contain it and the dead-heat probability/payout convention is reviewed.

Before a later comparison: establish official event/stage/technique and native-participant mappings; retain the model's actual event-conditional Winner/Top3/Top10 probabilities and source/version/time, not a conditional100-point mean; align both model and market availability to one pre-start cutoff; establish field/book coverage and a reviewed de-vig method; retain official results and settlement status separately. Missing participants/books/markets never become zero or a silently renormalized complete field. The required followed attribution for later derived public analysis remains [Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports); no public raw odds tables.

**Machine/secret/persistence decision before timing automation:** recommend an operator-owned persistent host/private volume first, using this same manual CLI and a root-managed noninteractive mechanism that injects `ODDS_API_KEY` into each process. The currently working `/private/var/tmp` store is not, by itself, a certified long-term archive or always-awake machine. Choose the persistent destination, encrypted backup/retention and power/network availability; do not move existing captures without authorization. If GitHub hosting is later chosen, ephemeral runner permissions are not persistent retention: a separately reviewed capture-and-public-key-encrypt path is required before any ciphertext-only artifact upload, with no raw failure fallback. No such workflow is included here. Cron/launchd/daemon/GitHub schedules and secret provisioning remain disabled/unimplemented pending that explicit choice and source review. Never place a key in tracked config or a scheduler command line.

## Tests

```sh
uv run --offline --no-project --with jsonschema==4.25.1 \
  --with rfc3339-validator==0.1.4 \
  python -B -m unittest discover -s tests -p 'test_odds_api*.py' -v
```

Fixtures forbid sockets and use invented books/participants. They verify fresh discovery ordering, full selected-book vectors, deterministic finite budgets, source/route contradictions, explicit-only mappings, empty responses/market gaps, immutable private plans/outcomes, failure stopping, adapter byte preservation and no secret read without explicit execution. The existing generic PR test discovery includes them; no production/model job is part of testing.

Catchable manual `KeyboardInterrupt`/`SystemExit` stops without retry and attempts sanitized terminal receipts with charged slots, completed step receipts and conservative active-child request/retention unknown. CLI preserves exit130 for Ctrl-C and numeric SystemExit codes; nonnumeric exit payloads become1 without logging their content. Receipt-write failure is reported as undurable. This does not cover SIGKILL, power loss or a second interruption during failure recording. Discovery IDs are checked across both complete lists before filtering; dates are ordered by parsed UTC instant.
