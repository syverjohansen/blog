# Private winter-market snapshots

This opt-in CLI captures Odds-API.io data for later model-versus-market research. It is not connected to a workflow, website, forecast, email or betting operation. It changes no model policy. Tests contain invented participants, bookmakers and prices only. A real connection has **not** been tested and no key has been retrieved.

## Connection and private persistence

Required secret: **`ODDS_API_KEY`**, supplied only in the process environment through the operator's secret mechanism. There is no key command-line argument, `.env` auto-loader or account-email setting. Never paste the key into shell history, an issue, PR, notebook, log or tracked config. The provider authenticates via the `apiKey` query parameter; the client builds that URL only in memory and suppresses URL-bearing transport errors. See [official authentication](https://docs.odds-api.io/authentication).

Default store: `~/Library/Application Support/daehl-e/odds-api-private`. An explicit `--store-root` can choose another private local directory. The root must be owned by the current user, mode0700, outside Git and site output directories, with no symlink traversal. Every ancestor must be owned by root or the current user. Group/world-writable ancestors are rejected unless sticky: a trusted-owner sticky directory protects its next owned child from unrelated writers (for example the usual `/private/tmp`). The private leaf still requires exact0700. Existing insecure paths are rejected, not silently chmodded. Creation/writes use checked no-follow directory descriptors; every write revalidates the entire path's inode/permission chain. Path replacement, relocation, a new Git marker or a symlink causes failure before further price persistence. This trusts root/current-user control of those ancestors; it is not protection against a malicious owner or privileged process moving already-written files.

Each unique capture directory is0700; files are0600, created exclusively without overwrites. This is permission-protected local storage, **not encryption at rest or independently timestamped retention**. Operator-approved encrypted backup/retention remains separate; no automatic deletion or public upload exists.

Each invocation creates `attempt.json` before IO, then one GET with a20-second socket timeout (not a total elapsed deadline). Success retains exact decoded response bytes in private `response.json`, their SHA256 and normalized metadata in `snapshot.json`, and an `outcome.json`. Schema errors preserve the response privately and record failure; HTTP errors do not retain their potentially credential-echoing bodies. JSON parsing rejects duplicate object keys at any nesting depth before persistence, including nonsecret duplicates, so discarded values cannot bypass credential checks. Before returning bytes to persistence, credential checks inspect both raw text and every decoded JSON string/key, repeatedly URL-decoding each string; excessive encoding depth fails closed. This covers composed JSON-unicode/percent echoes as well as literal/percent echoes. Gzip is supported, with16MiB compressed and decoded bounds. Redirects,401/403/429 and server failures stop without retries. Stdout contains capture ID/status/hash/readiness only, never prices or participant rows. See [best practices](https://docs.odds-api.io/guides/best-practices) for the provider's gzip behavior.

After any attempted write or request, a contract/transport/storage failure makes one best-effort static, sanitized failure-outcome write; no OS exception text or operator path is retained. It distinguishes complete/possibly-partial/no response or snapshot persistence and whether the attempt was durable. If disk failure or path relocation also prevents this receipt, the exception/CLI explicitly reports **undurable failure**, without claiming an outcome exists. A failed outcome write never repeats the provider request. Existing files are not overwritten; a partially-created outcome may therefore remain unparseable rather than being silently replaced.

The published paid-plan limit is5000requests/hour, but actual entitlement must be read from `x-ratelimit-*` headers. This CLI performs one request per invocation and does not mutate selected bookmakers. A403 can mean add-on/bookmaker access is missing despite the operator's reported winter access through2027-03-31. See [rate limits](https://docs.odds-api.io/authentication#rate-limiting).

## First connection test after independent source review

Run with the secret injected in the environment; do not put its value in these commands:

```sh
python3 -m pipelines.odds_api_private selected-bookmakers
python3 -m pipelines.odds_api_private list --sport cross-country
python3 -m pipelines.odds_api_private list --sport biathlon
```

These are three separate explicit reads, not an automatic loop. Inspect owner-only snapshots to verify actual entitlement, current race IDs, bookmaker counts and dates. They are not a promise of approximately20 accessible books. Next select **one** intended future race and exact entitled bookmaker names, then capture its prices:

```sh
python3 -m pipelines.odds_api_private odds --id PROVIDER_ID --bookmaker EXACT_SELECTED_NAME
python3 -m pipelines.odds_api_private results --id PROVIDER_ID
```

The latter is a later separate result read, not a poller. No actual connection is authorized merely by merging this library; the operator/root releases its use and handles the secret.

## Provider contract and joins

The [official OpenAPI](https://docs.odds-api.io/api-reference/openapi.json) defines GET `/v3/outrights`, `/v3/outrights/odds` and `/v3/outrights/results`. We restrict listing to `cross-country` or `biathlon`, `kind=race`; odds require one provider outright ID and at most30 exact bookmaker names. The normalized price slice keeps Winner, Top3 and Top10; omitted books/markets are explicit coverage gaps, never zeros. Other returned markets remain in private raw bytes and are tagged unsupported in the normalized view. Native `participantId` is shared across bookmakers and results. Internal athlete IDs and FIS IDs are separate namespaces.

Listing/odds carry sport/date/gender/discipline. **Results omit sport and date in the documented response schema**: these remain null and appear in `event_context_gaps`, rather than being invented. A supplied event-scoped binding can provide reviewed context, but is labeled supplied rather than independently approved. Price `updatedAt` is the market's last price change, not when we observed or retained it. Missing market prices need not mean no athlete or no race.

No name matching runs. Without `--bindings`, event and athlete canonical IDs remain null. An optional closed JSON binding contains:

```json
{
  "provider_outright_id": "FROM_CAPTURE",
  "canonical_event_id": "SOURCE_QUALIFIED_INTERNAL_EVENT",
  "sport": "cross-country",
  "kind": "race",
  "gender": "women",
  "discipline": "sprint",
  "date": "2026-12-12T10:00:00Z",
  "review_receipt_sha256": "64_HEX_DIGEST",
  "athletes": [
    {
      "provider_participant_id": "FROM_CAPTURE",
      "canonical_athlete_id": "EXACT_OPAQUE_STRING",
      "evidence_sha256": "64_HEX_DIGEST"
    }
  ]
}
```

Placeholders above are explanatory and intentionally fail validation. Real bindings require exact native IDs,64lowercase hex digests, unique provider/canonical IDs, and event metadata agreement. Supplying a digest is not an authority loader or review approval; review its actual evidence before later comparisons. Matching must also establish stage, technique/distance, individual/team route and official start identity where the API's coarse discipline is insufficient. Never select by athlete name, date alone or approximate venue text.

## Results and scoring limits

The [official outright guide](https://docs.odds-api.io/guides/outrights#results-and-ties) documents empty results/winners until settled; empty is not a losing observation. Preserve `finished`, `cut`, `withdrawn`, `disqualified` and `dnf`, nullable positions and ties. Winner lists can exceed the nominal place count when a boundary ties. Ordinary TopN uses bookmaker dead-heat terms, while “Incl. Ties” pays ties in full; they are distinct products. We preserve results but apply no bookmaker payout rules and infer no DNS from missing rows.

The same guide says settled/cancelled odds responses have no prices and current markets can disappear. Therefore capture **before** the chosen evaluation cutoff and retain separately from later results. No documented arbitrary-as-of winter-outright price-history endpoint was established in this review. General [historical fixture/closing-lines endpoints](https://docs.odds-api.io/guides/historical) must not be assumed to recover these outright boards or a model-time snapshot. User-supplied correspondence reports winter coverage beginning mid-November; earlier winter history is not promised by this adapter.

## Future comparison readiness

Snapshots always say `comparison_ready=false`. Before scoring, freeze the model's actual Winner/Top3/Top10 probabilities, event/field and version at a declared cutoff; a conditional100-point mean is **not** a win probability. Require both model availability and captured prices before cutoff/start, reject in-play or post-start captures, and retain provider update times independently. The client clock/HTTPDate are operational evidence, not independent historical availability certification.

For a complete mutually exclusive/exhaustive single-winner board from one bookmaker, a declared proportional margin-removal baseline would be `r_i=1/o_i`, `p_i=r_i/sum(r)`. A partial priced field or unmatched athlete must not be renormalized to appear complete. Top3/Top10 are overlapping outcomes: normalization to sum1 is wrong. Normalization to sumK is also not automatically a fair probability because boundary dead-heat prices represent reduced payouts; a separate reviewed convention and completeness/tie policy are needed. Exchange lay odds, commission, omissions, withdrawals, stale markets and the model's conditional roster require separate treatment. No de-vig algorithm or score is executed here.

Later evaluate matched event-conditional probabilities using Brier/log loss/calibration with paired event coverage and declared bookmaker aggregation; freeze that protocol before outcomes. Report unavailable races/books and settlement exclusions. Public output may contain derived analysis/charts/conclusions only, **not raw odds tables**, under the user-supplied provider correspondence. This library has no public exporter. Every eventual public comparison must use a normal followed attribution link:

[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)

Do not add `nofollow`, `sponsored` or `ugc`. This attribution and restricted raw-data treatment implement the user's stated terms, not an independently negotiated general license.

## Validation

```sh
uv run --with jsonschema==4.25.1 --with rfc3339-validator==0.1.4 \
  python -B -m unittest discover -s tests -p 'test_odds_api_private.py' -v
```

The existing `test-pipeline.yml` PR job installs `requirements-integration.txt` and discovers this test file. The API client remains standard-library-only. Tests use the already-declared jsonschema4.25.1 plus the narrowly-added test-only rfc3339-validator0.1.4 so `FormatChecker` actually checks date-time strings instead of silently ignoring the format. All four action snapshots are validated with Draft202012Validator; wrong timestamps/private flags are rejected. Selected-bookmakers fixtures use the official broad object shape, without claiming a live account shape/entitlement.

Fixtures cover all three markets, native joins/unmatched rows, results' missing context, ties/DNF, gzip bounds, missing books/markets, ancestor ownership/sticky permissions, FD-relative/path-stability attacks, immutable capture behavior, composed credential echoes, durable/undurable storage errors, redirects/errors without retry, and binding contradictions. They make no provider requests. The schema describes private snapshots, not public site content. No credentials or real raw price fixtures are part of this change.
