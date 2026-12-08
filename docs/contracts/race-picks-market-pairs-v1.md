# Race Picks / market paired-input contract v1

Scope: XC and biathlon only. This is an offline derived-report boundary, not an odds collector, identity mapper, model runner or publication workflow. No actual season-to-date paired data is approved or included in this PR. Existing provider evidence establishes Winner only; historical winter-outcome market availability and all canonical crosswalks remain unresolved. Top3/Top10 are explicit unavailable targets.

The upstream owners prepare and review a private derived input under `nordicnumbers.race-picks-market-pairs/v1`. Do not put raw quotes, private transport receipts, API keys, tokens or bookmaker participant tables in Git or public output. This engine takes **derived probabilities**, never raw odds. `--private-input` is read once; only aggregate `report.json`, a `draft: true` Markdown article, and aggregate reliability SVGs are written to a new output directory. It never writes a content page automatically. No real-data score is a publishable finding until its paired input and approval receipt are reviewed.

## Shape

The executable fixture is `tests/test_race_picks_market_report.py::fixture`. Every object's fields are closed by the runtime validator; unexpected fields, including raw odds, fail.

Top level:

- `schema_id`: exact version above.
- `data_status`: `synthetic_fixture`, `unapproved`, or `approved_paired_data`.
- `season`: bounded string in exact `YYYY/YY` form (for example `2026/27`); `period:{start,end}` contains inclusive ISO dates.
- `approval_receipt_sha256`: null until a reviewed paired-data receipt exists. The engine checks the declared SHA format, **not receipt authenticity**. A user-supplied hash or enum is not evidence of approval. A future real adapter must bind exact reviewed input bytes to that receipt; this scaffold is not that importer.
- `book_policy:{method,bookmaker,receipt_sha256}`: predeclared_single_book or unknown; no athletewise best odds, post-outcome selection or unreviewed multi-book blend. A differing or unverified selected book is unavailable.
- `events`: full attempted inventory, not only successes. No event is dropped for its outcome.

Each event:

| Field | Contract |
| --- | --- |
| `event_key` | Namespaced official native event ID; never schedule ordinal or sport/date-only join. |
| `entity_kind` | athlete/team/unknown; only individual-athlete markets are supported. Original biathlon relay files are separate, not coerced into athlete rows. |
| `stage` | race_final/qualification/unknown; only the verified final is scoreable. Qualification attendance does not make a final winner. |
| `sport`, `sex`, `date`, `target` | `cross-country`/`biathlon`, M/L, ISO date, `win`/`top3`/`top10`. One event-target per input, so one cannot overweight a race. |
| `binding` | `{status,receipt_sha256}`; verified/unknown/conflict. Reviewed receipt must cover provider event, market, participants, canonical forecast IDs and official result IDs. No name-only or fuzzy pairing in this engine. |
| `timing` | `{start_at,start_verified,cutoff_at}`; timestamps have explicit timezones, unknown is null. Shared information cutoff must not follow verified start. |
| `model` | Fields below. |
| `market` | Fields below. |
| `outcome` | Fields below. |

Model fields: `event_key,status,availability,availability_authority,original_revision,generation_at,published_at,snapshot_sha256,probability_unit,field_count,rows`.

- `generation_at` is independently recorded or null, not inferred from Git; `original_revision` pins the exact archive commit. `availability_authority` is retained_snapshot/publication_proxy/reconstruction/unknown. Known generation must not follow publication or the information cutoff. Contradictory timestamps reject. Only a reviewed retained snapshot can enter the primary track; Git proxy remains development even when its commit precedes the listed start.
- Status is original_archive/reconstructed/missing; availability verified_pre_race/unknown/late.
- Actual archived `Win`, `Podium` (=Top3), `Top-10` use percentages. `archived_probability` divides those fields by100; rejects means/points and out-of-range values. Adapter preserves every original forecast row and sets `field_count` to that exact count. Never renormalize after joining results. The retained XC sprint Nov28/Dec5 headers expose Win/Podium/Final/Semifinal/Quarterfinal but no Top-10; progression probabilities do not supply a Top10 target. Missing target cells stay missing.
- Engine unit is `probability_0_1`. Each row is `{athlete_key,probability}` with an explicitly namespaced resolved comparison key; probability null remains missing.
- Git commit time is publication metadata, not generation or independent pre-race proof. The old06UTC archive-selection proxy is not certified actual start time. A later recovery or reconstruction is not silently relabeled an original pre-race forecast.

Market fields: `event_key,status,availability,availability_authority,quoted_at,captured_at,confirmation_at,source_cutoff_at,snapshot_sha256,provider_event_id,provider_market_id,bookmaker,normalization,settlement,field_complete,rows`.

- `availability_authority` is retained_snapshot/provider_historical_snapshot/unknown. Quote update time (`quoted_at`), actual retrieval (`captured_at`) and independent confirmation (`confirmation_at`, nullable) are distinct. A known quote update must not follow capture, for any authority. A direct retained snapshot must be captured by cutoff; a separately source-qualified historical snapshot may be retrieved later. These status fields do not authenticate themselves: the reviewed upstream receipt must establish the claimed vintage.
- Status available/missing/unknown; availability verified_pre_race/unknown/late. Provider IDs and chosen bookmaker are explicit; rows use the reviewed same participant keys as forecast/outcomes. The chosen-book receipt is fixed before observing outcomes.
- The adapter's source receipt must establish a complete **same-book, same-asof, mutually exclusive Winner field**, exact quote timestamps and selected source cutoff, settled outcome semantics and exact event/participant crosswalk. All quoted probabilities are derived from that single selection. The engine cannot prove source completeness from a Boolean.
- Only `proportional_implied_winner` is supported: p_i = (1/decimal_i) / sum_j(1/decimal_j), using the complete field before pairing. It is a proportional margin-removal assumption, not a uniquely identified fair probability. Engine checks finite0..1 and full Winner sum1. It never rescales the paired intersection.
- Unknown/unavailable method is `unavailable`; unknown completeness is null. Settlement is standard_no_dead_heat/unsupported/unknown. Unsupported ties/dead-heat or incomplete fields remain unavailable. No TopN winner normalization or sum-N projection is implemented.
- Top3/Top10 remain unavailable even if input rows exist, pending a separately reviewed exhaustive market/settlement contract. Generic historical-fixture docs do not establish historical winter-outright availability; empty settled-bookmaker responses are missing, not zeros.

Outcome fields: `event_key,status,source_sha256,settlement,rows`. Status complete/incomplete/unknown. Rows contain `{athlete_key,hit,status}`. Hit is integer0/1 or null; status finished/dnf/dns/dsq/unknown. Unknown status requires null. The upstream official-result adapter determines the outcome using source-qualified final status and settlement; the engine does not infer it from stored synthetic places, incomplete classified lists or name matches. Every complete official row is retained. Winner must be covered exactly once in the paired field for scoring. Model, market and complete official identity sets must match exactly, with known probabilities for every official entrant. Incomplete/mismatched fields are unavailable in both tracks; no partial-field analysis is silently scored.

## Tracks and scoring

Malformed/unattributed/duplicate/nonfinite inputs fail. Valid but unavailable markets, unresolved event/identity receipts, incomplete official outcomes or model/market fields, unsupported settlement and missing Winner coverage are counted with explicit reasons and have no score. Records with usable pairs but unknown/late timing, reconstruction or unapproved data appear only in the development track. No imputed zero, arbitrary match, price table or event/athlete ranking is exported.

The primary track requires approved paired data (or explicitly synthetic fixtures), verified original pre-race model availability and verified market availability at/before one cutoff at/before verified start. Input approval is an upstream review responsibility. Main and development summaries are separated by sport, sex and target; do not combine tasks into one headline.

Binary Brier = mean over races of mean over paired known athletes of `(p-y)^2`. Each race gets equal weight even when fields differ. Model and market use exactly the same athletes/outcomes. `model_minus_market_brier < 0` is a descriptive difference favoring the model, not a significance claim. Winner log-loss is not implemented in this first slice; it is a separately declared future metric, not a clipped or inferred score. No percentage-accuracy conversion, uncertainty interval or improvement claim is generated. Calibration bins are [0,.1), ... [.9,1]; each athlete weight is1/(paired field size), then divided by race count. Empty bins are null; sample entries/races and bin mass remain visible.

Coverage reports all attempted races, original forecast/market/official row counts, paired known rows, unknown/unpaired official entries and unavailable/development counts. These are scope diagnostics; scored cohorts require the explicit matching complete-field gate, which still depends on upstream reviewed official-universe/source completeness. Public output keeps selected-book counts and quote/cutoff ranges with unknown counts, native-binding policy, season/dates and input digest; it contains no participant probabilities or raw quote rows.

All rendered reports remain drafts. The source credit is a normal followed link:

[Market prices: Odds-API.io](https://odds-api.io/outrights/winter-sports)

Usage after an input review (output must not already exist):

```sh
python3 -m pipelines.race_picks_market_report --private-input /private/approved-derived-pairs.json --output-dir /tmp/market-report-review
```

No real input example, source fetch, workflow dispatch, model execution, notification, merge or automatic site publication is part of this scaffold.
