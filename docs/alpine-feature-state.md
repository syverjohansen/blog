# Alpine feature state and classified performance

This adapter separates a no-label forecast row from classified training/history.
It performs no Elo update, identity allocation, model fit, prediction, simulation,
parameter selection or publication. Source integration alone does not produce
repaired forecasts or activate a rating bundle.

## Release sequencing and existing callers

The shared loader defaults to `state-v1` and requires both a manifest path and an
externally supplied exact manifest SHA256. Missing/mismatched state never falls
back. Existing hosted daily smoke/production-shadow and weekly recap workflows
explicitly select `legacy-classified`; the existing Alpine integration CLI also
names that compatibility default. Its receipt says `terminal_state_coverage=false`.
Both modes enforce classified labels and an exclusive date cutoff; legacy mode
does not promise corrected state or restore previously unsafe future rows.
This preserves the existing release boundary until a separately reviewed bundle
and consumer activation. Do not remove those workflow settings at source merge.

To request the new path in an isolated runtime after independent review:

```text
NORDIC_ALPINE_FEATURE_MODE=state-v1
NORDIC_ALPINE_BUNDLE=/absolute/selected-bundle/manifest.json
NORDIC_ALPINE_BUNDLE_SHA256=<independently selected exact file digest>
NORDIC_PYTHON=<existing Python executable>
```

There is no approved boolean or automatic bundle selection. Passing a digest
establishes content identity; it does not prove approval, authentic execution,
pre-race availability or causal historical rating generation. Those remain release
owner responsibilities. A producer's candidate manifest is not an activation
receipt. Current hosted workflows do not yet acquire a real bundle or enable this
mode. If activation uses a bundle within a sparse Ski checkout, its selected
versioned directory must also be included in that checkout and bound to the run;
there is no implicit download/current-pointer fallback in this PR.

## Verified input adapter

`pipelines/alpine_feature_state.py` consumes the agreed
`nordicnumbers.alpine-repair-bundle/v1` interface from the separate Ski builder.
It verifies every member's actual file bytes and row counts, shared authoritative
registry metadata (all nine event fields) for observations/transitions/classified
rows, applicable venue and legacy/CSV discipline metadata, canonical string IDs,
per-row hashes, checkpoint binding, complete eligible
transition coverage, predecessor/post-state chains, experience and classified joins.
Registry rows may have extra source provenance; state `last_event` agrees on the
nine event identity fields. JSONL and JSON registry containers are supported.

The source producer is independently responsible for ordered rating arithmetic,
identity/admission authority, unchanged historical-prefix bytes and K policy.
This consumer verifies the selected content and structural chain, without
recalculating Elo or claiming its own independent rating audit.

- `observations`: known explicit statuses; terminal official places null.
- `rating_transitions`: eligible only; DNS1 has no transition. Missing eligible
  member/state rejects the whole requested input, not a successful intersection.
- `checkpoint`, full `post_state` and `latest_rating_state`: all eight finite streams (no new rating floor); exact sex-scoped string IDs. No default1300 or inferred newcomer.
- Sole reviewed N1/P1 cold-checkpoint type: `last_event:null`, scoped effective
  event L131579/2026-11-14, token `fis-l-245736`, declared provenance, exact root
  policy receipt digest and provided eight1300/Exp0 values. The consumer validates
  the closed shape; it never creates values, admits an identity or reserves a
  namespace. The first transition must exactly match that effective event.
  A null-date checkpoint is unavailable for date-based inference; only a real
  subsequent post-transition state can become available. This is not recovered
  prior history, career experience or a general archive-only cold-start rule.
- `classified_performance`: original `legacy_row`, unchanged Place/Points, own
  event's pre/post state and observation/transition hashes.
- `men_classified_history` / `ladies_classified_history`: historical prefix plus
  classified compatibility suffix. Each repaired-season competitive row must
  match the classified event+ID set and transition pre/post rating cells. Terminal
  rows cannot be inserted as zero-point labels. A classified place outside the
  points table may legitimately have zero points.

Prepared outputs are written outside the immutable bundle to a new directory:
strict-cutoff classified CSVs, no-label inference state CSV and a receipt binding
bundle/adapter/history/output digests. Historical state is selected from checkpoint
and strictly prior transition post-states, **not** by hydrating old rows from the
latest-state convenience file. Latest-state must still agree exactly with the
complete final chain. No accepted data is overwritten.

Same-date results are excluded. This date-only contract deliberately cannot order
multiple same-day events or claim exact intraday availability. An athlete whose
checkpoint is later than a requested cutoff has no usable earlier state and
fails field coverage; the consumer does not invent one. A full-suffix K receipt
may contain retrospective information even when feature dates are strict; the
receipt explicitly retains `causal_prefix_certified=false`.

No-fit preparation command (requires an already reviewed synthetic/real bundle,
not authority to build one):

```sh
python3 pipelines/alpine_feature_state.py --bundle /path/manifest.json \
  --bundle-sha256 <external-sha256> --cutoff YYYY-MM-DD --output /new/private/workdir
```

## Training versus inference semantics

The production feature selection, coefficient fitting, points curve, lag formula,
fill rules, spread and simulation declarations are unchanged.

Training retains each classified row's own pre-event rating cells. Existing
production functions normalize them over that classified event's field. Daily
inference copies the existing latest-classified feature row and preserves its
lag value, but removes outcome columns and replaces its rating predictors with
latest strictly prior persisted **post-event state**. Upcoming Pelo means this
pre-target rating state, including the effects of intervening DNF/DNQ/DSQ
participation. It is never copied backward into training.

Inference normalization divides each stream by its maximum over the **actual
selected inference field**, before any no-history feature-row omissions. This is
explicitly different from the historical classified-event normalization field;
it is a deliberate feature-input migration, not an assertion that training and
inference participation fields are identical. State-only nonparticipants do not
enter the denominator. The full selected field requires state even when some
entrants retain the existing no-classified-history GAM median fallback. Those
entrants are counted in the receipt; the adapter does not invent lag history.

The daily preflight and actual inference use one shared probability-column field
selector (`Race<i>_Prob` / `Race_Prob<i>` aliases) before fitting. Empty, duplicate,
missing-state or ambiguous fields reject. Target FIS event keys are recorded and
cannot be reused as a purported new event if already in the classified bundle.
IDs are read as strings, preserving namespaced/leading-zero semantics; type support
is not approval to allocate a canonical namespace.

Recap keeps its existing Summer-row/name-grouped inference cohort and weighted
history policy. The adapter validates that exact cohort before fitting, overlays
its no-label rating features after existing weighted-history preparation, and
does not silently add terminal-only athletes. An empty Summer cohort rejects in
state mode. This PR does not repair or certify that legacy cohort policy: if the
current accepted season lacks such rows, a separately reviewed recap-cohort
migration is required before activating state mode for recaps. Historical training
and all points/history inputs remain classified-only.

## Receipts and compatibility

`alpine-feature-state-receipt.json` records mode, exclusive cutoff, source/helper
hashes, training history hashes, bundle provenance and per-field normalization
hash, target identity/date, latest state date, field size, feature-row size and
no-classified-feature-row count. Field hashing covers canonical IDs, state dates,
event keys and eight ratings, sorted by ID, without putting raw state into the
summary receipt. The daily pipeline embeds this receipt in the retained run
manifest. Weekly generation/recovery binds helper source, mode, bundle manifest
and every actual bundle file, so a legacy recovery cannot silently inherit a
new state-mode input identity.

The snapshot of old chrono inputs remains separately named in a daily run; in
state mode the explicit feature receipt binds the actual replacement classified
inputs used by R. It must not be described as a production replay from the old
snapshot. Reusing an old RDS with changed inputs is outside this adapter.

No website fields/routes, active pointers, accepted data, identities, K formula or
model parameters are changed. Existing source revisions need a separate
compatibility review before porting this interface to a later builder schema.

## Bounded verification

Run `python3 -m unittest tests.test_alpine_feature_state -v`. The actual R-boundary
case requires R plus `jsonlite`, `dplyr`, `purrr`; it extracts actual daily/recap
function declarations without evaluating model top-level code. Recap fitting is
replaced by an immediate `FIT_SENTINEL` stop to prove rejection order, never a
model. No `gam`, `predict`, `rnorm` or ranking simulation is executed.

Tests use synthetic states and label rows only: terminal state changes inference
but not labels/lag counts; DNS1 stays unchanged; ties, strings, complete selected
field, nonparticipant denominator exclusion, unknown statuses, same-date/future
state, wrong-event training ratings, out-of-order chains, missing priors,
manifest/member tampering, stale bundle digest, namespace/stage/registry joins,
path escape, overwrite refusal and legacy mode are covered. Dedicated CI requires
zero skips; general Python-only CI may skip the R boundary when its dependencies
are absent. No real nine-event replay, fit or forecast is authorized by these tests.
