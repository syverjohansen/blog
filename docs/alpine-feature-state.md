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

## Distinct reviewed archive-reference initialization

The archive consumer follow-up supports only `reviewed_archive_reference_init`
with declared provenance `declared_reference_initialization_not_recovered_prior`.
It consumes supplied values; it never calls an initializer, allocates an identity,
uses reference Elo/experience as prior state, or fills a missing rating stream.
Normal observed checkpoints remain strict; the separately approved mixed-stream
representation and scoped-checkpoint policy require their own source follow-up.

The trusted root-policy byte digest is fixed in the source at `9253859d...`.
`archive_init_policy`, `archive_init_proposals`, `archive_init_decisions`,
`archive_init_evidence`, and `archive_init_metadata` must be actual bundle members.
The consumer hashes their bytes independently and follows root→proposal/E-decision
→evidence bindings, including each exact per-ID record. Issued root record hashes
use ASCII-escaped canonical JSON; state/raw-reference/descriptor hashes retain
UTF-8 canonical JSON. These are separate declared conventions, not interchangeable.

The descriptor's raw reference rows and R1/R2/R3 metadata subsets are independently
recomputed from exact accepted reference bytes, without copying the full catalogs.
FILE and immutable Git references use one bounded buffered stream: the SHA256 covers
the same bytes decoded by the CSV reader, including ignored rows and the full tail.
EOF and the external digest must pass before authority acceptance or preparation
outputs. Retained relevant rows are bounded by the reviewed earlier-row counts.
Authority JSON and metadata receipts likewise bind the snapshots actually parsed;
paths are not reopened to claim a digest for different bytes.
Provide explicit `NORDIC_ALPINE_ARCHIVE_MEN_REFERENCE` and
`NORDIC_ALPINE_ARCHIVE_LADIES_REFERENCE` file paths, or
`NORDIC_ALPINE_ARCHIVE_REFERENCES` naming a JSON sex→source mapping. A source may
be a file path or a closed Git descriptor with `git_repository`, immutable
`git_revision`, `source_path`, and `sha256`; only the two approved catalog paths
and source byte hashes are accepted. Missing/wrong sources reject before outputs.
The reference binding is retained in feature/recovery receipts. A reference date
is metadata availability evidence, never an invented prior rating event.

R1 preserves all reviewed earlier reference metadata; R2 preserves all seven
raw rows and the exact three official-DOB metadata rows; R3 preserves all six
conflicting rows with an empty matching subset. Official biography facts/body
hashes are loaded from the root-pinned, independently reviewed evidence file.
The consumer compares the descriptor to those facts and does **not** claim to
parse or re-certify raw biography HTML; that remains producer/evidence review.
DOB/nation/name qualifications remain explicit. No catalog metadata is rewritten.

Every archive checkpoint has null `last_event` and an exact bound first own event,
source identity/body, root/per-record receipts, provided eight numeric policy
values and integer scope experience0. This is not recovered Elo or career Exp.
A dated, missing, unlisted, contradictory or generic null checkpoint rejects.
The first transition must match that exact event; immutable authority metadata
must persist through later states. No date-based inference uses the undated
checkpoint: only a proper strictly-prior post-transition state becomes available.
Historical classified labels still use only their own bound event's pre-state.
The Nikolina branch remains separate; it cannot authorize archive initialization.

Tests include retained **fictional** outputs from actual Ski producer declarations
and its complete synthetic bundle writer. Fixtures patch trust anchors only in
unit-test memory; production CLI exposes no fixture-policy override and rejects
these fictional authority bytes. No real25 initialization,626-person replay,
checkpoint generation, model fit/predict/draw, recap cohort change or activation
is authorized by this follow-up. Existing hosted callers stay explicitly legacy.


## Scoped reviewed stream-cell checkpoints (implementation only)

The separate consumer supports `reviewed_stream_cells/v1`. Root policy
`17f22aabfe3f1c05a3432bfe3fbd21d822783450786fd46d71c943c75f59f06c`
permits only the exact 247 existing primary identities / 1,976 cells: 1,112
finite source cells and 864 explicitly declared, empty, never-observed-in-prefix
cells. Root scope
`1ce54c718899d875db67fb30b6d9557e36cd93d76f79746cef5d970c75ef1895`
binds the full repair field: all 626 eligible observations / 273 sex-scoped
canonical keys = 247 observed checkpoints + 25 separate archive initializers +
one separately admitted newcomer. These implementation policies do not release
checkpoint generation, replay, activation or publication.

`pipelines/alpine_stream_authority.py` independently loads root-pinned policy,
proposal and evidence bytes. The bundle's metadata is compared to a reconstructed
descriptor, not trusted because its hashes match another bundle member. External
M/L accepted histories are mandatory: pass `stream_histories=` to `read_bundle`
or `prepare`, or JSON in `NORDIC_ALPINE_STREAM_HISTORIES` for CLI/recap use.
Values are file paths or closed descriptors `{path,sha256,source_path}` or
`{git_repository,git_revision,source_path,sha256}`. The two history SHA256s are
fixed in the consumer; a Git revision must also equal the root-policy revision.
The two source paths are the primary `men_chrono.csv` / `ladies_chrono.csv` under
`elo/python/alpine/polars/excel365/`. There is no caller trust-anchor override.

Each history is opened once. CSV parsing and SHA256 use exactly the same consumed
bytes through EOF, including ignored/future rows. Only selected original raw
records and fixed per-identity/per-stream counters are retained in memory.
Latest-source uniqueness, row/line/raw-record hashes, experience, source column,
all earlier finite cells in either Elo/Pelo column, participation and last actual
stream-update records are rechecked. An empty source is admitted only for its
exact reviewed cell with neither earlier finite evidence nor participation;
malformed/nonfinite cells remain errors. No forward fill or invented update/date.
Compatibility CSVs must preserve every pre2027 record byte, including unrelated
historical IDs, before the appended classified suffix.

The consumer checks supplied numeric values against the approved once-only
transform; it does not initialize or overwrite them. The 233 previous-season
Offseason rows use their selected Pelo with `.85*value + .15*1300` once; 14 older
rows use selected Elo directly, with no missed-year loop. Declared BASE is
explicitly distinguished from observed finite values in immutable cell provenance.
Any extra discount, changed raw scalar/origin, fabricated stream update or retagged
checkpoint source rejects, even with self-consistent new bundle/row hashes.

Coverage is rederived from all validated eligible observations and must exactly
equal the root category union; DNS1 remains observation-only. Scoped keys cannot
be replaced by a classified/survivor intersection or extra historical IDs.
Checkpoints retain their category-specific authorities. Post-state transitions
preserve every immutable stream source/provenance field; only ratings, experience,
last event and actual active-stream update keys can change. Training still uses
classified performance / each event's own pre-state. Inference still uses strictly
prior states for the actual selected field. An uncovered field athlete fails the
existing actual R boundary with no fallback or cohort change.

Preparation and weekly recap/recovery receipts bind the stream authority,
external history sources, source/normalization cutoff semantics and exact scoped
coverage. The new Python helper is a required recovery code dependency. No new
model predictor is added. All R declarations, model settings, current hosted
`legacy-classified` mode, workflows and recap cohort remain unchanged (except the
separate no-fit test workflow). This dormant source support makes no repaired
forecast claim.

Validation uses the exact final Ski168 `216eaaede5222201dd7382b06575aa2fd6df97fa`
fictional producer fixture: two events, eight keys, 16 declared / 48 finite cells,
no archive/newcomer state. Actual R boundary tests use prepared fictional inputs
and no model calls. Separate archive and cold-start regressions remain; a full
real mixed bundle/273-state interoperability run has **not** occurred. Actual
247-record metadata-only proof blocks state and scope vector validation; it is
not execution authorization, rating authenticity, causal-prefix certification,
full historical-pool coverage or a model-accuracy measurement. Source merge and
real bundle preparation/activation require their separate reviews/releases.

## Independent fa19 selection semantics

Root17f scoped stream bundles now require the separately pinned `fa19f481...`
selection policy, six dependency members and saved proof. Ordinary unscoped
interfaces and current hosted `legacy-classified` configuration remain unchanged.
The guard is `pipelines/alpine_selection_authority.py`; it does not import the
producer selector or perform rating math. The existing single-pass externally
pinned history scan feeds bounded source signatures to this independent observer.
Both source EOF/digests must pass before proof completion; compatibility-prefix
byte equality subsequently binds those same source records to saved bundle CSVs.

The policy and dependencies must match exact external hashes and root17f evidence.
Every scoped earlier multiplicity must match the exact authorized two-row group:
physical lines, all supplied member metadata, full/raw row hashes, distinct Event
labels, identical non-Event fields, and a strictly later unique ultimate row.
Unknown/substantive earlier ties and every final multiplicity (even identical)
reject. All authorized groups must occur; no deduplication or label preference.
Participation references use maximum(Date, Season, Race, physical CSV start line),
exclude Offseason, preserve null and bind every root17f identity/cell reference.
The complete deterministic saved proof must equal the independently recomputed
proof. Root authority counts are155groups/247keys/1976references/15493rows;
the production89 FIRST/LAST diagnostic is checked when supplied by that policy.

Additional files remain manifest members rather than checkpoint fields. The
manifest snapshot is now hashed and parsed once for `prepare`, and recovery also
passes the external expected digest to `read_bundle`. Its optional inspection API
remains backward compatible. Selection proof bytes are hashed from the exact
snapshot parsed, using the member digest from that verified manifest. The receipt
retains both proof-file SHA256 and recomputed semantic SHA256, dependency hashes,
counts and `semantic_validation:true` only after completion. This evidence flows
through preparation/recap/recovery and the new helper is a required code binding.
No CLI trust override, numerical parameter, predictor, label, field cohort,
workflow publication mode or rating-state shape is added.

The retained171 fictional writer fixture (manifest7d9898b5) demonstrates one
Event-only earlier tie,8keys/64references/27scoped rows and6classified labels.
Tests cover rehashed proof/authority/line/raw/member corruption, unknown and
substantive ties, identical/conflicting final duplicates, group omissions,
encounter-order invariance, physical LAST, snapshot bindings, strict cutoffs and
actual R/recovery boundaries without fits/predictions/draws. Actual authority
JSON/dependencies can be loaded with observer/finish ERROR sentinels; that is not
actual247-prefix selection or real273-state interoperability. Root/E source review,
source integration, fresh plan/adapter/resource/release and post-candidate real
validation remain separate gates. Both failed releases remain consumed.

### Existing-primary reconciliation context (disabled hosted deployment)

The consumer supports the externally adopted implementation-only tuple
R `25d3e8b4…`, S `193a43ce…`, C `9c6da247…`, T `ffb7acad…` and metadata
`f2dc295e…`. This is a separate closed context from the historical token/cold
candidate. It does not rename that candidate, adopt its prior, or provide a
rebuild/selection/forecast release. The held `75217…` composite remains immutable.

`alpine_reconciliation_authority.py` independently verifies the seven exact
`identity_reconciliation_*` roles before stream/state/output validation. It
imports no producer identity, selector, replay, K or model helpers. The three
source-controlled resources in `pipelines/resources/alpine_reconciliation/`
are hash-pinned: witness index `66689…`, exact embedded semantic control
`d1c7…`, and the finite 41-role control inventory. All are included in hosted
runtime and recap recovery fingerprints. The semantic resource must match BOTH
R and the index. Reports alone cannot establish identity.

The explicitly operator-provided JSON environment maps are:

- `NORDIC_ALPINE_RECONCILIATION_WITNESSES`: exactly 24 role strings from the index.
- `NORDIC_ALPINE_RECONCILIATION_CONTROLS`: only the finite control roles not
  automatically supplied by the seven bundle members plus S/C/T. A complete map
  may repeat these roles only when the additional snapshot independently matches
  the same pinned bytes within the aggregate budget. Missing control roles fail; the embedded semantic control cannot be overridden.

Each locator is either `{"kind":"FILE","path":"/operator/absolute/file"}` or
`{"kind":"Git","repository":"/operator/repo","revision":"<full40hex>","path":"safe/blob/path"}`.
A content-addressed FILE may live at `sha256/<digest>`. No URL downloading or
provenance-path following occurs. Git reads require locally present commit/blob
objects; lazy fetch, all transport protocols, prompts and replacement objects
are disabled even for promisor repositories. Missing local objects fail before
payload reading or a fetch/helper invocation. The four existing package CSV references do
not by themselves supply all these witnesses; no acquisition/transport or hosted
activation is silently added. Missing external sources fail closed. Local
packager/installer validation inherits these maps and still needs all existing
selection, publication, permit and runtime gates.

Every consumed input is length/SHA checked through EOF and parsed from an owned
snapshot. Small evidence has exact decoded hashes/lengths and media types;
gzip requires one complete member and no trailing/concatenated data. Catalogs
are spooled with bounded memory, parsed without retaining whole histories, and
scanned for exact source-row hashes and event/place uniqueness. Raw biography,
three dated positive profile matches and the native final row are checked
independently; source spelling/DOB/venue conflicts remain unchanged. No rating
values are allocated by this identity verifier. Root numeric stream authority
remains separate.

S v2 preserves the original 247 records and evidence bytes plus the explicitly
approved hash-only eight-cell extension in metadata M. The stream engine derives
raw text and verifies the provided descriptor/state against source proofs; it
never hydrates a history label from latest state. Reconciliation and selector
are both mandatory under v2; old policies or stripped proof members cannot
activate its context. Archive25 and the historical closed token path remain
separate. The installer allows baseline30 + seven reviewed logical names,
not an arbitrary number of physical files. Recap input receipts retain the new
identity authority and code/resource hashes without changing recap cohorts.

Safety limits are exact per-role bytes plus 64 MiB stored/72 MiB decoded raw
witness totals, 32 MiB controls, 120-second cooperative deadline checks and
bounded cancellable Git reads. The existing guarded installer additionally
supplies a parent wall/RSS guard. These are safety bounds, not a real-data
runtime certification. Hosted configuration remains `legacy-classified`,
`terminal_state_coverage:false`; no actual revised bundle, package, install,
rebuild, field eligibility, pre-race availability, causal rating provenance or
forecast improvement is certified by merging this source.
