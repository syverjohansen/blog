# Bounded release recovery and product observations

The release supervisor keeps one durable issue-backed recovery record under its
existing global workflow concurrency lock. Old per-date bytes/counters are retained and augmented only by a migration pointer;
current-date counters migrate by maximum. Missing global state can be initialized
only from an existing unmigrated legacy record; its sealed pointer prevents
deleting the new record from silently resetting budgets. Without either proof
recovery stops for an explicitly reviewed migration, never a zero bootstrap. Global defect holds survive a date or
runner change. A larger queue, missing/corrupt record, duplicate marker or record
capacity limit never resets counters. Capacity exhaustion stops visibly instead
of evicting history. Issue state remains closed for the machine record; ordinary
incident reporting remains independent.

Unknown failures, code/test defects, runtime preflight failures, schema errors,
identity mismatches and invalid source stop automatic dispatch and remain visible.
A new unrelated main commit does not clear a hold. Only a trusted normal success
that actually executes every previously failed step can clear that observed
hold; a successful no-op cannot. Qualification also requires authenticated
terminal run/attempt ordering: a different run must have a larger run ID and
start after the held failure's terminal observation; a rerun must have a higher
attempt of the same run and a later terminal observation. Missing or legacy
ordering remains held. Job steps are read from the exact attempt endpoint.
Held workflows are queried without the daily creation-time filter, including
their exact retained run, so UTC rollover does not hide an unresolved failure.
Bounded lookup is retained; finding no qualifying success cannot clear a hold.
A small persisted successful-step/order watermark prevents an older cutoff
artifact from resurrecting a defect that a later exercised success resolved.
Independently ready fragments can still enter
the normal combined publisher during an unrelated maintenance failure.

Explicit authenticated transport failures use the configured finite retry
budget. Unauthenticated failure classifications stop. A missing receipt permits
one initial safe normal recovery; maintenance wrappers without accepted downstream
forecast opt-out remain blocked_unsafe_continuation. AL/BIO flags disable
predictions and season close; unsupported inputs are never invented.
An accepted or uncertain POST requires a later
matching normal run receipt before another transient retry. Cooldown expiration
is not evidence of failed delivery. Each counter/pending dispatch is persisted
before POST, accepted delivery afterward; uncertain POSTs are never blindly
repeated. Normal API GET retries are limited to HTTP429/502/503/504, not permission
or code errors. Existing forecast deadlines, active-writer suppression and
publisher guards remain in force.

Provider not-final facts are waiting states only when their full native
context/source evidence is authenticated and context_matched by the producer adapter.
Unavailable source without that conjunction is blocked, not a provider WAIT.
A schedule/history boundary conflict also stops admission. A title string
or a green aggregate job cannot create that authority. The original Dec27 Alpine
failure has no such typed hosted receipt: it conservatively remains blocked.
A owns the final provider-readiness report contract/normal adapter dependency.
This policy does not fabricate one from the separately retained Copper Mountain
Start List or accept a staged calendar insertion/shifted race ordinal.

The current ordinary collector authenticates default-branch/repository/workflow
origins, exact cutoff artifact name and artifact origin. Failed runtime/preflight
steps classify as runtime defects, failed test-suite steps as code defects, other
failures conservatively unknown. Named normal upstream structured transport or
provider receipts must be validated before supplying their explicit classes;
none are inferred from arbitrary stderr. Results-maintenance success denotes
normal job/cutoff-artifact observations, not rated-history or event completeness.
A bounded run lookup that cannot establish missing scope waits instead of
blindly dispatching.

Product outcomes distinguish `published`, `already_published`, `no_event`,
`waiting_for_results`, `pending`, `blocked` and `failed`. The observer reports
committed-path and deployed date/sport headings separately; generated/exported
and numeric live parity stay null without their actual output receipts. Existing
posts are already-published observations, not a new generation or publication.
No-event says nothing about maintenance health. A pending independent publisher
is not blocked just because results maintenance failed elsewhere.

NC site recovery depends on the accepted PR462 `run_predictions=false` input;
SJ has the same explicit opt-out. Site-only recovery never invents a flag on old
source or silently launches downstream predictions. Manual late-post recovery
still requires the exact approved source/date/native context/accepted inputs,
output paths/side effects, deduplication and resource binding. It is not an
automatic way around forecast deadlines.

Dec27 inventory: no daily events in the accepted calendars; the Dec21–27 recap
is due Dec28, and Final Climb target Jan10 is future. Missing accepted Alpine
Dec21M/Dec22L/Dec23M contexts remain individually tracked. The inspected Dec21
forecast failed acquisition before model execution (missing reviewed history
ID5669), so its authenticated artifact contains no reusable modeled outputs.
Any later generated forecast must explicitly be retrospective/late,
`as_issued=false`, and excluded from as-issued evaluation. No dispatch, provider
capture, result replay, model calculation or public update is performed by this
source change.

Recent trusted failures of the normal forecast workflow are also fed to the
recovery stop policy. This is a workflow-defect observation only: creation time
does not certify a logical event/date, a failed model, a generated product or a
publication. A missing fragment must not cause another automatic dispatch of the
same known failing workflow. Producer-specific finality and compatible saved
output recovery still require their own exact context/seal evidence.
For held forecast and secondary workflows, authenticated later normal successes
feed the same ordered qualification path even when no result-cutoff artifact is
expected. A green run that skips the failed steps remains insufficient; clearing
a runtime hold does not certify any event, forecast or published product.

The normal Alpine success-artifact root report is additionally checked by a
bounded reader (64MiB archive, 512KiB selected JSON; no history decompression).
Positive `provider_rating_pending`, a false `calendar_promotion_ready`, a positive
`source_pending_race_count` or `waiting_for_results` status restricts downstream
recovery to blocked/unverified source readiness even when the job is green. This
is an advisory stop, not adoption of A's working provider schema or a provider
WAIT certificate. Exact full-context WAIT projection remains a separate frozen
producer-adapter dependency. Missing/oversized selected evidence blocks without
decompression; digest/JSON/type/path/duplicate corruption remains fatal.
