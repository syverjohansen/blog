# Weekly recap result and product coverage

Recap uses accepted results, not a startlist or forecast. Missing, partial or late lists do not mean no results, DNS, zero probability, no scheduled event, or permission to fabricate history. This contract adds reporting and a pure event-state projection; normal result/source/identity/model/publication validators still admit the inputs and authorize actual work.

## Current support and exact boundaries

| Product/source | Existing accepted path | Supported claim | Explicit gap |
|---|---|---|---|
| Weekly recap: Alpine, biathlon, XC, jumping | weekly_recap_publication.detect_recap_sports/prepare_recap_histories/model_sports | Aggregate sport/week accepted-cutoff coverage; six normal tables per modeled sport | A sport receipt or positive row count does not certify every event/phase or format. Event-format capabilities must come from the normal adapter, never a format label. |
| NC weekly recap | No entry in SUPPORTED_SPORTS; readiness excluded_sports | Unsupported, visible in normal source render | NC result/forecast success cannot claim an NC recap model. |
| Race Picks/FantasyXC | forecast_event_readiness; C's source-backed format/product matrix | Independent product readiness | Their rosters, prices, rules or output failures do not suppress otherwise accepted recap results. |
| Optional market | Existing qualified settled-field weekly-market renderer | Optional same-qualified-field comparison | Missing market evidence does not suppress core recap. No new prices or calls. |

Shared event identity matches the existing forecast planner: `sport:sex:race_date:final_native_id`, or `source-<source_native_id>` while physical final identity is unresolved; schedule and phase SHA256 are retained. The D `event_coverage` adapter does not infer format support or accept an unresolved physical final as complete results. It consumes already-admitted event-specific results with complete required participant/phase context, receipt and projection hashes, accepted Ski source, observation count and source-qualified accepted timestamp. A generic success flag, classified-only context or empty output fails closed. Per-event caller wiring from actual upstream receipts is still required; the normal weekly report explicitly remains aggregate, not newly per-event certified.

## Normal operation, deadlines and ownership

Initial recap target is the current UTC Monday at03:30, through Sunday. Explicit manual historical logical dates keep their own week; the existing recovery current-week guard is preserved. Normal workflow dependency callbacks and the existing four-hour scheduled readiness own late checks. Accepted results updater owners repair blocked results; this adapter never acquires, computes, dispatches or publishes.

A successful read of complete accepted calendars with no in-week scheduled event is `no_event`. Missing/corrupt calendar or missing result receipt is not no-event proof. Readiness `ready`/`generate` means permitted normal inputs, not produced numbers. A normal output seal reports `generated`; accepted Git post+table seal reports `published`; only separate authenticated deployment/live-body evidence can report `live_verified`. Normal readiness never makes a live claim.

Pending results wait. Genuine source/status corruption remains failed. Compatible sealed generation can resume publication; unsealed failed calculation stays blocked. Late accepted cutoff content changes can produce one versioned normal refresh, while duplicate receipts or list-only arrival cannot regenerate. Existing prepared/original input keys, output seals and trusted387 recovery remain authoritative. The event-level projection key excludes roster state, receipt reissuance, timestamps and unrelated whole-Ski commits, but binds native event/schedule/phase and actual accepted result projection. Its action labels are advice to the normal weekly gate, not execution grants.

Fixtures cover independent unsupported/ready products; lists present/partial/missing/late; missing versus complete versus blocked results; pending→ready→duplicate/failed-publication resume; late accepted result refresh; no-event versus generated/published/live states; qualified source/phase binding; normal NC disclosure; and actual early sparse-import closure. No production jobs or current post are changed by this source candidate. The closed24-table December14 delivery stays frozen; existing old model seals are not waived.
