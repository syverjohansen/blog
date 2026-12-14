# Automated race delivery implementation

Status: implementation started 2026-12-14. Owner: project implementation thread.

## Outcome

For Alpine, cross-country, ski jumping, Nordic combined and biathlon, deliver
race picks before the first modeled phase, retain available pre-race market
quotes, deliver eligible Fantasy products, and publish the following weekly
recap without manual assembly. Missing official startlists must invoke a
documented, source-backed projected-field route when sufficient evidence exists.

This document is an acceptance contract and work queue, not a claim that these
paths already work. A merged component or green unit test does not close a phase.

## Constraints

- Reuse the existing sport models, identity resolvers, publication validators and
  supervisor. Model research and delivery changes remain separate.
- Preserve accepted IDs, rating histories, first-forecast timestamps, source
  receipts and failed attempts. Never replace a first forecast retrospectively.
- Keep the current biathlon pursuit model operating. Gap-aware pursuit research
  is separate; it is not a delivery gate.
- Resolve result gaps in chronological order. Never relax backdated-append or
  historical-rating checks merely to make a recap publish.
- Forecast probabilities from projected fields are explicitly conditional on
  that field. Participation estimates are separate; do not multiply rank
  probabilities by attendance estimates or renormalize a quoted market subset.
- No account submissions. Secrets remain private. Market and Fantasy failures
  cannot suppress an otherwise valid Race Picks product.
- Do not invent entrants, identities, odds, outcomes or event start times.

## Delivery contract

Each event records provider-native identity, sport, sex, event format, every
modeled phase, source-backed phase timing, earliest deadline, source revision,
field basis and freshness, identity coverage/omissions, accepted-history cutoff,
model/settings/seed, execution attempts, output hashes and publication readback.

Use the existing receipts as authority and add missing fields at their current
producer/consumer boundaries. Do not create a competing registry or model stack.

Each product has its own status: pending inputs, running, validated, published,
or failed with a named reason. Preserve a successful product when another fails.
Missing evidence must produce a visible deadline alert, not a silent success.

## Ordered workstreams

### 1. Results and recap recovery — in progress

Known blockers:

- XC: final-page routing is merged; the normal run then exposed individual
  candidates being staged before an earlier missing team event. Repair batch
  ordering using actual missing-event metadata, with no rating formula change.
- Ski jumping / Nordic combined: shared-registry checkout fix is merged; verify
  actual normal results runs and retained receipts.
- Biathlon: additive full rebuild changes earlier accepted current-season Elo.
  Reproduce and identify the exact policy mismatch. Do not increase tolerance or
  exempt unexplained historical changes.
- Alpine: finish the two-run participation/performance/rating migration against
  captured source fixtures and exact accepted-prefix controls. Existing explicit
  migration deferrals remain labelled incomplete-week coverage.
- Weekly recap: verify the latest completed attempts for Sunday's cutoff,
  authenticate inputs, calculate, render, publish and check the canonical page.

Acceptance: chronological mixed-format result updates succeed with unchanged
protected prefixes; new results have complete provenance; the current recap
publishes with truthful coverage and no hidden stale-history substitution.

### 2. Event inventory and routing — pending

Inventory every format in the accepted calendars and map it to its actual
production adapter and tests. Include individual, team, relay, mixed, stage,
tour, qualification/final and heat-based formats. Record existing approximations
explicitly. Implement missing adapters rather than marking an unsupported type
as completed coverage.

Generate phase/deadline plans from authenticated schedules and official program
evidence. Future weekends must not depend on manually authored Davos-specific
files. Unknown timing follows a documented conservative policy and explicit
status; it must never extend a real event deadline.

Acceptance: every scheduled format has a tested route, correct phase binding,
source identity and deadline, including future-date fixtures outside Davos.

### 3. Missing-startlist fallbacks — pending

Per sport and format, define official list > qualified current announcement >
historical participation projection. Preserve official exclusions, status/date
precedence, sex/discipline eligibility and identity guards. Reuse existing XC
participation and ski-jumping projected-pool seams where applicable.

Define team/relay lineup rules separately from individual entrant pools. Missing
legs or teams must not be fabricated. Preserve an immutable provisional version
when later official evidence permits a clearly timestamped revision.

Acceptance: supplied missing/empty/delayed-list cases produce a labelled
provisional forecast automatically when adequate evidence exists; no old venue,
wrong discipline, unknown identity or future-result leakage enters the field.

### 4. Scheduled delivery, recovery and live verification — pending

Wire acquisition > typed input validation > one model invocation > independent
product validation > publication > canonical readback through normal entrypoints.
Check required fragments and cells, not just workflow success. Keep once-only
attempt records, bounded source acquisition, durable numerical checkpoints and
explicit recovery rules. Avoid rerunning accepted forecasts.

Acceptance: empty sources, one failed sport, absent prices, unavailable odds,
failed deploys, stale artifacts, concurrent runs and repeated triggers neither
erase successful products nor report an incomplete page as complete.

### 5. Market retention and five-sport recaps — pending

Capture available market data before the modeled phase using the existing
private adapter, bind quotes to exact native entrants and forecast versions,
retain capture time/bookmaker/market coverage, and preserve existing odds tables.
Unquoted entrants remain unavailable, not zero probability.

Match official outcomes and add Nordic combined to weekly recap coverage. Keep
genuine pre-race forecasts separate from late reconstructions. Descriptive
matched-market comparisons and valid full-field scoring remain distinct.

Acceptance: a normal weekly recap automatically contains authenticated
forecast/market/result comparisons for available markets, with explicit missing
coverage. Market absence does not block other recap sections.

### 6. Production-path verification and closure — pending

Run component tests plus actual entrypoint tests using supplied source bodies,
not only mocked helper calls. Cover missing lists, mixed-format chronological
gaps, F/C string coercion, unresolved identities, partial fields, ties, deadline
boundaries, DST/time zones, optional product failures, retries and idempotence.

After source review and merge, verify one normal scheduled lifecycle using its
real artifacts and canonical published output. Record each sport/format/product
individually. Remaining unsupported or manual paths keep this plan open.

## Change and release sequence

Deliver small direct-main PRs with the observed failure, resulting behavior,
source/data invariants and relevant tests. Finish the concrete change before
asking for a merge. Do not stack unrelated registry or research work.

The first implementation batch repairs XC chronological result staging. Later
batches close the rating migrations, automatic event-plan/field contracts,
delivery wiring, market/recap integration and final scheduled verification.
