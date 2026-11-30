# Daily release recovery

The daily release supervisor checks the complete hosted chain, rather than treating dispatch as completion. Scheduled runs apply recovery; manual runs default to read-only. The release date is UTC, with completed results through the preceding calendar day.

## Completion and recovery

For all five sports, the supervisor requires a successful results workflow carrying a dated cutoff artifact. Ski jumping and Nordic Combined also require a successful site-publication run started after results processing began. For races on the release date, all scheduled prediction fragments must exist, including both cross-country individual and team fragments when needed. The combined post must exist and its public HTML must contain the correct date and each expected sport heading. A day without scheduled races needs no combined post.

The workflow runs hourly at :45 and additionally at :15 from 01:00 through 10:00 UTC. Missing results restart the sport lifecycle with an explicit cutoff; XC recovery also forces site generation so a failed publisher is repaired after results were already committed; missing site data restart site publication; missing forecasts restart their producer with an explicit race date; missing aggregation restarts the combined publisher. Existing validation, identity, promotion, and publication checks remain in effect.

Each stage has at most three recovery dispatches per release, a 20-minute cooldown, and a 10-minute allowance for normal child dispatches. Active runs suppress duplicates. Runs older than two hours require attention; the supervisor does not cancel an active data writer. The publication deadline is 06:00 UTC. GitHub scheduling can be delayed, so escalation occurs on the next actual supervisor run.

## Durable state and notification

Before dispatching recovery, the supervisor saves its attempt count in a machine-maintained GitHub issue marked `daily-release-state:YYYY-MM-DD`. That issue stays closed; it is storage, not a review task. The global workflow concurrency group serializes writers. State survives runner restarts and cache eviction, without generating site-deployment commits. Do not delete or edit it during a release. Corrupt or duplicate state fails closed. A failed or uncertain dispatch consumes an attempt; POST requests are not retried within the API helper.

Retry exhaustion, stalled runs, or a missed deadline create/update one open incident per release date and email the configured existing notification address. Repeated identical problems do not resend the email. The incident includes known failed workflow steps and links; it closes when the release is verified complete. Supervisor failures retain a failed report and attempt an email separately. Existing per-sport results digests and athlete-review issues continue operating.

A scheduled job fails when attention is required. A successful supervisor execution can still be waiting or recovering; only its explicit `complete` release status means publication was verified. The job summary reports stage status; the `daily-release-RUN_ID` artifact retains the snapshot, actions, errors, and local state for 90 days. Manual historical checks are read-only. After fixing a persistent failure, rerun its failed workflow; the supervisor observes success without resetting the automatic retry budget.

## Nordic Combined catch-up

The results workflow now processes up to 64 supported events in one season chronologically. It validates the whole batch's event types first, then runs identity, replay, hash-checked promotion, and guarded apply separately for each event. Each event has its own evidence and receipt. Unresolved identities or unsupported events stop the batch. Source changes are published only after the complete batch and source tests pass; a partially applied local prefix is not pushed.

## Rollout and remaining limits

Merging the workflow enables scheduled recovery. No new credentials are needed: GitHub's workflow token handles dispatch/issues, and the existing optional notification email secret handles mail. Manual dispatch with `apply=false` exercises observation first. Earlier Biathlon results artifacts did not include their cutoff in the name; the first recovery may rerun that producer to establish a verifiable receipt.

This is the first operational recovery layer, not proof that every output is semantically correct. Prediction-file presence and public sport/date coverage do not establish full source-revision freshness or validate every public results row. Those contracts remain in the producer workflows and need a unified receipt in a subsequent change. GitHub/SMTP outages, unknown source-format changes, and genuinely ambiguous athlete IDs can still need a reviewed fix. The goal is automatic detection and recovery of known failures, with evidence already assembled for exceptions.

## Verification

The offline suite covers dispatch input contracts, missing/failed stages, active/stalled runs, deadlines, cooldowns and exhausted retries, durable state, issue/email deduplication, public headings, and multi-event batch boundaries. A local replay of actual November 27–28, 2026 Nordic Combined results produced all four accepted history files byte-identically to the accepted source checkout.
