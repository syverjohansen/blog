# Optional FantasyXC evaluation-input capture

This adds evidence retention to the existing weekend pipeline. It does not
run a model, optimizer, historical evaluation, scorer, price/roster acquisition,
or notification. Existing R output and prediction mathematics are unchanged.

The workflow calls `pipelines.cross_country_fantasy_decision_capture` after
optional price enrichment and before optional team optimization. The helper
seals the existing full priced input, raw price capture, forecast workbook,
`weekend_points_audit.csv`, pre-model participation masks, runtime schedule and
startlists, bundle/handoff, the existing validated pre-fantasy participation-gate receipt,
source files and settings. It copies the exact
validated bytes into a new private `evaluation_capture/inputs/` directory;
`capture.json` binds every subject by logical filename, size and SHA256. Full
priced input order is retained. It never narrows a 378+ pool to the Testing
Zone synthetic limit or the older evaluator's 128-athlete limit.

Source bytes must equal the actual checked-out Git revision and the recorded
Blog/Ski execution revisions. Audit race indices join through the bound
schedule order to native event IDs and dates, runtime source modes, exact
participation masks and canonical/FIS/sex identities. Known participation
flags and conditional mean × probability must agree with retained audit
values. Source, event, identity, duplicate or changed-input mismatches fail
capture. This supplements the existing production validators; it does not
replace or relax them, certify rating chronology, or invent missing features.

The private predecision artifact is uploaded before optimization, with run and
attempt in its name. The existing always-uploaded complete run artifact also
retains capture status. A later consumer must authenticate platform artifact
identity, timestamp and digest externally before asserting predeadline
availability. A producer timestamp or successful upload step alone is not
that independent certification.

`status=captured` means the supplied inputs were sealed consistently, not that
they are historically eligible. Official game deadline, rules version, exact
game roster constraints, tie/terminal settlement, independent retention and
settled game truth are explicitly `unknown` with null values/hashes.
`historical_evaluation_eligible` remains false. The 100,000/16/8+8 values are
labeled **current internal optimizer constraints**, not independently verified
game rules. The score is the existing participation-adjusted WC finish-point
surrogate; it is not certified as an exact game-payoff expectation.

A valid noncandidate price report follows the existing optional path and
produces `not_applicable`; no absent priced file is fabricated. Missing,
changed or invalid capture inputs produce an explicit static `failed` receipt
and nonzero capture exit, without paths, rows or exception/traceback text in
the failure report or CLI. Incomplete staged inputs are removed. Existing
attempt directories cannot be overwritten. Both the capture and predecision
upload steps use `continue-on-error`, so supplemental evidence failure does
not block otherwise valid ordinary picks. Existing acquisition/model/input
failures retain their blocking conditions. No-price and no-work behavior of
the optimizer and publication steps is unchanged.

Bounds: 4,096 priced/captured-price rows; 24,576 audit event rows; six events;
16 MiB per subject; 64 MiB total source/input bytes. Exceeding a cap fails
explicitly, never truncates. A cooperative 30-second wall guard and one-minute
Actions step timeout bound capture. These are not a measured process RSS
limit or a production workload benchmark. Tests use complete fictional pools
of 378, 512, 4,096 and overflowing 4,097; no real pipeline has run this helper.

Run the focused synthetic controls with:

```sh
python3 -m unittest tests.test_cross_country_fantasy_decision_capture -v
```

The historical availability inventory remains separate and private at
`research/fantasyxc-historical-availability-20261208`. It found no eligible
completed historical baseline; original 378-row and corrected 373-row
Trondheim snapshots must remain distinct. This source unit cannot
retroactively certify either snapshot or score missing settled outcomes.
