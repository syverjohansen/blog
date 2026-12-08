# Internal Testing Zone results viewer

Testing Zone is an offline, read-only experiment workspace. Public `/models/` remains the separate reviewed Model Zone; this change adds no Hugo route, menu item, public static data or site workflow. It does not start fits, simulations, an optimizer, data acquisition, API calls, jobs or publication. No new approval registry is needed to view saved derived records.

The view depends on the shared `pipelines.testing_zone.validate_envelope` contract. This source unit is based on corrected PR300 head `eb3543eff7dc69949a5d0399fb38f003a97fdefe`, which requires its own root review and merge. The original PR3004f143 validator is not a sufficient privacy/evidence boundary. No source approval is inferred from this dependency pin. The renderer additionally projects an explicit scalar whitelist before embedding anything, rather than serializing raw envelopes. It omits all provenance paths, athlete IDs, selected team members, raw price/input rows, fitted objects and unknown nested fields. Source/input/attempt digests remain available in a disclosure; a digest does not certify authenticity or chronology.

## Generate a local report

From the repository root, supply one or more small saved v1 derived envelopes:

```sh
python3 -m pipelines.testing_zone_view \
  --run docs/examples/testing-zone/covered-nine.json \
  --run docs/examples/testing-zone/fantasy-synthetic.json \
  --output /tmp/testing-zone-local-report-UNIQUE
```

Open the generated `index.html` directly in a browser. No server is required. JavaScript and CSS are self-contained with content hashes in a restrictive CSP and network connections disabled. The only external link is the public Model Zone, followed only if the user clicks it. The generator writes a new local directory plus an exact consumed-input/HTML digest receipt; it will not overwrite an earlier report or write into Hugo/source surfaces. Inside a Git repository, only `research/` or `evaluation/` output is accepted. Do not commit generated reports into the website.

The examples contain the import-only covered-nine retrospective aggregate and a prominently labelled synthetic Fantasy functional fixture. Missing-capture, failed-input and planned-only states are constructed through the shared canonical helpers in viewer tests, never by relabelling completed results. Historical missing evidence is unavailable, not zero. The generator itself reads saved records only; it never calls fixture/evaluation helpers.

## What the view exposes

- Both tracks: race probabilities and FantasyXC.
- Track + cohort grouping and saved run inventory. This is explicit display grouping, not experiment registration or model adoption approval.
- Track/status/search controls, a selected-run baseline/candidate comparison and individually labelled paired bar charts. Each measure has its own zero-based scale; bars across measures are not comparable. Numeric values and definitions remain primary.
- Race Brier and saved fixed-bin ECE, with sport aggregates first and overlapping sport/sex groups separately selectable. Brier is squared probability error on the stated mask, not percent accuracy. Unknown targets, original forecast denominator, unforecast truth and available events remain visible. Retrospective covered-classified evidence is not full-field, held-out, causal, pre-start-certified or improvement evidence.
- Fantasy athlete point MAE/RMSE separately from constrained team decisions. Predicted objective is not observed team performance; realized team totals stay unavailable when selected outcomes are unknown. Team cost/size/known/unknown totals are aggregate scalars, without roster members or raw prices. No outcome-optimized oracle baseline is invented.
- Information cutoff and split/window labels; missing timing stays Not recorded. Every supplied attempt stays in the ledger, including a failed first attempt before a completed resumption. Failed/unavailable/not-run runs retain null metrics and their limits.

Nothing in a displayed score automatically selects or ships a model. Local structure validation is not independent verification of source evidence or permission to run/adopt a candidate. No private input is fetched by the viewer.

## Verification

```sh
python3 -B -m unittest tests.test_testing_zone_view
```

The tests use the actual shared envelope helpers and saved safe examples. They cover both tracks, all four run statuses, imported aggregate equality, unknown/coverage counts, metric separation, failed attempts, filtering/grouping/reset/focus, null versus zero, no network/HTML sinks, hostile text serialization and exact CSP hashes, consumed-byte receipts, output/publication-tree vetoes and immutable output. The actual UI module executes in a bounded Node DOM harness. CSS/static checks cover labelled native controls, focus/scroll regions and readable mobile type sizes. These tests do not claim fresh browser, visual/mobile-device or actual keyboard-event verification, and no server is started.
