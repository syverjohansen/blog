# First bounded XC B-tier source discovery

This manual-only workflow calls the merged Ski198 capture helper, pinned to `8e6970f3bb1a8c2e6d02696088775715659b6305`. Its closure also binds the recorded A-tier debut helper/policy from merged197. The existing HTML parser dependency is pinned to the same `beautifulsoup4==4.14.2` version used by Blog integration requirements; Python is 3.12.

The fixed manifest is copied byte-for-byte from the reviewed first proposal (`90c357ba…`): season 2027, December 1–8, exactly two anonymous index requests (FIS CC category catalog and FLGR season listing), no race URLs. There is no schedule or workflow-call trigger. Merging this source does not run it or enable recurring acquisition.

The helper permits at most 2 MB per response / 4 MB total and socket timeout 30 seconds. The caller adds a 90-second GNU timeout with 5-second kill grace, a 512 MiB Linux virtual-address limit and a 5-minute job timeout. These are declared limits, not measured RSS/runtime evidence. No automatic retry occurs. A timeout/failure remains failed, with available evidence and an exit receipt retained.

Verification requires both HTTP200 index receipts, unchanged raw source hashes/byte totals and manifest/source bindings, a header-only observations file, zero result rows, no numeric ledger, no mapping/history/publication effects, and the exact closed output inventory. Complete output is capped at 8 MB. A successful discovery is candidate evidence only, not a prediction, full-season coverage or model success.

Artifacts are retained for 7 days on the **public Blog repository**. They contain the two anonymous public index HTML pages, derived category/meeting index metadata, headers/provenance and execution receipts. No private artifact audience is claimed. FLGR index labels may include public meeting/organizer text. There is no race result, athlete biography, history, member-data request, API credential or SMTP step in this first plan. Persistent raw source bytes are retained for review; nothing is committed to source or accepted history.

The current FIS K4 prediction ledger and overlay are not inputs or outputs of this caller. Provider-qualified observed rows must never be relabelled as FIS or sent directly into that ledger. A separate reviewed fixed-anchor adapter/crosswalk is needed for numeric pre-debut proxies; unknown/conflicting identities remain candidate-only. Recorded A-tier debut ratings remain 1300 in all streams, with no history correction from this workflow.

Before the first actual run, root must review the source and release the bounded capture. Compatibility observed there determines the next finite race-manifest unit; recurring refresh and forecast integration are later source changes. No live capture was executed while preparing this PR.

The fixed as-of date constrains this proposed first discovery plan; it does not backdate retrieval or certify a historical index vintage. The producer records actual retrieval timestamps. Index listings can contain future meetings; no listed race is fetched or adopted by this workflow.
