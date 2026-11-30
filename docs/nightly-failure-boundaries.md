# Nightly cutoff and repeated prediction publication

On November 29, 2026 the nightly coordinator started at approximately 07:31 UTC rather than near its 00:15 UTC schedule. Its former New York calendar-date default requested results through November 29, including races whose classifications were not yet available. Cross-country failed on an official-results guard, and Nordic Combined reported `no_results`. The coordinator now always defaults to the preceding UTC calendar day and forwards that explicit cutoff to every sport. Manual `as_of` remains available for a deliberate same-day results refresh.

Ski-jumping and Nordic Combined prediction pollers later completed modeling but failed at publication because a validated forecast already existed for the date and the newly computed probabilities differed. Automatic publication now requests `--retain-existing`: after validating the candidate's complete evidence, the publisher verifies the complete existing file set, schemas, probability semantics, sheet references, and dated fragment. It retains those published bytes, records both candidate and retained artifact hashes, and reports `retained`. It does not rewrite historical picks. Partial, corrupt, mismatched, or tampered evidence still fails. The strict publication API default still rejects conflicting content.

This policy preserves the first complete validated forecast for an event date. Intentional forecast revisions need a separate explicit revision process; repeated automatic polling does not revise picks after a race. Candidate model evidence is retained by the workflow even when an earlier publication is kept.

The Alpine run also found five unmatched identities. Two athletes have different FIS name forms from their accepted names; three exist in the wider historical scrape but have no accepted World Cup Elo rows. Ski PR #157 fixes that identity/reference boundary; this change passes its new explicit reference inputs. Merge the ski PR first.

Evidence:
- [Alpine results](https://github.com/syverjohansen/blog/actions/runs/46238382812)
- [Cross-country results](https://github.com/syverjohansen/blog/actions/runs/46238382433)
- [Nordic Combined results](https://github.com/syverjohansen/blog/actions/runs/46238527093)
- [Ski-jumping repeat publication](https://github.com/syverjohansen/blog/actions/runs/46321892941)
- [Nordic Combined repeat publication](https://github.com/syverjohansen/blog/actions/runs/46321603617)

Validation used both real late failed forecast artifacts: two ski-jumping JSON files and one NC JSON file were validated and retained with their dated fragments byte-for-byte unchanged. The blog offline suite passes 479 tests.

A subsequent XC recovery completed and committed accepted results, then exposed a site-generation failure: athlete 3483279 carried FIS nation `AIN`, which the shared metadata builder did not recognize. The builder now preserves `Individual Neutral Athletes`/`ain` and uses an explicit neutral flag asset; unsupported nation values still fail. This is a publication metadata fix, not a nationality reassignment.
