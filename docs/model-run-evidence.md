# XC individual per-run evidence

The hosted individual XC workflow captures the actual selected model, event inputs,
athlete components, raw simulation counts and RNG receipts alongside its ordinary
forecast calculation. It does not change the scoring policy or random ordering.
The producer format is `nordicnumbers.model-run-evidence/v1`, version `1.1.1`.
It is separate from the Model Zone's receipt-bound trusted-run adapter.

Every record remains `unverified_producer_export`. Producer timestamps, source
hashes and Git dates do not prove independently retained pre-race availability.
Supplied rating/K chronology, source availability and actual start/cutoff receipts
remain unknown unless separately reviewed evidence establishes them. No accuracy,
calibration, latest-run or causal replay claim follows from this export.

## Invoked workflow and files

`.github/workflows/cross-country-individual-predictions.yml` first creates an
unknown-scope ledger and bootstrap identity using only the runner's stdlib, before
source resolution or checkout. It offers an unconditional bootstrap upload, then
fetches the pinned schedule, binds its eligible plan, indexes/uploads that plan,
and only then checks out the runtime. Source/schedule failures retain unknown
scope; a known plan retains all attempts. Final reconciliation/upload always run,
with an inline fallback independent of the missing blog checkout. The fallback
excludes its own index and transient files, then atomically replaces the index.
Local tests rehash every final index entry for source, schedule and first-checkout
failures. A dead runner or unavailable artifact service can still prevent retention;
earlier successfully uploaded pending evidence is the only justified fallback.

After production preparation/startlist acquisition, Python snapshots exact inputs,
code and invoked-workflow bytes. The observational R helper captures fitted terms,
mgcv basis coefficients/smooth metadata and capture-time serialized-model hashes;
athlete features, actual history/fill draws/weights, period/altitude components,
SD and clamp; and unrounded counts/N/probabilities plus RNG-state digests.
Missing data remains distinct from observed zero. Model RDS/raw/context/input paths
are private; the closed public projection contains no local/RDS download paths.

Finalization checks retained inputs, schedule-derived Distance/Technique/MS target,
variant, sex/fit identity, all plan/attempt source identities, distributions and
counts before writing a success envelope. It retains honest failure ledgers on
rejection. Public staging validates before mutating any existing catalog/download,
keeps every planned attempt visible and never attaches evaluation scores. Staging
is serialized by the existing XC workflow; other concurrent route writers would
require separate catalog locking/coordination.

The existing workflow stages the public-safe manifest/schema/index beneath
`static/data/models/run-evidence/` for its existing publication integration. Merely
merging this source change proves neither a successful hosted export nor live
publication. This change adds no production schedule/dispatch trigger.

## Bounded checks

Install Python dependencies with `pip install -r pipelines/requirements-model-evidence.txt`.
The constructed fixture requires R with dplyr, jsonlite and digest. Run:

```sh
python3 -m unittest discover -s tests -p 'test_model_run_evidence*.py' -v
```

The dedicated `XC model evidence tests` PR job requires R and rejects skipped
cases. The generic Python-only test job explicitly skips these R-dependent fixture
classes when Rscript is unavailable. The suite constructs a known-coefficient
object; it never fits a real model or calls the production script's top-level code.
It checks two sequential tiny events against the exact retained original function
bodies and requires identical distributions, results/probabilities and final RNG
state. It also covers full final-index hashes, failed attempts, model replacement,
private-path guards, semantic target/identity contradictions and non-mutating stage
rejection. No real forecast, optimizer or publication script is run by these tests.

## Remaining gates and route scope

This source PR requires independent integration review. An explicitly authorized
hosted proof must establish actual invoked source/run binding, successful JSON/RDS/
schema retention, payload/runtime, public catalog/download binding and publication/
rebase, plus bounded first-source, first-checkout and R failures. No hosted run or
production publication was performed for source integration.

Only the actual hosted XC individual route is instrumented. XC relay/team-sprint
classifiers, mixed/manual variants, Alpine, Biathlon, ski jumping, Nordic combined,
weekend/Tour/final-climb/championship paths remain outside this implementation.

Full-athlete Model Zone scenarios require a genuine current fitted model and
retained actual sparse-history GAM-fill samples with exact roster/event/run binding.
The eight complete-history athletes in the existing 84-row reference scenario do
not satisfy that goal. Identity issues and cutoff/rating certification are separate
gates; do not fabricate fills, reuse an old model as current, silently drop entrants
or invent scenario probabilities. Any genuine fit or hosted evidence run needs
separate authorization and publication-disabled execution planning.

## Runtime-shaped evidence serialization (1.1.1)

Candidate features are always an array; a singleton R prediction array becomes
one finite scalar without changing its value. CSV true/false spellings become
explicit booleans only in the public roster copy, whose digest binds that copy.
Unrecognized boolean tokens or multi-valued predictions reject. Schedule Country
and Race are permitted optional fields already captured by the R whitelist;
other fields remain closed. Fractional condition deltas and weighted sample
points/weights are numbers, with null retained for missing sample measurements;
indices, counts, target/identity/hash bindings and all numerical reconciliations
remain strict. Valid legacy1.1.0 receipts remain readable with their original
version and candidate-feature representation; they are not relabeled1.1.1.
Repeated failed retention reconciliation preserves earlier failure
reasons. Runtime inputs, fitted objects, score math and RNG ordering are unchanged.

A retained failed run may be replayed privately for diagnosis with explicit
relocation of retained hash reads. Such a reconstructed validation result is not
an original successful producer receipt and must not be staged/published as one.
