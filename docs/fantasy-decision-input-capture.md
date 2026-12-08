# Optional FantasyXC evaluation-input capture

**Operational hold:** the Blog repository is public, and a required private
retention audience has not been established. Raw evaluation-capture upload is
disabled in both workflow upload paths. No independent input-retention or
historical-evaluation capability is operationally certified by this change.

This source unit does not run a model, optimizer, historical evaluation,
scorer, price/roster acquisition or notification. Existing R output,
prediction mathematics and production guards remain unchanged.

## Local seal and consistency

After existing optional price enrichment and before team optimization, the
helper seals the complete priced input, raw price response, forecast workbook,
per-event points audit, participation masks/gate, schedule/startlists,
bundle/handoff, source files and settings into `evaluation_capture/inputs/`.
The new local capture directory is created with mode 0700; this is local
filesystem protection, not a cloud artifact access policy. `capture.json`
binds the exact local subjects by logical name, size and SHA256, preserving
all original pool rows and order. It never trims a 378+ pool to a testing cap.

Source bytes must match the checked-out Git revision and recorded Blog/Ski
revision identities. Audit indices join through the bound schedule to native
event IDs/dates, runtime source modes, masks and canonical/FIS/sex identities.
All four existing R flags (`source_known`, `official`, `announced`,
`confirmed_entry`) must match the masks. Known pre/post-quota probabilities
must equal the known 0/1 outcome. Modelled rows require finite mu × q scores;
unmodelled rows require NULL mu and adjusted points zero exactly when q=0,
otherwise NULL. Valid unmodelled and known-IN/OUT rows remain representable.

The workflow source is stored under the nonhidden logical subject
`code/workflows/cross-country-weekend-shadow.yml`, with its original Git path
recorded separately. Every declared local subject must exist. This avoids an
unretained hidden `.github` subject without enabling hidden-file uploads.

`status=captured` means a **local** consistent seal. It does not mean inputs
were uploaded, privately retained, available before a deadline, or historically
eligible. Official deadline, rules version, exact game roster constraints,
terminal/tie settlement, independent retention and settled game truth remain
unknown/null. Internal 100000/16/8+8 constraints are labeled optimizer
assumptions, not independently verified game rules. The score remains the WC
finish-point surrogate, not certified exact FantasyXC payoff.

## Closed metadata-only upload default

The helper also emits `evaluation_capture_metadata.json`, a fixed whitelist
projection containing only schema/status/reason constants, the opaque local
manifest SHA256, false eligibility/retention flags and zero compute counts.
It contains no subjects, rows, identities, names, source paths, arbitrary
caller metadata or raw prices. `raw_capture_upload_enabled` and
`independent_input_retention_operational` are always false.

The new predecision artifact uploads **only that metadata file**. The existing
always-uploaded whole-run artifact explicitly excludes
`evaluation_capture/**`; the safe metadata file sits outside that subtree.
This exclusion also covers local manifests, incomplete copies, temporary files
and code snapshots. No repository-visibility switch can enable raw capture
upload. There is no encryption framework, new destination, provider secret,
or approval registry. A reviewed future retention change and verified private
audience would be required before uploading these raw capture inputs.

The pre-existing whole-run artifact already includes the normal `fantasy/`
raw price/priced-input/team files, prediction workbooks/audit, runtime and
roster evidence. Their existing paths and upload membership are unchanged.
This change prevents the **new** duplicate capture subtree and combined local
manifest from adding raw payload exposure; it does not establish the audience
or privacy of those earlier artifacts. That broader retention policy remains
an explicit operational prerequisite, not a resolved claim.

## Optional behavior and limits

A valid noncandidate price report produces `not_applicable` without fabricated
priced inputs. Missing/changed/invalid capture inputs produce a static failed
receipt and nonzero capture exit without raw exception/path/row text. Ordinary
caught errors remove incomplete staging; abrupt termination or failed cleanup
may leave partial local files, which remain excluded from uploads. Prior
attempt directories cannot be overwritten. Both supplemental capture and
metadata-upload steps use `continue-on-error`; otherwise valid ordinary picks
continue, while existing acquisition/model/input errors remain blocking.

Limits are explicit failures, not truncation: 4096 pool/raw-price rows, 24576
audit rows, six events, 16 MiB per subject and 64 MiB total bytes. The cooperative
30-second guard and one-minute host step timeout are not hard RSS limits or
workload certification. No real pipeline has executed this helper.

Run `python3 -m unittest tests.test_cross_country_fantasy_decision_capture -v`.
Controls cover full 378/512/4096 pools and 4097 overflow, source/event/identity
mismatches, all flags, known probabilities, unmodelled NULL/zero cases,
nonhidden local membership and both metadata-only upload boundaries. Local
archive-membership tests do not certify hosted action behavior or audience.

The frozen local historical inventory still establishes no eligible completed
cohort. Original 378-row and corrected 373-row Trondheim snapshots stay
distinct. This source unit cannot retroactively certify or score either one.
