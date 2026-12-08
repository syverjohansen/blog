# Proposed qualified display selection (unissued; disabled)

No accepted site-activation schema exists in the retained producer/consumer lanes. The old `nordicnumbers.alpine-repair-candidate-index/v1` explicitly has production_selection:false; private-install receipts forbid activation/publication. They must not be relabelled. This document and `pipelines/alpine_qualified_selection.py` propose a NEW closed `nordicnumbers.alpine-qualified-display-selection/v1` for root review. No real receipt is generated or approved here.

## Independent admission and exact source

`APPROVED_SELECTION_SHA256` starts empty. A receipt is not trusted because it calls its issuer root, supplies an expected SHA, lives beside a bundle, or hashes correctly. Its whole SHA must first be independently admitted through a separately reviewed source change; no receipt, bundle, environment variable or caller parameter can populate that registry. Existing `alpine_qualified_display.REGISTERED_ENGINES` remains empty too. Tests admit only fictional bytes under scoped mocks.

The proposal is pinned to source-cleared Ski899410214446f38fb8649c20b808a4d9549d072b, corrected saved engine file c5592ce94a246af3879630ad88af27f2469add4cba69d62b66d3a3878ca8f79a and16-file aggregate1c5aecd984a8f5f12c3fe593d99ae8c5c9eb15830be95af61924330c3c53c1c5. It binds reviewed display consumer28c5b4f56afd0541f69d4c9a6a5a86673065bcd3/ec475179c08b26053f02a0e41bcc877f37245ebdd856e2ee4c256dd160974bcd. `proposed_boundary` checks engine file/runtime and consumer file pins before composing the engine's actual saved validator with this selection callback. It does not import caller-specified modules, register anything or issue approval. The actual imported source environment still needs independent runtime integration review; file checks are not an authentication system for arbitrary caller code.

The existing loader MUST first run corrected `validate_bundle(..., cohort_inputs=...)` against independently supplied external authority. Then this callback validates exact independently admitted selection bytes. It rechecks the manifest bytes and external authority digest and reconciles the complete native registry. This contract does not replace numerical/source/K/checkpoint/identity validation with display checks.

## Closed receipt fields

The exact key set is `FIELDS` in the module. It contains:

- schema_version, issuer=root, phase=qualified_display_selection;
- exact engine_revision/engine_runtime_sha256 and consumer_revision/consumer_file_sha256;
- bundle_manifest_sha256, cohort_season, cohort_authority_sha256, predecessor_bundle_sha256;
- plan_sha256, identity_map_sha256, checkpoint_sha256, K_receipt_sha256 and event_registry_sha256 matching the validated bundle;
- event_scope: the COMPLETE ordered native registry projection, preserving event_id, source namespace/event ID/stage/sex/date/season/local race/discipline/source SHA/parser SHA;
- projection_components: exactly race_archives, athlete_rating_history, athlete_official_results and athlete_current_state, together;
- independently reviewed arithmetic_review_sha256 and consumer_review_sha256 references;
- site_projection_authorized:true, with rating_replay_authorized/model_execution_authorized/data_install_authorized/publication_authorized ALL false.

The expected bundle SHA and whole-receipt independent admission provide exact version/scope binding. Review-hash syntax checks do not themselves establish review adequacy; root's independent receipt admission must verify the real arithmetic, consumer and scope evidence. No such actual admission exists yet.

This receipt authorizes only the pure qualified display projection. It is NOT a production install, replay, model or public Git publication release. Exact output file allowlists, current-source vintage, resource/operation release, rollback, ordinary/historical exporter integration and actual publication require a separate bounded root-reviewed operation. No publisher/writer/workflow is introduced here. The candidate bundle's own publication_ready/production_selection flags remain insufficient authority and are not changed.

## Compatibility and unresolved real cohort

This proposal accepts only `nordicnumbers.alpine-declared-cohort-bundle/v1` at the pinned corrected runtime. A notes that the pending real same-nine cohort uses supported retained legacy engine/prior variants; the generic declared profile does not yet accept its mixed-blank/archive-prior variant. Therefore this source proposal MUST NOT be used to force that cohort through the declared schema or to claim it is already site-ready. If the real reviewed candidate needs a different profile, root/A must separately review a precise consumer/selection adapter and source pins. Old273 approval, source clearance and private installation do not expand scope.

The paired synthetic engine proof separately established limited corrected saved-bundle/pure-projection compatibility with activationNone. The new tests use a fictional saved gate/receipt to check composition and rejection behavior, not actual issued authority, real data or numerical Elo. Actual production registration, actual complete cohort authority/candidate, source/consumer/arithmetic review and operation release remain absent. Existing public27-row ratings/links are unchanged; no interim null-rating61 overlay is allowed.
