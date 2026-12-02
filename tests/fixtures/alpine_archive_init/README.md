# Fictional producer interoperability fixtures

All identities, raw reference catalogs, states and biography bodies here are
synthetic test inputs. They are not actual archive admissions or ratings.

`authority/` was retained from the actual Ski `archive_fixture`,
`validate_archive_authority`, and `archive_state` declarations for three fictional
R1/R2/R3 cases. `fixture.json` records the source-file hashes. It exercises source
Unicode/root-hash conventions and exact R2 three-of-seven / R3 zero-of-six metadata
rules. No model code was called. The consumer never invokes those initializer
functions at runtime; it validates the supplied snapshots.

`producer-v2/` is the unchanged complete fictional bundle from A's synthetic
producer writer; `producer-fixture.json` records its manifest/policy/reference
hashes and original artifact pointer. It retains six classified labels and one
terminal archive initialization. `producer-reference.csv` is its tiny reference.

Tests copy fixtures to temporary directories and patch the module's trust pins
only inside fictional unit cases. The production CLI has no such override and
must reject this policy. There are no real accepted catalog/training rows or
production state vectors in this directory.
