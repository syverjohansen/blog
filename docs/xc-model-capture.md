# Publication-disabled XC model capture

This workflow is a separate manual capture entry point. It is not a production
forecast publisher. Source review and user merge must precede the single authorized
real smoke. Do not dispatch the ordinary individual prediction workflow as a substitute.
No real fit or hosted run was performed while preparing this source PR.

## Safety and scope

`.github/workflows/xc-model-capture.yml` has only `contents: read`, uses no production
PAT, disables checkout credential persistence, and has no push, post builder, email,
deploy, downstream workflow dispatch or site import step. Its only uploads are a
small safe pending marker and `upload/`, which contains an encrypted raw envelope
and the existing schema-validated public projection. There are no schedule, PR or
push triggers for the actual capture workflow.

Workflow/code checkout uses `github.workflow_sha`, not a moving branch. The exact
reviewed ski pin is `5034096435eccc877fa557f403356a63a33584ab`; a different source pin
requires a new review. This source descends from the scenario's9dc47ef snapshot by
two Alpine code-only commits. All five required XC data blobs are identical; local
source receipts record exact Git blob IDs, SHA256s and observed retrieval context.
Source commit, content hash and as-of label are separate facts, not timing proof.

The capture event is scheduled Davos men FIS52101, December13,2026,5km freestyle
mass start. It uses all84 rows from the exact retained November29 reference
forecast blob5371929, SHA2568c60fd04bf2631b55f057c667ae1d167b5c14b2bb1b69f64f5ac8b1f425bade3.
The checked-out reviewed explorer supplies its explicit canonical bindings. No
name join is permitted. Stable FIS-code aliases must also match the accepted alias
CSV. Reference340 stays null/unsupported and is withheld from model inputs. All84
remain in the encrypted reference ledger; all83 resolved athletes, including sparse
histories/newcomers, must receive actual current distributions and counts. Reported
probabilities are conditional on those83, not the official Davos entry list.

Fresh elevation histories are materialized from both accepted primary chrono CSVs
and the elevation lookup by the actual production helper. The stale derived CSV is
never used. Actual result labels must be at or before the explicit November30 as-of
label and before the future event; supplied ratings/K availability remains unknown.
The R script runs with --vanilla to exclude user startup hooks and performs its existing preprocessing/feature selection/GAM/scoring.
`NORDIC_CAPTURE_ONLY=1` skips the unused-sex fit, local .env loading and optional
enhanced logging. Its default remains unchanged for ordinary production. A capture
requires exactly one individual event; the reviewed men Distance_F_Ms model is fit
once. Seed20261129 and the existing1000 simulations are enforced. Model count,
83-athlete coverage, raw N/seed/threshold counts/components and retained hashes are
validated before success. No formula/parameter/calibration policy is adopted.

The job shares the existing XC concurrency group, does not cancel running jobs,
and has a20minute total cap. The R child has a15minute wall/CPU limit and4GiB address
space cap, single-thread BLAS/OpenMP; parent preparation/encryption needs additional
memory. Its peak child RSS and duration are retained. These are code limits, not
measured hosted performance. All R stdout/stderr goes into the encrypted private
log. CLI errors expose only exception class, never raw data/error text.

## Private retention and failure paths

The committed `.github/model-capture-recipient.pem` is PUBLIC RSA material only.
The owner-only decryption key was generated outside the source checkout and never
enters Actions, repository, logs, public projection or artifact manifest. There is
no user password/PAT/private-key request. E must review the recipient fingerprint
before execution; missing/invalid recipient fails before inputs/fit and raw upload.

A fresh AES256-GCM key/nonce encrypts an in-memory tar.gz of the complete private
capture. RSA-OAEP/SHA256 wraps that key. Authenticated metadata binds run ID,
recipient digest and plaintext bundle digest. Only ciphertext is written to the
upload directory. Raw RDS, complete CSVs/snapshots, context/paths and calculation log
are inside that envelope. The approved public schema deliberately exposes only its
whitelisted model/feature/component/count evidence; it does not include private
RDS files, complete source CSVs, secret material or arbitrary logs.

The first checkout-independent shell step derives `CAPTURE_WORK` from the runner
`RUNNER_TEMP` environment variable and persists it through `GITHUB_ENV` for later
steps. `runner` context is unavailable in job-level `env`; using it there caused
the initial HTTP422 dispatch rejection before any job existed. The dedicated CI
uses pinned actionlint to validate actual workflow expression contexts, not only
YAML syntax, and executes the bootstrap/failure shell with no checkout.
Bootstrap markers are retained before source checkout. Always-retention encrypts
partial ledgers/inputs/models on an ordinary failure when the recipient/runtime is
available; otherwise only a safe failure marker is uploaded. It never falls back
to plaintext raw upload. Public-stage failure reconciles the private attempt as
failed and preserves the encrypted raw bundle before writing the safe public
failure summary; it still returns failure and never exposes a ready public run.
Reconciliation/receipt errors cannot prevent encryption of existing raw bytes.
Runner loss, job timeout or artifact-service failure can
prevent final encryption/upload; the earlier pending marker is the only justified
fallback. This run does not force runner loss or certify independently retained
pre-race availability.

Synthetic tests decrypt actual retention tar contents, reject authenticated-header/
ciphertext tampering and invalid/missing recipients, scan upload files for plaintext
markers, check the83/84 identity ledger and the actual R training-control loop with
stub fits. The full35 bounded tests retain the original24 numerical/RNG/integrity
cases. The dedicated PR job requires all cases with no skips; it never fits a model.

To decrypt a downloaded envelope locally (produces a0600 tar.gz; no automatic
extraction):

```sh
python3 -m pipelines.model_capture_crypto \
  --envelope private-capture.nncapture --private-key "$LOCAL_PRIVATE_KEY" \
  --output-tar-gz retained-private.tar.gz
```

Keep the decrypted output private. Validate its digest/contained receipts before
reading model/input evidence. Do not import encrypted private contents into Hugo.

After reviewed merge and dispatch, immediately record the hosted run ID and yield;
resume on job completion to verify/decrypt artifacts, actual one-fit scope,83/84
coverage, real sparse fills, counts/reconciliation/RNG lineage and run duration.
No current-model/full-coverage claim follows from this preparatory PR. Fixed-model
period/elevation UI controls still need an adapter using the retained exact fill
draws; no hypothetical probability changes may be fabricated.
