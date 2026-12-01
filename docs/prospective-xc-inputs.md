# Manual prospective XC input recorder

This separate local command retains **inputs only**. It has no R/model/optimizer,
workflow dispatch, production publisher, website import or real-experiment enable
path. Its public schema permits only `ready:false`,
`model_execution_enabled:false`, `independent_retention:null` and unapproved
registration/unknown history and rating chronology. Input retention alone cannot
resolve any of those gates.

## Actual candidate observations, December 1, 2026

Accepted schedule Ski `a42b30e8d8d07fcd71d97bf00fb11825999ade98` and the official
FIS competition pages were checked. This is bounded schedule coverage, not proof
that the retained schedule exhausts the official calendar.

| Race ID | Date | Official selected competition label | Page clock | Treatment |
| --- | --- | --- | --- | --- |
| 52093 | Dec 4, 2026 | Men's 10km Interval Start Classic | 12:15 | Separate near-term **observational** cohort; not the F experiment |
| 52099 | Dec 6, 2026 | Men's 20km Skiathlon Classic/Free | 10:30 | Excluded format |
| 52101 | Dec 13, 2026 | Men's 5km Heat Mass Start Free | 11:00 | Excluded heat/mass-start format |
| 52117 | Jan 3, 2027 | Men's 15km Pursuit Free | Not recorded | Excluded pursuit despite legacy F/MS0 routing |
| 52139 | Jan 29, 2027 | Men's 10km Interval Start Free | Not recorded | First clean F interval candidate in this retained schedule |

Page clocks have **unknown timezone** here. None is an observed actual start or a
frozen information cutoff. The official response pages for52093 and52139 exposed
no acquired roster download link at inspection. An empty results table does not
prove that an official roster is unavailable through every other FIS source.
Stage and target remain declared/missing, not verified. URLs:
`https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=52093` and
`https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=52139`.

The earlier classic interval and later F interval examples do not adopt a new
experiment scope. Earlier classic, mass-start, pursuit or women's comparisons
would each require an explicit separate scope and evidence review. No need to
wait until January to preserve useful observational source bytes.

## Manual commands

Install existing reviewed capture dependencies (also included for these tests in
`requirements-integration.txt`):

```bash
python3 -m pip install -r pipelines/requirements-model-capture.txt
python3 -m pipelines.prospective_xc_inputs \
  --request internal/prospective_inputs/dec4-classic-observation.json \
  --output /tmp/xc-dec4-input-observation-001
python3 -m pipelines.prospective_xc_inputs \
  --request internal/prospective_inputs/jan29-freestyle-candidate.json \
  --output /tmp/xc-jan29-input-observation-001
python3 -m unittest discover -s tests -p 'test_prospective_xc_inputs.py' -v
```

Run IDs/output directories must be new. Outputs are forbidden inside Git/website
trees, with a newly created0700 root and0600 encrypted envelope. Never upload or
publish these local directories via a production workflow. The committed
recipient PEM is public material, matched to its requested digest. No owner key
is read by this command. Tests use newly generated synthetic keys exclusively.
No actual roster, history dataset or private capture is embedded in source/tests.

Examples intentionally leave stage/target/cutoff/roster/mapping/inputs missing.
Set `roster_url` only to an actual discovered official source; do not guess a
startlist URL or substitute a Ruka/reference/result field. Source requests allow
only HTTPS FIS hosts, bounded responses and checked redirects; they record both
requested and final URL. A successful response is **acquisition**, not proof of
roster authority/event/coverage. No roster parser or authority certification is
implemented.

A future locally supplied identity map must be a nonempty JSON array of objects
with string `source_namespace`, `source_athlete_id`, `canonical_namespace`,
`canonical_athlete_id`. Leading zeros and namespaces are preserved; duplicate
source identities and malformed cells reject. `identity_mapping` is either null
or `{ "path": "...", "revision": "...", "sha256": "..." }`. Its raw bytes and
vintage are encrypted, never exported as public IDs. This does not certify its
coverage against the official roster.

`inputs` optionally contains up to12 distinct objects with `name`, `role`
(`code/history/schedule/identity`), `path`, `revision`, `sha256`. All requested
files are attempted even after a failure. Exact source bytes are hashed and
source references retained in encrypted context; histories are not duplicated.
Hashing a current file does not establish when its labels/ratings were available.
The recorder's own module/schema/shared-helper hashes are always retained.

## Retention and failure semantics

The existing `model_capture_crypto.recipient/seal` primitives provide the
reviewed authenticated encryption. No duplicate encryption, model finalizer or
fitted-route staging interface is introduced. The envelope's legacy
`private-model-capture/v1` header authenticates bytes; the enclosed content and
public summary explicitly identify `inputs_only`, not a fitted model.

Raw acquired event/roster bodies, mapping bytes and detailed context are bundled
and sealed **before** final public projection. Available raw bytes are encrypted
even when a source, date/format validation or input hash fails. A bad recipient
blocks acquisition. Encryption failure never falls back to plaintext. Unexpected
errors expose no raw exception text on stdout/public receipts. No plaintext raw
bundle is written to disk by the recorder.

The public summary bootstrap precedes source operations. The final separate
attempt ledger closes all five roles (event page, roster, identity map, file
hashes, encryption), including missing/failed/blocked attempts, before final
projection. Public projection failure therefore preserves the encrypted body and
closed ledger; the bootstrap summary may remain pending and must not be treated
as completion. The index hashes summary/ledger/encrypted artifact only, excluding
itself. This is a local integrity index, not independent retention. Public
summaries have a closed JSON schema, with no names, athlete IDs, raw features,
local paths or private error messages. Envelope and ledger/index are inputs-only
artifacts, never attached to a current model's accuracy record.

`observed_at` and `local_written_at` are producer-clock observations only.
`requested_information_cutoff` is an operator request with timezone, not an
independently frozen registration. Official page date/clock, timezone, scheduled
UTC start, actual start, source availability and independent retention remain
separate; no UTC or trusted-before-cutoff inference is made. There is no external
timestamp authority adapter yet. A future independently reviewed retention
receipt must bind event/stage/target, request/roster/input/envelope hashes and the
frozen cutoff. Until then every result stays unready, including a fully acquired
roster. No caller-supplied `approved` flag is accepted.

Causal Elo/K provenance, full-field dependence, as-of feature state, row-label
availability, automatic training-fold selection/fitting, calibration/final
isolation, status denominators and approved registration remain separate unsolved
requirements. Shared GAM fills or complete-history subsets do not waive them.
