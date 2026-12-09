# Provider-qualified prediction-only weekend input

This optional Python API consumes Ski199 provider JSON directly. It does not convert FLGR IDs into FIS source IDs, issue identity qualifications, acquire sources, execute the producer, write accepted histories, or activate a schedule. The existing workflow and CLI supply no provider inputs. Existing default behavior remains unchanged.

Dependency: merged Ski `e46ece23f839a3308c8894bd595496779d830cc7`, reviewed adapter SHA256 `317f4b0f9f4161b066199c7947105212cc8a8c6aab0e08429fe0d15a63d1c4d1`, policy SHA256 `b1e79f719b5c65fd3fb0926756c69bfae11a45efaccd35d55119df009a50a5d7`. The separate two-index discovery caller remains pinned to its original reviewed Ski198 closure; this API does not change that caller.

`validate_provider_ledger(capture=Path(...), observations=Path(...), qualification=Path(...), policy=Path(...), ledger=Path(...), report=Path(...), pins={...})` requires exact six SHA256 pins supplied by the invoking review authority. In particular the qualification SHA and its source witnesses require independent review. An issuer/status string or a hash inside an untrusted body cannot approve itself. No actual reviewed qualification is provided here.

The independent implementation uses only the standard library. It snapshots each input once; verifies raw page hashes, sizes, event joins and the consumed non-A FIS catalog; preserves provider-native identities; validates the explicit reviewed forecast crosswalk, roles and strict-prior immutable anchors; independently recomputes nine-stream K4 arithmetic, season regression and Offseason previous-state selection; and compares every returned row, comparison, omission and receipt effect/count. It never imports or executes the Ski ledger producer. Unknown source identities remain explicit omissions. Returned changed arithmetic cannot be admitted by repinning only the ledger/report.

`materialize_weekend_runtime(..., prediction_elo_root=existing_validated_baseline, provider_prediction_inputs={six_paths..., pins: six_pins})` performs validation before any runtime output is written. This optional Python seam requires the existing validated recorded-history/newcomer overlay. The source competitor ID, rather than the FIS code, name or canonical display ID, binds a forecast subject to its reviewed FIS forecast crosswalk. Provider provenance stays in `runtime_report.json.provider_prediction_overlay` while the existing R feature columns carry the prediction-only Elo.

The qualification snapshot must be dated on or before the forecast date, and each selected evidence race must be strictly earlier. Known first A-tier date is checked against the **forecast date**, even when an older ledger row was eligible at its evidence date. Accepted official ratings take precedence. On a known debut day, the pre-race prediction may use strictly prior B-tier proxy evidence. The recorded A-tier result separately starts at1300 in every stream under Ski197. After that day missing accepted history blocks this optional overlay rather than recycling a stale proxy. Targets without a reviewed crosswalk or a strictly prior row retain the existing baseline. Provider states remain separate; ambiguous same-day latest rows reject. A weekend spanning a rating-source transition may be rejected by the existing per-athlete consistency guard; this unit does not weaken that guard or change R mathematics.

This is day-cutoff source behavior, not a new proof of actual capture availability before a specific race start. Operational release still needs actual reviewed inputs and the calling pipeline's decision-time/source authentication. There is no real provider capture, ledger execution, scoring, SMTP, rating replay, history correction or scheduled activation in this change. The existing discovery and runtime artifact audience policies are unchanged. All committed evidence files are prominently fictional and have no operational authority.

Validation: ten new fictional methods plus thirteen existing weekend consumer methods. Includes the frozen producer fixture, actual existing materializer with FIS and FLGR crosswalks, an independent arithmetic oracle, Offseason/rollover, namespace/source/closed-field/comparison mutations, debut-day prediction proxy with recorded baseline unchanged, post-debut stale-proxy rejection, accepted-state preservation, default path and rejection before output creation.

## Explicit manual CLI handoff

The CLI now accepts `--provider-{capture,observations,qualification,policy,ledger,report}` and the matching six `--provider-<field>-sha256` arguments. All twelve values are required together, alongside `--prediction-elo-root`. It calls the same311 validator; no second numeric validator exists. CLI output always uses a whitelist of producer/source hashes, input pins, applied/excluded counts and false effect flags. The Python API retains its existing richer local receipt by default; callers may request `provider_metadata_only=True`.

The existing manual weekend workflow has three optional inputs: exact same-repository evidence run ID, exact artifact name, and an independently reviewed `provider-handoff.json` SHA256. With all absent, its existing path is unchanged. No-work and participation-only do not download provider evidence; participation-only rejects an explicit selection. The option does not acquire sources, issue qualification or execute the numeric producer. Two-index discovery does not produce the required qualified evidence.

A provided artifact must contain `provider-handoff.json` with exact keys:

```json
{
  "schema_version": "nordicnumbers.xc-provider-input-handoff/v1",
  "artifact": {"repository": "syverjohansen/blog", "run_id": "EXACT_NUMERIC_RUN", "name": "EXACT_ARTIFACT"},
  "files": {
    "capture": {"file": "capture/report.json", "sha256": "EXTERNALLY_REVIEWED_SHA256"},
    "observations": {"file": "capture/source-observations.csv", "sha256": "EXTERNALLY_REVIEWED_SHA256"},
    "qualification": {"file": "qualification.json", "sha256": "EXTERNALLY_REVIEWED_SHA256"},
    "policy": {"file": "policy.json", "sha256": "EXTERNALLY_REVIEWED_SHA256"},
    "ledger": {"file": "ledger/provider-prediction-ledger.json", "sha256": "EXTERNALLY_REVIEWED_SHA256"},
    "report": {"file": "ledger/report.json", "sha256": "EXTERNALLY_REVIEWED_SHA256"}
  }
}
```

These placeholders are not a usable or approved manifest. The outer SHA authenticates the previously reviewed six pins and exact artifact scope; the body's issuer/status cannot approve itself. Relative nonsymlink files only. Capture raw members must remain next to their capture report with the names/hashes validated by311. Handoff authentication produces only `six_inputs_hash_bound_not_ledger_validated`; the existing validator remains authoritative before any model call.

Downloaded bytes and path-bearing argument files stay at `$RUNNER_TEMP/xc-provider-evidence`, outside the existing always-upload runtime root. Only sanitized hash/status metadata enters that root. No new raw upload, artifact audience choice, real qualification, artifact selection or operational activation is supplied by this source change. Existing ordinary simulation artifacts are unchanged.

The optional route depends on Ski200's explicit `--recorded-baseline-only` helper source SHA256 `ec1a9a30db7fe2a8de457b229a181bed2c4c37926080510fc5e8061b587942ea`. That helper reuses accepted strictly-prior ratings or newcomer1300 with no legacy prediction ledger. The workflow rejects an older helper rather than fabricating an empty CSV. The default legacy ledger route remains unchanged. Review/merge Ski200 before opting into this workflow path; source availability does not authorize any real run.

## Explicit-null anchor inputs, v2

Qualification v1 retains the complete finite nine-current/nine-previous anchor requirement. V2 keeps the closed nine-key vectors but represents unavailable source cells with JSON null. Independent validation requires finite values for every event-applicable stream in the consumed side (PREVIOUS for Offseason, current for A-tier), and reconstructs only those anchor contributions. A missing active stream fails; unused streams are never filled, copied or defaulted. Target ledger states remain nine finite streams; inactive streams preserve their existing before-event values, including the unchanged seasonal-rollover convention. V2 qualification produces v2 ledger/report receipts. External identity/first-A/crosswalk/source/qualification pins and all publication/history prohibitions remain mandatory. No actual data or v2 qualification is issued by this source change.
