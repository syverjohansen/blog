# Weekly recap input preflight

Set the manual workflow input `preflight_only=true`, the current UTC Monday as `logical_date`, and an exact accepted `ski_ref`. Leave `reuse_run_id` empty. The default is false; scheduled and ordinary manual runs keep their full generation/recovery/render/publication path.

For a week with work, preflight executes the same production results verification, accepted-history preparation, elevation enrichment, standings refresh and complete input-compatibility recording. Ordinary Python/R setup and R runtime/package metadata are included; no recap fit or simulation runs. After those checks, `weekly_recap_inputs preflight` rechecks the actual prepared bytes, source/runtime bindings, original intended coverage, usable model subset and producer identity. It retains `preflight-report.json` in the existing weekly evidence artifact. Its content hash seals the diagnostic and its exact source/input hashes and weekly coverage; it also records configured runner/job/step budget fields without pretending to measure CPU use or runtime progress.

The report is diagnostic only. The original model-input receipt remains unsealed, its producer mode is `preflight`, and every model/recovery/render/publication effect is false. This is neither a successful publication nor a generated-model certificate. No normal generation/recovery entrypoint consumes the diagnostic as authority. A later full run must check its current inputs again; a preflight cannot certify later file changes. Recovery still requires the independently authenticated original generation bundle, matching actual material bindings and output seal.

If the production calendar detector finds no supported races in the prior week, preflight retains an explicit `no_supported_races` report with calendar/source hashes and empty scope. It does not claim that history/standings checks ran or that any publication succeeded.

A successful preflight is a successful diagnostic workflow and sends no failure alert. A real guard failure fails the workflow and uses the existing independent failure-alert job, labeled as a preflight failure. SMTP submission/durability safeguards remain unchanged. Source tests stub SMTP and never contact a provider.

Normal generation now logs per-sport UTC start/end and streams natural R output through `tee` while preserving both R and log-write failures. R arguments, model scripts, feature selection, GAM mathematics, 500 season simulations per gender and the existing 120-minute job budget are unchanged. No per-sport timeout or measured-progress guarantee is introduced.

This source change does not dispatch a live preflight or rerun a model, refresh real standings, modify accepted inputs, or republish the already restored recap.
