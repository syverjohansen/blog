# November 30 production recovery evidence

Verified during the completed scheduled follow-up, before this documentation refresh. These are retained observations, not fresh checks of every later deployment.

- Athlete-data publication: `75f8bcc4b03b9559eae1a1c52a451c8a3cc54cd8`.
- Corrected recap publication: `99818a7be0`.
- Both Cloudflare deployments succeeded.
- [Public-file hashes](public-file-hashes.json): 185 changed public JSON files, all byte-identical to validated candidates.
- [Athlete candidate verification](athlete-candidate-verification.json): all five sports, 20,911 histories, 80,581 Summer rows and 388,435 available rating values; overlays were also checked.
- [Spot checks](spot-checks.json): Svahn's 2026 Summer Elo and both November 29 SJ podiums. Lisa Eder is the existing canonical identity for Lisa Fettner.
- [Recap artifact/input report](recap-publication-report.json): recomputed SJ products and byte-identical retained products for unchanged sports.
- Exact fetched public recap (large HTML capture intentionally not bundled; original SHA256 retained in checksums.json): all 24 tables / 1,331 rows matched their generated artifacts. Public URL: https://www.daehl-e.com/post/weekly-recap/20261130/ .
- [Checksums](checksums.json) record the original source-file hashes, including the omitted HTML. Portable output hashes and metadata-only path changes are recorded in the packaging manifest.

Source-repair evidence is also in merged ski #160: `docs/evidence/skijump-finals-20261130.json` and `docs/skijump-final-classification-repair.md`. Test/parser code remains in the repositories. Local research evidence must be committed before it is available in a remote-only checkout.

This proves corrected data/publication at the recorded checkpoint. It does not prove improved out-of-sample prediction accuracy.
