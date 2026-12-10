# XC qualification results and profiles without rated history

The 2025 season race page now includes the full separate Trondheim qualification fields: 59 women and 82 men, **26 February 2025, 7.5 km classic, WSCQUA**. The source result table lives in ski's `elo/python/ski/polars/excel365/qualification_results.json`.

`pipelines.site_official_results` projects it to `static/python/cross-country/excel365/official_results.json`. `cross_country_site_data` regenerates this artifact from accepted inputs. The site workflow also merges newly discovered qualification tables before staging accepted ski data. Merge the ski qualification PR and full historical registry PR #218 before this website workflow change; no workflow dispatch or deployment is performed by these PRs.

The projection retains official race and competitor IDs, and resolves local profile links from an explicit registry FIS binding or an explicit user-reviewed source translation to an existing full-registry identity. The ten translations retain the exact user-review receipt hash and distinguish that review from local same-race evidence. A unique same-sex/normalized-name/nation fallback remains available for other source records. Ambiguous matches keep source-keyed links; no fuzzy match is used. Unbound entries use `fis_id` on the profile URL; this is a source-results view and does not allocate or declare a new local athlete. Subsequent full historical registry reconciliation automatically changes generated links to the established local identity. A-tier is not inferred. Qualification results never enter the rated history, career rankings, or appearance-count generators.

Profiles with accepted team appearances and no rated individual history now display their name, team appearances, and a clear empty-history explanation. Samuel Jaramillo's existing local ID 20921 has the accepted 5 March 2025 team-sprint appearance for Colombia, team place 40, and no classified qualification result. Team Elo is not presented as individual Elo; no rated row is synthesized. The radar and rating-mode controls are hidden for this state.

The committed website artifact was generated from accepted ski qualification results, the full historical registry candidate (PR #218, SHA-256 `12f6a264b1c0d5ffcc4668625a73adb5d9aa36cf1a4cd01a9c33129e1308c332`), existing website individual metadata, and accepted relay/team-sprint CSVs, with no rating or model rerun. The standalone generator can regenerate only this artifact:

```bash
python3 -m pipelines.site_official_results \
  --qualification-results /ski/elo/python/ski/polars/excel365/qualification_results.json \
  --athlete-registry /ski/elo/python/ski/polars/excel365/athlete_registry.csv \
  --identity-translations /ski/elo/python/ski/polars/excel365/qualification_identity_translations.json \
  --individual-info-root static/python/cross-country/excel365 \
  --team-history /ski/elo/python/ski/polars/relay/excel365/men_relay_chrono.csv \
  --team-history /ski/elo/python/ski/polars/relay/excel365/ladies_relay_chrono.csv \
  --team-history /ski/elo/python/ski/polars/relay/excel365/team_sprint_chrono.csv \
  --output static/python/cross-country/excel365/official_results.json
```

Validation: focused Python site-generation and qualification/profile tests, Node source/local profile routing and empty-history rendering tests, and syntax checks for the modified inline scripts. No live browser session or deployment is needed to prepare these reviewable changes.
