# Conditional projected ski-jumping teams

Projected lineups are an explicit opt-in for a team event whose own official
lineup is unavailable. They are assumptions about attendance, nations and members.
They must never be presented as an official entry list. The hosted workflow keeps
scheduled runs official-only. Manual dispatch can opt in with
`project_teams=true` after source/scientific review.

`pipelines.skijump_projected_teams` provides the event runner's lazy API:

```python
config = projection_for(target_schedule_row, all_schedule_rows)
report = projected_normalization(
    acquire, normalizer, target_schedule_row, source_scope,
    accepted_history_root, aliases_path, config, normalization_root,
)
```

The output paths must be new, isolated directories. The caller supplies the
accepted Ski acquisition and normalization modules and prepared accepted histories.
The projection calls `_resolve_identities`, `_latest_ratings` and `_team_candidates`;
it changes no rating, model, GAM, simulation or normalizer fallback calculation.

## Pool and selection

The pool is one scheduled individual event at the same city, country and sex,
within two calendar days. Choose the nearest event deterministically and fetch
only that roster. There is no retry chain to other races, venues or championship
configuration. The retained HTML must identify the selected FIS event, date, venue
and individual sex; mapped roster identities must match its competitor IDs,
FIS codes, names, birth years and nations.

This adapts the championship selector's strongest-members-within-squad concept.
It does not rerun the old configured Olympic squad or reuse its hardcoded size.
Rank each nation's strictly mapped members by the latest accepted **hill-specific
Elo strictly before the target date**, descending; break ties by canonical ID.
The selected hill field is `Normal_Elo`, `Large_Elo` or `Flying_Elo`.

Duplicate canonical/FIS IDs, sex mismatches and conflicts between roster,
canonical or latest-rating nations block the projection for review. Ambiguous
identities also block. Country comparisons reuse the existing accepted
`pipelines.site_athletes.normalize_nation` resource: explicit codes and full
names such as FRA/France and NOR/Norway compare equally, while unknown values and
true country changes still block. The proof preserves each raw source, identity
and rating nation plus its canonical comparison; it never rewrites history.

Selection requires a known canonical athlete with real finite accepted **overall
Elo and the event-specific hill Elo**. Provisional/no-history identities and
missing selection scores are excluded. These scores are never imputed. Ancillary
model covariates may use only the unchanged accepted Ski normalizer's existing
quartile fallback. `member_covariates` distinguishes each raw value, actual model
value and `accepted_rating` versus `accepted_normalizer_quartile` basis. Both gates
verify the fallback against exact accepted histories. The all-six-real gate was
incorrect: Small/Medium are unavailable for this current Large-hill roster and
are not required selection scores. No normalizer, rating or model math changes.
Keep every excluded unrated ID and every omitted nation's available/required
counts in the proof. At least two complete teams are required.

## Format assumption

`Team Normal/Large/Flying` provisionally means four members; `Super Team
Normal/Large` means two. Unsupported and mixed formats block. This is an explicit
conditional assumption, **not source certification of team size**. Changing the
config's size or hill field without matching schedule evidence is rejected.

For FIS 7808, the accepted December 11, 2026 schedule says men's Team Large on
HS142. The retained own-event page and program identify a team event, but do not
explicitly establish two versus four members. A four-person scenario must keep
its conditional format label until reviewed evidence resolves that uncertainty.
Its nearest scheduled pool is December 12 individual qualification FIS 7809,
not a stale championship squad or an automatic fallback to FIS 7811.

## Evidence and publication gates

`report.json` uses `entry_basis=projected_lineup`; `projection.json` records target
and source schedule rows, format assumption, selection field, members, omitted
nations, source URL/hash, accepted history/alias hashes and candidate hash.
`evidence/` retains the roster HTML, mapped full pool and accepted rating snapshot.
No official acquisition report/status is created for a projected target lineup.

Both shadow and publication recheck the proof hashes, pool scope, selected IDs,
sex, size, exact candidate selection scores, model covariates and team aggregates.
Shadow binds the target to its execution plan and checks the snapshots against the exact accepted
histories passed to R. Publication repeats the history check against portable
`runs/<run-id>/model-inputs/individual` files, so these must remain in artifacts.
Projected workbook countries, sex and format must match the selected denominator.

The public fragment explicitly says **Projected teams**, lists member names and
IDs, identifies the roster source, states the conditional size assumption and
lists omitted nations outside the probability denominator. Each projected JSON
also includes `entry_basis` and the full projection proof. Official publication
keeps its existing behavior and cannot relabel a projected shadow as official.

The event controller owns persistence. It retains an existing accepted forecast
and its metadata/receipt; this module never replaces it automatically. A later
explicit official-lineup replacement must preserve the earlier projected receipt
and artifacts before the controller stages the new official forecast.

## Manual hosted dispatch

After review and merge, use **Actions → Ski-jumping prediction shadow → Run
workflow** on `main`. Choose the logical date and explicitly enable
`project_teams`; enable `publish_predictions` only when publication is intended.
Both booleans default to false. Scheduled runs never pass `--project-teams`.
The simulation default remains 250, the seed remains 20260210 and the accepted
Ski source default remains `main`.

Equivalent dispatch for the reviewed December 11 scenario (do not run before
review and merge):

```bash
gh workflow run ski-jumping-prediction-shadow.yml --ref main \
  -f logical_date=2026-12-11 \
  -F project_teams=true -F publish_predictions=true
```

The controller checks persisted event identity and receipt before acquisition or
simulation. The already accepted FIS 7824 women's forecast therefore stays byte
for byte unchanged, including its original 250 simulations; only missing events
such as men's FIS 7808 can acquire new forecasts. Opting into projections does not
rerun, remap or replace the accepted women's event. Own-event official lineups
remain preferred for missing events, and conditional four-member format labels
remain visible when projection is used. Shadow and pinned publication checkouts
both include the projected module.

## Verification

```bash
python -m unittest discover -s tests -p 'test_skijump_projected_teams.py' -q
python -m unittest discover -s tests -p 'test_skijump_prediction_*.py' -q
```

The synthetic fixture was generated through the accepted Ski identity resolver,
latest-rating reader and team candidate builder. Tests consume its actual
candidate schema through shadow validation, a mocked R command, workbook checks
and publication. They cover hill versus overall rankings, two/four member
selection, scoped pools, omissions, unknown/missing/nonfinite ratings, identity
conflicts, hashes, cutoff dates, target-plan identity and publication basis.
No real R model, speculative forecast or hosted publication was run for this slice.

The captured 65-person/18-nation fixture from production run 48798489555 also
exercises actual full-name history nations, four provisional identities, ancillary
missing dimensions and the normalizer-generated nine-team/36-member candidate schema. Offline
source-to-identity-to-candidate/history validation uses the retained roster and
accepted commit 290e2cac; it makes no provider requests or real R/model calls.
