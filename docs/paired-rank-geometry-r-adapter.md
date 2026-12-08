# Supplied-latent R observation adapter

`pipelines/paired_rank_geometry_r.R` is an opt-in experiment boundary. Nothing
calls it from production or a workflow. It loads no history/model, fits nothing,
and generates no normal scores. It accepts one supplied ordered finite latent
matrix X and observes the exact uniform priorities consumed by the pinned R
random-rank declaration. The comparison is only final-clipped A0 versus latent
B1; no mean/SD/fill/feature/parameter/point-table change is introduced.

The source baseline is XC `race-picks-simulation.R` at Blog
`7cfa5b4807dcb5b05dc18ee652174d716ae993e7`, SHA256
`5c93ae0cac7b7951aec0407b537fadcb4adc4e9871e9d66635856065d9b5f284`:
indexed clamps at904–905, `apply(...rank(-x,ties.method="random"))` at918,
position counts at921–925 and count/N at932. Its normal-draw/scaling path and
all earlier distribution calculations stay outside this adapter. The actual
caller must supply their separately reviewed input/fit/fill/field/RNG bindings;
this module does not authenticate them or execute that caller.

## Versioned boundary

`rank_geometry_observe(request)` requires exactly five named fields:

- `schema_id = "nordicnumbers.rank-geometry-r-request/v1"`;
- `athlete_ids`: distinct nonempty character strings in original field order;
- `latent_scores`: finite numeric matrix, rows matching the field, at least2
  athletes and1 simulation, no dropped/reordered rows;
- `expected_r_version`: exact reviewed `R.version.string`;
- `expected_base_rank_text`: exact reviewed `rank_geometry_runtime_text()` text.

These are declaration-matching checks, not independent approval of caller
supplied evidence. No seed/default learner/history argument exists. The upstream
RNG state must already exist. The v1 source clone is tested on R4.5.1; a changed
runtime/declaration needs explicit review, not silently regenerated acceptance.

R's random rank branch calls `stats::runif(sum(!nas))` even for unique scores.
A local function clone substitutes only that one call with a recording wrapper
that invokes the same `stats::runif(n)` once, returning its values unchanged.
The base namespace is never unlocked or mutated. The adapter applies the
original strict0/100 clamps to A0 and invokes that rank clone per column. B1 uses
exact X and observed U, with ascending U and then original index resolving ties;
it consumes no randomness. Negative/above100 X is internal ranking geometry,
not a published negative point forecast. Genuine latent ties retain the shared
priorities. No rounding is applied to X/U; exact equals alone are ties.

The closed observation includes X/Y/U, both rank/count/probability matrices,
thresholds1/3/5/10/30, exact rank text/R version, RNG kind and before/after state,
rank call count and uniform count. Probability is unrounded count/N. The
`source_production_hook_installed` and `real_model_input_authenticated` flags are
false. A future model adapter must keep one automatically learned fit, fixed
fills, means/SD, and one latent matrix across both arms; these flags cannot be
promoted merely because this test passed.

## Explicit tiny parity check

From repository root, with an existing R4.5.1 and a fresh small output folder:

```
Rscript --vanilla tests/test_paired_rank_geometry_r.R . OUTPUT_DIRECTORY
```

The30 fixed-matrix/seed cases compare exact literal production-style rank
matrices and post-RNG states, plus count invariants. Eight invalid requests fail
before RNG mutation. These are synthetic uniform-draw tests, not model normal
draws, predictions or historical outputs. Generic Python discovery does not run
this R file; explicit R parity is a required separate review gate. No dependency
installation or workflow is added. The external evidence packet additionally
cross-checks all saved X/U ranks/counts against the reviewed Python kernel229
and an independent pairwise ordering oracle.

Real-history/elevation authority, a full one-event fit/distribution adapter,
causal vintage, complete-field/status/forecast timing, outcome isolation and
fresh root compute release remain separate gates. The earlier4c1d six+six study
is not rewritten or called completed by this source unit. A future single-event
smoke must be explicitly registered as exposed development, not a heldout/power
or improvement/adoption claim.
