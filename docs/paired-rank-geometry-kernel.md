# Paired rank geometry kernel

`pipelines.paired_rank_geometry` evaluates the reviewed contrast on **supplied**
latent scores X and tie priorities U. A0 ranks X after a common final clamp;
B1 ranks the same X before that clamp. It does not generate random numbers,
fit or predict, load history/models, instrument R, or change production policy.
Nothing calls it from a workflow or forecast path.

The source specification is the personally reviewed artifact
`MODEL-RANK-BEFORE-CLIP-PLAN`, manifest SHA256
`4c1d0fc0363d8d4d053c6fa2135fe1f14e720033fa61f6146b394a1bea7988ee`.
The fixed examples in the test fixture come from that specification. The fixture
and this library contain mathematical examples, not new race forecasts.

## Explicit boundary

`RankGeometryRequest.from_mapping` and `evaluate_request` accept the closed schema
`nordicnumbers.rank-geometry-kernel-request/v1`:

```python
from pipelines.paired_rank_geometry import evaluate_request

result = evaluate_request({
    "schema_id": "nordicnumbers.rank-geometry-kernel-request/v1",
    "athlete_ids": ["a", "b", "c"],
    "latent_scores": [[120.0], [105.0], [80.0]],
    "tie_priorities": [[0.9], [0.1], [0.5]],
    "clip_lower": 0,
    "clip_upper": 100,
    "position_thresholds": [1, 3, 5, 10, 30],
})
# One fixed column: A0 ranks (2,1,3), B1 ranks (1,2,3).
projection = result.to_mapping()
```

Rows are athletes in the supplied order; columns are simulations. No ordering is
inferred from athlete IDs. IDs must be distinct nonempty exact strings. Numeric
cells must be finite binary64 values (losslessly representable integer literals
also work); booleans, strings, nulls and lossy integers are rejected. X may be
negative or exceed100. U must have the exact same shape and values in `[0,1)`.
No rows are filtered. Empty/ragged matrices are invalid.

V1 requires explicit common bounds0/100 and distance thresholds1/3/5/10/30.
Unknown fields, including a seed, are rejected. The lower-level keyword-only
`paired_rank_geometry` additionally permits explicit other common finite bounds
and increasing positive integer thresholds for mathematical use; it has no
defaults and does not authorize other experiment settings. Neither API accepts
athlete-specific bounds. Tiny fixtures may have fewer than three athletes; a
future study adapter must enforce its separately registered full event field.

Each arm orders by descending score, then ascending U, then original field
index if both keys are exactly equal. Genuine latent ties therefore retain the
same priorities. Final clamping uses strict comparisons, preserving equal
endpoints including signed zero. There is no interior rounding, replacement of
nonfinite cells, extra random draw, rescaling or transformation of X.

The immutable result contains bounded Y, each arm's full integer rank matrix,
integer top-k counts and unrounded counts/N probabilities. Thresholds above
field size count all athletes. Every column is a permutation; counts are nested
and sum to `N * min(k, n)` for each threshold. Inputs are not mutated. The JSON
projection uses `nordicnumbers.rank-geometry-kernel-result/v1` and the exact arm
IDs `A0_clip_then_random_rank` / `B1_latent_then_random_rank`.

## Deliberately outside this unit

This is a **kernel boundary**, not the full historical request, a signed receipt,
an input-authority validator, a scorer/attempt ledger, or a real study runner.
It cannot prove that a caller's X/U came from the same fitted model or original
R RNG stream. It does not implement the proposed base::rank observation hook.
The original elevation authority, literal R rank bytes/hash algorithm, residual
tie behavior, source count/RNG parity and input/fit/fill bindings remain gates
before any real execution. A subsequent versioned study wrapper must bind them.

Both model means, SD rules, fills, period/elevation adjustments, earlier clamps
and the source placing-point table remain outside this library and unchanged.
X is an internal score, not literal predicted points. No target replacement,
probability calibration, model/parameter adoption, public forecast or Model Zone
update is implemented. The six already exposed development events and three
proposed Monte Carlo streams establish no power, predictive lift or adoption.

## Deterministic verification

```sh
python3 -B -m unittest discover -s tests -p test_paired_rank_geometry.py -v
```

Tests include all ten reviewed examples,1,296 fixed cases against an independent
pairwise-counting oracle (not another sort), column orientation, exact count and
probability invariants, enumerated boundary tie ordering, signed zero, unchanged
inputs/immutable results and closed/type/shape/finite-value controls. They make
no R, RNG, history, model or producer call. These tests do not establish actual
R implementation/RNG parity.
