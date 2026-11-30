# November 29 men's XC forecast audit

Original run: https://github.com/syverjohansen/blog/actions/runs/46204812154
Ski source: fa67c435ef001b13cdad97acf2c4167f3473c1e9 (history ends November 28).
The original published field contained 84 men. The attached history CSVs contain
the actual last 22 matching results, points and weights used for each athlete.
They exclude Sunday's results. The published percentages remain historical output;
this repair does not replace them using hindsight.

## Reproduced calculation

The daily runtime reduced the schedule to Sunday's races, all Technique F.
Base R read.csv inferred logical FALSE, so determine_race_type_key selected
Distance_Ms instead of Distance_F_Ms. Thus the model pooled classic and freestyle
mass starts. The reader now explicitly preserves the Technique character column.

For each result i: weight_i = exp(-0.002110 * days_before_2026_11_29).
Base mean = sum(weight_i * World_Cup_points_i) / sum(weight_i).
No synthetic GAM history was needed for either athlete (22 actual races each).
N_GAM_SAMPLES was zero, so their GAM predictions did not contribute directly.

| Calculation | Harald Østberg Amundsen | Johannes Høsflot Klæbo |
| --- | ---: | ---: |
| Weighted mean, 22 mass starts | 88.13897 | 89.13371 |
| Early-season observations / other | 4 / 18 | 3 / 19 |
| Early-season weighted mean | 98.28203 | 74.79609 |
| Welch t-test p, early vs other | 0.00006303 | 0.3804676 |
| Period adjustment (only p < .05) | +10.14306 | 0 |
| Altitude adjustment | 0 | 0 |
| Final mean | 98.28203 | 89.13371 |
| Raw weighted standard deviation | 10.89219 | 19.46774 |
| Simulation standard deviation | 16 | 16 |
| Original wins / 1,000 simulations | 403 | 191 |
| Original win probability | 40.3% | 19.1% |

The period adjustment equals the weighted mean for today's seasonal period minus
the overall weighted mean. It requires at least three observations in both groups
and a Welch-test p below .05. Klæbo's difference failed that significance gate.

Simulation SD = max(16, min(22, raw_SD * 0.8140)). Each race draws independent
normal scores for every athlete, clips scores to [0,100], then ranks descending
with random tie-breaking. Win probability is the fraction ranked first against
the entire field. It is not an Elo head-to-head conversion.

The combination of the +10.14 adjustment and the upper clipping boundary favored
Amundsen. This explains the output; it does not validate the pooled race-type
choice or prove the adjustment is well calibrated. The technique fix switches to
freestyle-specific history and tuned parameters; it does not force Klæbo to rank
first. Corrected probabilities require a separate frozen-input counterfactual.
The original run did not save its RNG seed, so its exact random draws cannot be
recovered. Future runs use a logged seed and retain each athlete's base mean,
condition adjustments, raw/scaled variance, history/fill counts and probabilities
in calculation_audit.csv files alongside the original workbooks.

## Offseason display

Linn Svahn's ID 3190 ended season 2026 at Elo 1773.959740030765.
The 2027 replay correctly starts at:

    0.85 * 1773.959740030765 + 0.15 * 1300 = 1702.8657790261502

The 2026 Summer source row is a delayed-rollover placeholder (Elo == Pelo),
whereas earlier Summer rows show the discounted value. Athlete-history rendering
now derives Summer Elo from the unadjusted Pelo, producing consistent displays
for both formats. Accepted source ratings and replay calculations are untouched.
