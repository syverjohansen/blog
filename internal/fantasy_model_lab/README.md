# Internal FantasyXC team evaluator

This is a working supplied-snapshot CLI, separate from the synthetic model-ablation lab and the roster-quality backtest. It does not acquire data, fit models, publish picks, or prove model skill.

Run the small synthetic end-to-end example from the repository root:

```sh
python -m internal.fantasy_model_lab.example --output /tmp/fantasy-lab-example-new
```

It creates an immutable input snapshot, freezes two legal decisions, then writes a separate results snapshot and evaluates it. Artifacts include `frozen-decisions.json`, `evaluation.json`, and `paired-metrics.csv`. Synthetic metrics are explicitly labelled and are not historical results. The output directory must be new.

For supplied snapshots use `python -m pipelines.fantasy_model_lab select --help` and `evaluate --help`. Each consumed JSON file requires its externally supplied SHA256 pin. Selection accepts no outcome file; evaluation checks the frozen decision, exact identities, prices, objectives, legality and code bindings before reading result bytes. Evaluation does not rerun the two decision optimizers. Optional hindsight is one additional optimizer call, labelled a same-frozen-pool upper bound, never a strategy. No real historical run is authorized by adding this source.

The first version supports regular individual WC finals only. The internal team contract is 100000 game credits, 16 unique FIS codes, eight per sex; the 16/8+8 rule is an implementation contract, not independently asserted as a game rule. Classified placing uses the verified 50-place finish curve. Explicit sourced DNS/DNF/DSQ score zero under this **internal finish-points target convention**; unknown/missing/cancelled results remain unknown. Any selected unknown makes that team unscorable; any unknown eligible-pool outcome prevents the exact hindsight bound. No athlete is dropped or replaced after truth is loaded.

`per_event_q_mu` retains supplied q and conditional score components. `retained_aggregate_score` instead uses the original retained aggregate forecast and requires event components to be null. It is labelled `original_retained_forecast`, never current-policy replay. Names are display fields; result joins use canonical namespace/sex plus exact native profile/code and registered event. Full captured prices/eligibility and admitted-pool versus market coverage must be explicit. Missing prices, unknown availability, or post-cutoff inputs return `UNAVAILABLE`; current prices are never substituted. Independent retention can be absent for a qualified diagnostic, but the engine never claims independent timestamp authentication or causal replay approval.

The frozen design/data dependency is `research/fantasy-model-zone-contract-20261204/CONTRACT.md` SHA256 `8c3ca18f830e3aaa4b9806783044b6f681223126c877d5e7789935e1da95d17c`, packet `a13371c7eb51b061aac726e5559c94b9ef52464fcb65fdfbcf0f8c1483f86f88`. No completed historical full-pool cohort is established: older selected-team outputs are insufficient, and late Trondheim eligibility corrections must not be backdated. A later real diagnostic requires separately validated original snapshots and an execution release; no forecast, career-history scan, website or email is part of this CLI.
