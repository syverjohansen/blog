# Synthetic normalizer handoff

This is a synthetic test fixture, not a prediction for real athletes. It was
created on December 11, 2026 with the accepted Ski functions
`_resolve_identities`, `_latest_ratings`, `_team_candidates` and Blog's projection
handoff. The candidate CSV is the actual normalizer output, not an abbreviated
handwritten model schema. The roster HTML is synthetic FIS-shaped markup.

Source file SHA256 values used for generation:

- `skijump_startlist_normalize.py`: `460f55fb352692550d0a4417b9901bc6aa95d8b8fec62383fba61b2d3c1cd140`
- `skijump_startlist_acquire.py`: `b0d8f82fee444f6125b43716a2916bd4e75d96288c6ab9db2e383f8d5c7450c3`

The accepted sources were retained in the project audit's
`event-independent-publication-20261211/elo/python/skijump/polars` copy. Runtime
tests need no external checkout, network or R installation.

NOR and AUT have five rated athletes each. Their overall and Large Elo orderings
are deliberately reversed. FIN has one rated athlete; BUL has an unknown
provisional identity and no rating. Four-person selection therefore includes
NOR/AUT only and explicitly omits FIN/BUL. The fixture retains input histories,
alias headers, schedule rows and the complete hashed normalization evidence.
