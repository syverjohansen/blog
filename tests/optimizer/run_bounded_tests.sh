#!/usr/bin/env bash
# Run at repository root. Tiny fixtures only; no fits/searches/forecasts.
set -euo pipefail
Rscript tests/optimizer/test_evaluation_contract.R . candidate
Rscript tests/optimizer/test_evaluation_review_regressions.R . after
Rscript tests/optimizer/test_evaluation_identity_regressions.R . after
Rscript tests/optimizer/test_current_main_integration.R .
Rscript tests/optimizer/test_team_preflight.R .
Rscript tests/optimizer/test_route_coherence.R .
Rscript tests/optimizer/test_partial_source_routes.R .
Rscript tests/optimizer/source_smoke.R .
Rscript tests/optimizer/parallel_dispatch_smoke.R .
