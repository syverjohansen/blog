# Source-tree parity only; one idle worker, no search, fits, forecasts or simulations.
args <- commandArgs(trailingOnly = TRUE)
tree <- normalizePath(args[[1]], mustWork = TRUE)
expected <- normalizePath(file.path(tree, "content/post/optimization"), mustWork = TRUE)
source(file.path(expected, "param-optimizer.R"))
stopifnot(identical(optimization_source_dir, expected))
cl <- parallel::makeCluster(1L)
tryCatch({
  parallel::clusterExport(cl, "optimization_source_dir", envir = globalenv())
  answer <- parallel::clusterEvalQ(cl, {
    source(file.path(optimization_source_dir, "scoring-metrics.R"))
    source(file.path(optimization_source_dir, "backtest-engine.R"))
    source(file.path(optimization_source_dir, "param-grid.R"))
    list(path = optimization_source_dir, body = body(retained_race_field),
         keyed_ECE = body(calculate_calibration_ece_aggregate))
  })[[1]]
  stopifnot(identical(answer$path, expected), identical(answer$body, body(retained_race_field)),
            identical(answer$keyed_ECE, body(calculate_calibration_ece_aggregate)))
  cat("PASS candidate-relative source loading and one-worker function parity\n")
}, finally = parallel::stopCluster(cl))
