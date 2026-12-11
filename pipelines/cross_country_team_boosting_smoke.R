# Synthetic-only early runtime proof; never reads a roster or production history.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Expected runtime receipt output path")
source("pipelines/cross_country_team_boosting.R")
assert_team_boosting_runtime()
stopifnot(requireNamespace("jsonlite", quietly = TRUE))
set.seed(1729)
i <- seq_len(80)
fixture <- data.frame(Pelo_Pct = i / 81, Weighted_Last_5 = (i %% 11) / 11,
  Sprint_Pelo_Pct = (i %% 7) / 7, Sprint_F_Pelo_Pct = (i %% 13) / 13,
  Freestyle_Pelo_Pct = (i %% 17) / 17, Sprint_C_Pelo_Pct = (i %% 19) / 19,
  is_podium = factor(ifelse(i %% 5 < 2, "Yes", "No"), levels = c("No", "Yes")))
fit <- train_team_xgboost(is_podium ~ ., fixture, team_training_control())
stopifnot(identical(fit$method, "xgbTree"), inherits(fit$finalModel, "xgb.Booster"))
prob <- predict(fit, newdata = fixture, type = "prob")
stopifnot(is.data.frame(prob), identical(names(prob), c("No", "Yes")), nrow(prob) == nrow(fixture),
          all(is.finite(as.matrix(prob))), all(prob >= 0 & prob <= 1),
          max(abs(rowSums(prob) - 1)) < 1e-7)
receipt <- list(schema_version = "nordicnumbers.team-boosting-runtime/v1", status = "PASS",
  fixture_only = TRUE, rows = nrow(fixture), method = fit$method,
  final_model_class = class(fit$finalModel), caret_version = as.character(packageVersion("caret")),
  xgboost_version = as.character(packageVersion("xgboost")), R_version = R.version.string,
  cv_folds = 5L, tuning_grid = team_boosting_grid(), prediction_columns = names(prob),
  probabilities_finite = TRUE, production_data_reads = 0L,
  trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE))
dir.create(dirname(args[[1]]), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(receipt, args[[1]], pretty = TRUE, auto_unbox = TRUE)
