# Shared production XGBoost call and scoped required-family receipt.
team_requires_xgboost <- function() {
  value <- tolower(Sys.getenv("NORDIC_TEAM_REQUIRE_XGBOOST", "false"))
  if (!value %in% c("true", "false")) stop("Invalid NORDIC_TEAM_REQUIRE_XGBOOST")
  identical(value, "true")
}

assert_team_boosting_runtime <- function(require_namespace = requireNamespace,
                                         version = packageVersion) {
  minimum <- c(caret = "7.1-0", xgboost = "3.0.0")
  for (name in names(minimum)) {
    if (!require_namespace(name, quietly = TRUE)) stop(paste("Required team package missing:", name))
    if (version(name) < package_version(minimum[[name]])) {
      stop(paste("Unsupported team package version:", name, "requires >=", minimum[[name]]))
    }
  }
  invisible(TRUE)
}

team_boosting_grid <- function() {
  expand.grid(nrounds = c(50, 100), max_depth = c(3, 4), eta = 0.03,
              gamma = 0.1, colsample_bytree = 0.8, min_child_weight = 1, subsample = 0.8)
}

team_training_control <- function() {
  caret::trainControl(method = "cv", number = 5, classProbs = TRUE,
                      summaryFunction = caret::defaultSummary, savePredictions = "final")
}

train_team_xgboost <- function(formula, data, control) {
  caret::train(formula, data = data, method = "xgbTree", trControl = control,
               tuneGrid = team_boosting_grid(), verbose = FALSE)
}

team_model_audit <- new.env(parent = emptyenv())
team_model_audit$path <- NULL
team_model_audit$rows <- list()

init_team_model_receipt <- function(path, logical_date) {
  team_model_audit$path <- path
  team_model_audit$logical_date <- as.character(logical_date)
  team_model_audit$rows <- list()
  if (team_requires_xgboost()) assert_team_boosting_runtime()
}

record_team_model_fit <- function(gender, leg, target, requested, model, training_rows,
                                  status = "complete", error = "") {
  actual <- if (is.null(model)) "none" else if (!is.null(model$method)) model$method else class(model)[1]
  booster <- !is.null(model) && inherits(model$finalModel, "xgb.Booster")
  if (status == "complete" && requested == "xgbTree" && team_requires_xgboost() &&
      (actual != "xgbTree" || !booster)) stop("Required XGBoost fit returned another family")
  if (is.null(team_model_audit$path)) return(invisible(NULL))
  version <- function(name) if (requireNamespace(name, quietly = TRUE)) as.character(packageVersion(name)) else "unavailable"
  row <- data.frame(logical_date = team_model_audit$logical_date, gender = gender,
    leg = leg, target = target, training_rows = training_rows, requested_method = requested,
    actual_method = actual, xgb_booster = booster, fallback = requested == "xgbTree" && actual != "xgbTree",
    status = status, caret_version = version("caret"), xgboost_version = version("xgboost"),
    error = error, stringsAsFactors = FALSE)
  team_model_audit$rows[[length(team_model_audit$rows) + 1L]] <- row
  dir.create(dirname(team_model_audit$path), recursive = TRUE, showWarnings = FALSE)
  write.csv(do.call(rbind, team_model_audit$rows), team_model_audit$path, row.names = FALSE, na = "")
  invisible(row)
}
