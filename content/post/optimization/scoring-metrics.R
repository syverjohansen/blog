# scoring-metrics.R
# Scoring metrics for parameter optimization
# Implements Brier score, log loss, and calibration error

suppressPackageStartupMessages({
  library(dplyr)
})

# =============================================================================
# BRIER SCORE
# =============================================================================

#' Calculate Brier Score for a single threshold
#'
#' @param predictions Data frame with athlete_id and prob_top_{threshold} columns
#' @param actuals Data frame with athlete_id and Place columns
#' @param threshold Position threshold (1, 3, 5, 10, or 30)
#' @return Brier score (lower is better, range 0-1)
calculate_brier_score <- function(predictions, actuals, threshold) {
  prob_col <- paste0("prob_top_", threshold)

  if (!prob_col %in% names(predictions)) {
    metric_contract_stop("Missing required probability column: ", prob_col)
  }

  merged <- predictions %>%
    metric_actuals_join(actuals, threshold) %>%
    mutate(
      outcome = as.numeric(Place <= threshold),
      squared_error = (.data[[prob_col]] - outcome)^2
    )

  if (nrow(merged) == 0) {
    return(NA)
  }

  brier_score <- mean(merged$squared_error, na.rm = TRUE)
  return(brier_score)
}

#' Calculate Brier Score across multiple races
#'
#' @param backtest_results List of backtest results (each with predictions and actuals)
#' @param threshold Position threshold
#' @return Aggregate Brier score
calculate_brier_score_aggregate <- function(backtest_results, threshold) {
  cases <- aggregate_metric_cases(backtest_results, threshold)
  if (!nrow(cases)) return(NA_real_)
  outcome <- as.numeric(cases$Place <= threshold)
  # Preserve legacy pooled-entry weighting, including every explicit DNS entry.
  mean((cases[[paste0("prob_top_", threshold)]] - outcome)^2)
}

# =============================================================================
# LOG LOSS (Cross-Entropy)
# =============================================================================

#' Calculate Log Loss for a single threshold
#'
#' @param predictions Data frame with athlete_id and prob_top_{threshold} columns
#' @param actuals Data frame with athlete_id and Place columns
#' @param threshold Position threshold
#' @param eps Small value to prevent log(0)
#' @return Log loss (lower is better)
calculate_log_loss <- function(predictions, actuals, threshold, eps = 1e-7) {
  prob_col <- paste0("prob_top_", threshold)

  if (!prob_col %in% names(predictions)) {
    metric_contract_stop("Missing required probability column: ", prob_col)
  }

  merged <- predictions %>%
    metric_actuals_join(actuals, threshold) %>%
    mutate(
      outcome = as.numeric(Place <= threshold),
      # Clip probabilities to avoid log(0)
      prob_clipped = pmax(eps, pmin(1 - eps, .data[[prob_col]])),
      log_loss_i = -(outcome * log(prob_clipped) + (1 - outcome) * log(1 - prob_clipped))
    )

  if (nrow(merged) == 0) {
    return(NA)
  }

  mean_log_loss <- mean(merged$log_loss_i, na.rm = TRUE)
  return(mean_log_loss)
}

#' Calculate Log Loss across multiple races
#'
#' @param backtest_results List of backtest results
#' @param threshold Position threshold
#' @param eps Small value to prevent log(0)
#' @return Aggregate log loss
calculate_log_loss_aggregate <- function(backtest_results, threshold, eps = 1e-7) {
  if (length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= .5) metric_contract_stop("Invalid log-loss epsilon")
  cases <- aggregate_metric_cases(backtest_results, threshold)
  if (!nrow(cases)) return(NA_real_)
  outcome <- as.numeric(cases$Place <= threshold)
  prob <- pmax(eps, pmin(1 - eps, cases[[paste0("prob_top_", threshold)]]))
  mean(-(outcome * log(prob) + (1 - outcome) * log(1 - prob)))
}

# =============================================================================
# CALIBRATION ERROR (Expected Calibration Error - ECE)
# =============================================================================

#' Calculate Expected Calibration Error for a single threshold
#'
#' Measures how well predicted probabilities match observed frequencies.
#' A well-calibrated model has ECE close to 0.
#'
#' @param predictions Data frame with athlete_id and prob_top_{threshold} columns
#' @param actuals Data frame with athlete_id and Place columns
#' @param threshold Position threshold
#' @param n_bins Number of probability bins (default 10)
#' @return ECE score (lower is better, range 0-1)
calculate_calibration_ece <- function(predictions, actuals, threshold, n_bins = 10) {
  prob_col <- paste0("prob_top_", threshold)

  if (!prob_col %in% names(predictions)) {
    metric_contract_stop("Missing required probability column: ", prob_col)
  }

  merged <- predictions %>%
    metric_actuals_join(actuals, threshold) %>%
    mutate(
      outcome = as.numeric(Place <= threshold),
      prob = .data[[prob_col]],
      bin = cut(prob, breaks = seq(0, 1, length.out = n_bins + 1),
                include.lowest = TRUE, labels = FALSE)
    )

  if (nrow(merged) == 0) {
    return(NA)
  }

  # Calculate per-bin statistics
  bin_stats <- merged %>%
    group_by(bin) %>%
    summarise(
      n = n(),
      mean_prob = mean(prob, na.rm = TRUE),
      mean_outcome = mean(outcome, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(!is.na(mean_prob), !is.na(mean_outcome)) %>%
    mutate(
      calibration_error = abs(mean_prob - mean_outcome)
    )

  if (nrow(bin_stats) == 0) {
    return(NA)
  }

  # Weighted average by bin size
  total_n <- sum(bin_stats$n)
  ece <- sum(bin_stats$n * bin_stats$calibration_error) / total_n

  return(ece)
}

#' Calculate ECE across multiple races
#'
#' @param backtest_results List of backtest results
#' @param threshold Position threshold
#' @param n_bins Number of probability bins
#' @return Aggregate ECE
calculate_calibration_ece_aggregate <- function(backtest_results, threshold, n_bins = 10) {
  cases <- aggregate_metric_cases(backtest_results, threshold)
  if (!nrow(cases)) return(NA_real_)
  actual_cols <- intersect(c("event_id", "athlete_id", "Place", "Status"), names(cases))
  prediction_cols <- c("event_id", "athlete_id", paste0("prob_top_", threshold))
  calculate_calibration_ece(cases[, prediction_cols, drop = FALSE], cases[, actual_cols, drop = FALSE], threshold, n_bins)
}

# =============================================================================
# COMPOSITE SCORING
# =============================================================================

#' Calculate all metrics for a single race
#'
#' @param predictions Data frame with predictions
#' @param actuals Data frame with actual results
#' @param thresholds Vector of position thresholds (default: c(1, 3, 5, 10, 30))
#' @return List with all metrics
calculate_race_metrics <- function(predictions, actuals,
                                    thresholds = c(1, 3, 5, 10, 30)) {
  metrics <- list()

  for (t in thresholds) {
    t_str <- as.character(t)
    metrics[[paste0("brier_", t_str)]] <- calculate_brier_score(predictions, actuals, t)
    metrics[[paste0("logloss_", t_str)]] <- calculate_log_loss(predictions, actuals, t)
    metrics[[paste0("ece_", t_str)]] <- calculate_calibration_ece(predictions, actuals, t)
  }

  return(metrics)
}

#' Calculate all metrics across multiple races with weighted composite
#'
#' @param backtest_results List of backtest results
#' @param thresholds Vector of position thresholds
#' @param threshold_weights Weights for each threshold (should sum to 1)
#' @param metric_weights Weights for Brier, LogLoss, ECE (should sum to 1)
#' @return List with all metrics including composite score
# Report member appearances per event/team, never unique athletes across events.
# Missing legacy metadata is explicitly unrecorded, not evidence of zero gaps.
collect_feature_coverage <- function(backtest_results) {
  events <- lapply(backtest_results, function(result) {
    status <- result$feature_coverage_status
    if (is.null(status)) status <- "not_recorded"
    if (!status %in% c("recorded_team_member_coverage", "not_applicable_individual_method", "not_recorded")) {
      stop("Invalid feature coverage status")
    }
    rows <- result$feature_coverage
    if (status == "recorded_team_member_coverage") {
      required <- c("event_id", "athlete_id", "team_member_count", "team_prev_points_weighted_count",
        "team_missing_history_count", "team_missing_history_ids")
      if (!is.data.frame(rows) || !all(required %in% names(rows)) ||
          nrow(rows) != nrow(result$predictions) || anyNA(rows[, required])) stop("Incomplete feature coverage report")
      rows$athlete_id <- canonical_backtest_ids(rows$athlete_id, "coverage athlete ID")
      if (anyDuplicated(rows$athlete_id) || !setequal(rows$athlete_id, as.character(result$predictions$athlete_id)) ||
          any(rows$event_id != result$event_id)) stop("Feature coverage event/athlete mismatch")
      counts <- rows[, c("team_member_count", "team_prev_points_weighted_count", "team_missing_history_count")]
      if (any(!vapply(counts, is.numeric, logical(1))) || any(!is.finite(as.matrix(counts))) ||
          any(as.matrix(counts) < 0) || any(as.matrix(counts) != floor(as.matrix(counts))) ||
          any(rows$team_member_count < 1) ||
          any(rows$team_member_count != rows$team_prev_points_weighted_count + rows$team_missing_history_count)) {
        stop("Inconsistent feature coverage counts")
      }
      for (i in seq_len(nrow(rows))) {
        ids <- rows$team_missing_history_ids[i]
        if (rows$team_missing_history_count[i] == 0) {
          if (!identical(ids, "")) stop("Unexpected missing-history IDs")
        } else {
          parsed <- strsplit(paste0(ids, ",END"), ",", fixed = TRUE)[[1]]
          parsed <- canonical_backtest_ids(head(parsed, -1L), "missing-history member ID")
          if (length(parsed) != rows$team_missing_history_count[i] || anyDuplicated(parsed)) stop("Missing-history ID count mismatch")
        }
      }
    } else if (!is.null(rows)) stop("Coverage rows require recorded status")
    list(event_id = result$event_id, status = status, rows = rows)
  })
  recorded <- Filter(function(x) x$status == "recorded_team_member_coverage", events)
  rows <- if (length(recorded)) do.call(rbind, lapply(recorded, function(x) x$rows)) else NULL
  list(events = events, recorded_event_count = length(recorded),
    not_recorded_event_count = sum(vapply(events, function(x) x$status == "not_recorded", logical(1))),
    count_unit = "member_appearances_per_event_team",
    total_member_count = if (is.null(rows)) NULL else sum(rows$team_member_count),
    usable_history_count = if (is.null(rows)) NULL else sum(rows$team_prev_points_weighted_count),
    missing_usable_history_count = if (is.null(rows)) NULL else sum(rows$team_missing_history_count))
}

calculate_all_metrics <- function(backtest_results,
                                   thresholds = c(1, 3, 5, 10, 30),
                                   threshold_weights = c(0.30, 0.25, 0.20, 0.15, 0.10),
                                   metric_weights = c(brier = 0.5, logloss = 0.3, ece = 0.2)) {

  if (length(thresholds) != length(threshold_weights)) {
    stop("thresholds and threshold_weights must have same length")
  }

  # Calculate metrics for each threshold
  brier_scores <- numeric(length(thresholds))
  logloss_scores <- numeric(length(thresholds))
  ece_scores <- numeric(length(thresholds))

  for (i in seq_along(thresholds)) {
    t <- thresholds[i]
    brier_scores[i] <- calculate_brier_score_aggregate(backtest_results, t)
    logloss_scores[i] <- calculate_log_loss_aggregate(backtest_results, t)
    ece_scores[i] <- calculate_calibration_ece_aggregate(backtest_results, t)
  }

  # Replace NAs with worst-case values for scoring
  brier_scores[is.na(brier_scores)] <- 1.0

logloss_scores[is.na(logloss_scores)] <- 10.0
  ece_scores[is.na(ece_scores)] <- 1.0

  # Weighted averages across thresholds
  weighted_brier <- sum(brier_scores * threshold_weights)
  weighted_logloss <- sum(logloss_scores * threshold_weights)
  weighted_ece <- sum(ece_scores * threshold_weights)

  # Normalize log loss for composite (divide by log(2) to scale similar to Brier)
  normalized_logloss <- weighted_logloss / log(2)

  # Composite score
  composite_score <- metric_weights["brier"] * weighted_brier +
                     metric_weights["logloss"] * normalized_logloss +
                     metric_weights["ece"] * weighted_ece

  return(list(
    # Per-threshold metrics
    brier_by_threshold = setNames(brier_scores, paste0("top_", thresholds)),
    logloss_by_threshold = setNames(logloss_scores, paste0("top_", thresholds)),
    ece_by_threshold = setNames(ece_scores, paste0("top_", thresholds)),

    # Weighted averages
    brier_score = weighted_brier,
    log_loss = weighted_logloss,
    calibration_ece = weighted_ece,

    # Composite
    composite_score = composite_score,

    # Metadata
    feature_coverage = collect_feature_coverage(backtest_results),
    n_races = length(backtest_results),
    n_predictions = sum(sapply(backtest_results, function(r) nrow(r$predictions)))
  ))
}

# =============================================================================
# UTILITY FUNCTIONS
# =============================================================================

#' Format metrics for display
#'
#' @param metrics List from calculate_all_metrics
#' @return Formatted string
format_metrics <- function(metrics) {
  sprintf(
    "Composite: %.4f | Brier: %.4f | LogLoss: %.4f | ECE: %.4f | Races: %d | Predictions: %d",
    metrics$composite_score,
    metrics$brier_score,
    metrics$log_loss,
    metrics$calibration_ece,
    metrics$n_races,
    metrics$n_predictions
  )
}

#' Compare two parameter sets
#'
#' @param metrics1 Metrics from first parameter set
#' @param metrics2 Metrics from second parameter set
#' @return Data frame comparing metrics
compare_metrics <- function(metrics1, metrics2,
                            name1 = "Params1", name2 = "Params2") {
  data.frame(
    Metric = c("Composite", "Brier", "LogLoss", "ECE"),
    !!name1 := c(metrics1$composite_score, metrics1$brier_score,
                 metrics1$log_loss, metrics1$calibration_ece),
    !!name2 := c(metrics2$composite_score, metrics2$brier_score,
                 metrics2$log_loss, metrics2$calibration_ece),
    Diff = c(
      metrics2$composite_score - metrics1$composite_score,
      metrics2$brier_score - metrics1$brier_score,
      metrics2$log_loss - metrics1$log_loss,
      metrics2$calibration_ece - metrics1$calibration_ece
    ),
    Better = c(
      ifelse(metrics2$composite_score < metrics1$composite_score, name2, name1),
      ifelse(metrics2$brier_score < metrics1$brier_score, name2, name1),
      ifelse(metrics2$log_loss < metrics1$log_loss, name2, name1),
      ifelse(metrics2$calibration_ece < metrics1$calibration_ece, name2, name1)
    )
  )
}

# =============================================================================
# CALIBRATION PLOT DATA
# =============================================================================

#' Generate calibration plot data
#'
#' @param backtest_results List of backtest results
#' @param threshold Position threshold
#' @param n_bins Number of probability bins
#' @return Data frame with bin midpoints and observed frequencies
get_calibration_data <- function(backtest_results, threshold, n_bins = 10) {
  prob_col <- paste0("prob_top_", threshold)

  # Calibration plots must use the same validated targets as reported losses.
  all_data <- aggregate_metric_cases(backtest_results, threshold)
  if (!nrow(all_data)) return(data.frame())
  all_data <- all_data %>%
    mutate(outcome = as.numeric(Place <= threshold), prob = .data[[prob_col]]) %>%
    select(event_id, athlete_id, prob, outcome)

  # Create bins
  breaks <- seq(0, 1, length.out = n_bins + 1)
  all_data$bin <- cut(all_data$prob, breaks = breaks, include.lowest = TRUE, labels = FALSE)

  # Calculate bin statistics
  calibration_data <- all_data %>%
    group_by(bin) %>%
    summarise(
      n = n(),
      mean_predicted = mean(prob, na.rm = TRUE),
      mean_observed = mean(outcome, na.rm = TRUE),
      se_observed = sqrt(mean_observed * (1 - mean_observed) / n),
      .groups = "drop"
    ) %>%
    mutate(
      bin_midpoint = (breaks[bin] + breaks[bin + 1]) / 2
    )

  return(calibration_data)
}

cat("scoring-metrics.R loaded successfully\n")


metric_contract_stop <- function(...) {
  stop(structure(list(message = paste0(...), call = NULL),
    class = c("backtest_contract_error", "error", "condition")))
}

check_backtest_id_type <- function(values, label = "athlete ID", scalar = FALSE) {
  if (!is.null(dim(values)) || is.list(values) ||
      (is.object(values) && !is.factor(values)) ||
      !typeof(values) %in% c("integer", "double", "character")) {
    metric_contract_stop("Unsupported scalar/vector type for ", label)
  }
  if (scalar && length(values) != 1L) metric_contract_stop("Exactly one scalar required for ", label)
  invisible(TRUE)
}

canonical_backtest_ids <- function(values, label = "athlete ID", scalar = FALSE, allow_empty = FALSE) {
  # One representation at BOTH lookup boundaries. Only an already numeric,
  # exact positive safe integer is rendered as full decimal. Character/factor
  # labels stay opaque: no parsing scientific strings, stripping zeros or
  # translating namespaces. Typed containers are not flattened.
  check_backtest_id_type(values, label, scalar)
  if (!length(values)) {
    if (allow_empty) return(character())
    metric_contract_stop("Empty ", label)
  }
  if (anyNA(values)) metric_contract_stop("Missing ", label)
  if (is.factor(values)) values <- as.character(values)
  if (is.numeric(values)) {
    if (any(!is.finite(values) | values <= 0 | values != floor(values) | values > 2^53 - 1)) {
      metric_contract_stop("Numeric ", label, " must be exact positive safe integers")
    }
    values <- sprintf("%.0f", values)
  }
  ids <- as.character(values)
  if (any(!nzchar(ids)) || any(ids != trimws(ids)) ||
      any(!grepl("^[[:alnum:]_][[:alnum:]_.:+/-]*$", ids)) ||
      any(toupper(ids) %in% c("NA", "NAN", "INF", "NULL", "UNDEFINED"))) {
    metric_contract_stop("Empty/malformed ", label)
  }
  unname(ids)
}

metric_actuals_join <- function(predictions, actuals, threshold) {
  required <- c("athlete_id")
  if (!all(required %in% names(predictions)) || !all(c(required, "Place") %in% names(actuals))) {
    metric_contract_stop("Missing scoring identity/Place")
  }
  predictions$athlete_id <- canonical_backtest_ids(predictions$athlete_id, "forecast athlete ID", allow_empty = TRUE)
  actuals$athlete_id <- canonical_backtest_ids(actuals$athlete_id, "outcome athlete ID", allow_empty = TRUE)
  if (!"event_id" %in% names(predictions) && !"event_id" %in% names(actuals)) {
    # Backwards-compatible single-event metrics only. Aggregate entry point requires keys.
    predictions$event_id <- ".single_event"
    actuals$event_id <- ".single_event"
  }
  if (!"event_id" %in% names(predictions) || !"event_id" %in% names(actuals)) metric_contract_stop("Both score tables require event_id")
  for (table in list(predictions, actuals)) {
    if (anyNA(table$event_id) || anyNA(table$athlete_id) || any(!nzchar(as.character(table$event_id))) ||
        any(!nzchar(as.character(table$athlete_id))) || anyDuplicated(table[, c("event_id", "athlete_id")])) {
      metric_contract_stop("Duplicate/missing event+athlete scoring identity")
    }
  }
  prob <- paste0("prob_top_", threshold)
  if (!prob %in% names(predictions) || anyNA(predictions[[prob]]) ||
      any(!is.finite(predictions[[prob]])) || any(predictions[[prob]] < 0 | predictions[[prob]] > 1)) {
    metric_contract_stop("Invalid forecast probabilities")
  }
  extra <- attr(actuals, "unforecast_outcomes")
  if (!is.null(extra) && any(!is.na(extra$Place) & extra$Place > 0 & extra$Place <= threshold)) {
    metric_contract_stop("Official threshold outcome absent from locked forecast field")
  }
  unforecast <- dplyr::anti_join(actuals, predictions, by = c("event_id", "athlete_id"))
  if (any(!is.na(unforecast$Place) & unforecast$Place > 0 & unforecast$Place <= threshold)) {
    metric_contract_stop("Official threshold outcome absent from locked forecast field")
  }
  # Preserve forecast field. Never inner-join away unknown statuses or missing outcomes.
  cases <- merge(predictions, actuals, by = c("event_id", "athlete_id"), all.x = TRUE, sort = FALSE)
  if (nrow(cases) != nrow(predictions)) metric_contract_stop("Scoring join cardinality changed")
  known_place <- !is.na(cases$Place) & is.finite(cases$Place) & cases$Place >= 1
  status <- if ("Status" %in% names(cases)) toupper(as.character(cases$Status)) else rep("UNKNOWN", nrow(cases))
  known_loss <- !is.na(status) & status %in% c("DNS", "DNF", "DSQ")
  if (any(known_place & known_loss)) {
    metric_contract_stop("Contradictory classified Place and nonfinish status")
  }
  if (any(!known_place & !known_loss)) {
    metric_contract_stop("Unknown outcome in locked forecast field; complete official target/status evidence required")
  }
  cases$Place[!known_place & known_loss] <- Inf
  cases
}

keyed_metric_result <- function(result) {
  event <- result$event_id
  if (is.null(event) && !is.null(result$race_info$event_id)) event <- result$race_info$event_id
  if (is.null(event) || length(event) != 1L || is.na(event) || !nzchar(as.character(event))) {
    metric_contract_stop("Aggregate metrics require an explicit event_id per result")
  }
  for (slot in c("predictions", "actuals")) {
    table <- result[[slot]]
    if ("event_id" %in% names(table) && any(as.character(table$event_id) != as.character(event))) {
      metric_contract_stop("Result event_id does not match scoring rows")
    }
    table$event_id <- as.character(event)
    result[[slot]] <- table
  }
  result
}

aggregate_metric_cases <- function(backtest_results, threshold) {
  if (!length(backtest_results)) return(data.frame())
  keyed <- lapply(backtest_results, keyed_metric_result)
  events <- vapply(keyed, function(result) as.character(result$predictions$event_id[1]), character(1))
  if (anyNA(events) || anyDuplicated(events)) metric_contract_stop("Duplicate aggregate event_id")
  # Validate each event before binding, preserving coverage-evidence attributes.
  # Every aggregate loss and ECE then consumes the same normalized DNS/status
  # targets and the complete locked-field population.
  cases <- lapply(keyed, function(result) metric_actuals_join(result$predictions, result$actuals, threshold))
  dplyr::bind_rows(cases)
}
