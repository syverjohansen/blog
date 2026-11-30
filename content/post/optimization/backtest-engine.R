# backtest-engine.R
# Backtesting engine for parameter optimization
# Runs simulations against historical races and evaluates predictions

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(mgcv)
})

# Source scoring metrics
optimization_source_dir <- local({
  paths <- lapply(sys.frames(), function(frame) frame$ofile)
  paths <- Filter(function(p) !is.null(p) && length(p) == 1L, paths)
  if (!length(paths)) stop("source this file by its explicit path")
  dirname(normalizePath(tail(paths, 1L)[[1]], mustWork = TRUE))
})
source(file.path(optimization_source_dir, "scoring-metrics.R"))

# =============================================================================
# CONFIGURATION
# =============================================================================

# Default number of simulations for backtesting (lower for speed)
BACKTEST_N_SIMULATIONS <- 500

# Position thresholds to evaluate
POSITION_THRESHOLDS <- c(1, 3, 5, 10, 30)

# =============================================================================
# CORE SIMULATION FUNCTIONS (Simplified for backtesting)
# =============================================================================

#' Calculate exponential decay weights for historical races
#'
#' @param days_ago Vector of days since each race
#' @param decay_lambda Decay rate (0.002 = ~50% weight after 1 year)
#' @return Vector of weights
calculate_decay_weights <- function(days_ago, decay_lambda) {
  exp(-decay_lambda * days_ago)
}

is_team_race_type <- function(sport, race_type = NULL) {
  if (is.null(race_type)) {
    return(FALSE)
  }

  race_types <- get_sport_race_types(sport)
  race_type_info <- race_types[[race_type]]
  isTRUE(race_type_info$is_team)
}

get_team_bucket_race_types <- function(sport, race_type) {
  if (sport == "cross-country" && race_type == "Mixed_Relay") {
    return("Relay")
  }
  if (sport == "skijump" && race_type %in% c("Team_Large", "Team_Normal")) {
    return(c("Team Large", "Team Normal", "Team"))
  }
  if (sport == "skijump" && race_type == "Mixed_Team") {
    return(c("Team Large", "Team Normal", "Team Flying", "Mixed Team"))
  }

  switch(race_type,
    "Relay" = "Relay",
    "Mixed_Relay" = "Mixed Relay",
    "Single_Mixed_Relay" = "Single Mixed Relay",
    "Team" = "Team",
    "Team_Sprint" = "Team Sprint",
    "Mixed_Team" = "Mixed Team",
    "Mixed_Team_Sprint" = "Mixed Team Sprint",
    "Team_Large" = "Team Large",
    "Team_Normal" = "Team Normal",
    race_type
  )
}

replace_na_with_quartile_backtest <- function(x) {
  if (all(is.na(x))) {
    return(rep(0, length(x)))
  }

  q1 <- suppressWarnings(as.numeric(stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE)))
  if (!is.finite(q1) || is.na(q1)) {
    q1 <- suppressWarnings(median(x, na.rm = TRUE))
  }
  if (!is.finite(q1) || is.na(q1)) {
    q1 <- 0
  }
  x[is.na(x)] <- q1
  x
}

filter_positive_coefficients_backtest <- function(data, response_var, candidate_vars) {
  if (length(candidate_vars) == 0) {
    return(character())
  }

  formula <- stats::as.formula(paste(response_var, "~", paste(candidate_vars, collapse = " + ")))
  fit <- tryCatch(stats::lm(formula, data = data), error = function(e) NULL)
  if (is.null(fit)) {
    return(candidate_vars)
  }

  coeffs <- stats::coef(fit)
  coeffs <- coeffs[intersect(names(coeffs), candidate_vars)]
  positive_vars <- names(coeffs)[is.finite(coeffs) & coeffs > 0]

  if (length(positive_vars) == 0) {
    return(candidate_vars)
  }

  positive_vars
}

load_individual_chrono_for_team <- function(sport, gender, race_type) {
  mixed_race_types <- c("Mixed_Relay", "Single_Mixed_Relay", "Mixed_Team", "Mixed_Team_Sprint")

  if (race_type %in% mixed_race_types) {
    men <- load_chrono_data(sport, "men")
    ladies <- load_chrono_data(sport, "ladies")
    return(bind_rows(men, ladies))
  }

  load_chrono_data(sport, gender)
}

ensure_team_pelo_columns_backtest <- function(df) {
  elo_cols <- grep("^Avg_.*Elo$", names(df), value = TRUE)
  for (col in elo_cols) {
    previous <- sub("Elo$", "Pelo", col)
    if (!previous %in% names(df)) {
      backtest_contract_stop("Missing retained pre-race team rating: ", previous)
    }
  }
  df
}

calculate_team_percentage_columns_backtest <- function(team_chrono) {
  team_chrono <- ensure_team_pelo_columns_backtest(team_chrono)
  team_pelo_cols <- grep("^Avg_.*Pelo$", names(team_chrono), value = TRUE)

  if (length(team_pelo_cols) == 0) {
    return(team_chrono)
  }

  group_cols <- intersect(c("event_id", "Sex", "Season", "Race", "Date"), names(team_chrono))
  if (length(group_cols) == 0) {
    return(team_chrono)
  }

  team_chrono %>%
    group_by(across(all_of(group_cols))) %>%
    mutate(across(all_of(team_pelo_cols), ~ {
      col_max <- suppressWarnings(max(.x, na.rm = TRUE))
      if (!is.finite(col_max) || is.na(col_max) || col_max <= 0) {
        NA_real_
      } else {
        .x / col_max
      }
    }, .names = "{.col}_pct")) %>%
    ungroup()
}

extract_member_ids_backtest <- function(row_df) {
  if (nrow(row_df) != 1L) backtest_contract_stop("Membership extraction requires exactly one team row")
  names_all <- names(row_df)
  possible <- grep("^Member_.*_ID$", names_all, value = TRUE)
  columns <- grep("^Member_[0-9]+_ID$", names_all, value = TRUE)
  if (length(possible) != length(columns) || anyDuplicated(columns) || sum(names_all == "MemberIDs") > 1L) {
    backtest_contract_stop("Malformed/conflicting numbered membership columns")
  }
  numbered <- NULL
  if (length(columns)) {
    positions <- suppressWarnings(as.integer(sub("^Member_([0-9]+)_ID$", "\\1", columns)))
    if (anyNA(positions) || anyDuplicated(positions) || !identical(sort(positions), seq_len(length(columns)))) {
      backtest_contract_stop("Numbered membership requires unique contiguous legs starting at1")
    }
    columns <- columns[order(positions)]
    numbered <- vapply(columns, function(col) canonical_backtest_ids(row_df[[col]], "numbered team member ID", scalar = TRUE), character(1))
    numbered <- unname(validated_member_ids(numbered))
  }
  delimited <- NULL
  if ("MemberIDs" %in% names_all) {
    value <- row_df$MemberIDs
    check_backtest_id_type(value, "MemberIDs", scalar = TRUE)
    if (is.factor(value)) value <- as.character(value)
    if (length(value) != 1L || anyNA(value)) backtest_contract_stop("Empty/malformed MemberIDs")
    if (is.numeric(value)) {
      delimited <- validated_member_ids(value)
    } else {
      value <- trimws(as.character(value))
      if (!nzchar(value) || grepl("^,|,$", value)) backtest_contract_stop("Empty/malformed MemberIDs")
      delimited <- validated_member_ids(trimws(strsplit(value, ",", fixed = TRUE)[[1]]))
    }
  }
  if (is.null(numbered) && is.null(delimited)) backtest_contract_stop("Retained ordered team membership required")
  if (!is.null(numbered) && !is.null(delimited) && !identical(numbered, delimited)) {
    backtest_contract_stop("Conflicting ordered team membership encodings")
  }
  if (!is.null(numbered)) numbered else delimited
}

get_weighted_prev_points_all_backtest <- function(chrono_data, athlete_id, reference_date, params, information_cutoff_at = NULL) {
  query_id <- canonical_backtest_ids(athlete_id, "history query athlete ID", scalar = TRUE)
  races <- normalize_history_identity(causal_history_prefix(chrono_data, reference_date, information_cutoff_at)) %>%
    filter(.data$ID == .env$query_id) %>%
    arrange(desc(Date)) %>%
    head(params$n_history_required)

  if (!"points" %in% names(races) && "Place" %in% names(races)) {
    wc_points <- c(100, 80, 60, 50, 45, 40, 36, 32, 29, 26,
                   24, 22, 20, 18, 16, 15, 14, 13, 12, 11,
                   10, 9, 8, 7, 6, 5, 4, 3, 2, 1)
    races$points <- vapply(races$Place, function(p) {
      if (is.na(p) || p < 1 || p > 30) return(0)
      wc_points[p]
    }, numeric(1))
  }

  races <- races %>%
    mutate(
      days_ago = as.numeric(reference_date - Date),
      weight = calculate_decay_weights(days_ago, params$decay_lambda)
    ) %>%
    filter(days_ago > 0, !is.na(points))

  if (nrow(races) == 0) {
    return(list(mean = NA_real_, n = 0L))
  }

  weights <- races$weight / sum(races$weight)
  list(
    mean = sum(races$points * weights),
    n = nrow(races)
  )
}

compute_team_member_weighted_points_backtest <- function(member_ids, chrono_data, reference_date, params, information_cutoff_at = NULL) {
  member_ids <- validated_member_ids(member_ids)
  weighted_points <- vapply(member_ids, function(member_id) {
    get_weighted_prev_points_all_backtest(chrono_data, member_id, reference_date, params, information_cutoff_at)$mean
  }, numeric(1))
  has_history <- is.finite(weighted_points) & !is.na(weighted_points)
  valid_points <- weighted_points[has_history]
  # Preserve existing numeric predictors; make partial history coverage explicit.
  # These extra metadata columns are absent from every model predictor allowlist.
  list(team_prev_points_weighted_avg = if (length(valid_points)) mean(valid_points) else NA_real_,
       team_prev_points_weighted_sum = if (length(valid_points)) sum(valid_points) else NA_real_,
       team_prev_points_weighted_count = length(valid_points),
       team_member_count = length(member_ids),
       team_missing_history_count = sum(!has_history),
       team_missing_history_ids = paste(member_ids[!has_history], collapse = ","))
}

get_team_explanatory_vars_backtest <- function(sport) {
  switch(sport,
    "biathlon" = c(
      "team_prev_points_weighted_avg",
      "team_prev_points_weighted_sum",
      "Avg_Pelo_pct",
      "Avg_Individual_Pelo_pct",
      "Avg_Sprint_Pelo_pct",
      "Avg_Pursuit_Pelo_pct",
      "Avg_MassStart_Pelo_pct"
    ),
    "nordic-combined" = c(
      "team_prev_points_weighted_avg",
      "team_prev_points_weighted_sum",
      "Avg_Pelo_pct",
      "Avg_Individual_Pelo_pct",
      "Avg_IndividualCompact_Pelo_pct",
      "Avg_Sprint_Pelo_pct",
      "Avg_MassStart_Pelo_pct"
    ),
    "skijump" = c(
      "team_prev_points_weighted_avg",
      "team_prev_points_weighted_sum",
      "Avg_Pelo_pct",
      "Avg_Normal_Pelo_pct",
      "Avg_Large_Pelo_pct",
      "Avg_Flying_Pelo_pct"
    ),
    "cross-country" = c(
      "team_prev_points_weighted_avg",
      "team_prev_points_weighted_sum",
      "Avg_Pelo_pct"
    ),
    c("team_prev_points_weighted_avg", "team_prev_points_weighted_sum", "Avg_Pelo_pct")
  )
}

prepare_team_training_data_backtest <- function(team_chrono, individual_chrono, params,
                                                 retained_rosters = NULL) {
  if (!nrow(team_chrono)) return(team_chrono)
  # Labels come from results; every predictor/lineup comes from retained pre-race evidence.
  prepared <- lapply(seq_len(nrow(team_chrono)), function(i) {
    label <- team_chrono[i, , drop = FALSE]
    field <- retained_race_field(label, retained_rosters, team = TRUE)
    feature <- field[field$athlete_id == canonical_backtest_ids(label$ID, "training label athlete ID", scalar = TRUE), , drop = FALSE]
    if (nrow(feature) != 1L) backtest_contract_stop("Training team absent from retained roster")
    feature$Points <- if ("Points" %in% names(label)) label$Points else label$points
    feature$Place <- label$Place
    member <- compute_team_member_weighted_points_backtest(extract_member_ids_backtest(feature),
      individual_chrono, as.Date(label$Date), params, feature$information_cutoff_at[1])
    for (col in names(member)) feature[[col]] <- member[[col]]
    feature
  })
  bind_rows(prepared)
}

train_team_gam_backtest <- function(team_chrono, individual_chrono, sport, race_type, gender, params, retained_rosters = NULL) {
  bucket_types <- get_team_bucket_race_types(sport, race_type)
  filtered_data <- team_chrono %>%
    mutate(Date = as.Date(Date)) %>%
    filter(RaceType %in% bucket_types)

  if (gender == "men" && "Sex" %in% names(filtered_data) && !(race_type %in% c("Mixed_Relay", "Single_Mixed_Relay", "Mixed_Team", "Mixed_Team_Sprint"))) {
    filtered_data <- filtered_data %>% filter(Sex %in% c("M", "Men", "men"))
  } else if (gender == "ladies" && "Sex" %in% names(filtered_data)) {
    filtered_data <- filtered_data %>% filter(Sex %in% c("L", "Ladies", "ladies", "F"))
  } else if (race_type %in% c("Mixed_Relay", "Single_Mixed_Relay", "Mixed_Team", "Mixed_Team_Sprint") && "Sex" %in% names(filtered_data)) {
    if (sport == "cross-country" && race_type == "Mixed_Relay") {
      filtered_data <- filtered_data %>% filter(Sex %in% c("M", "Men", "men", "L", "Ladies", "ladies", "F"))
    } else {
      filtered_data <- filtered_data %>% filter(Sex %in% c("Mixed", "X"))
    }
  }

  if (nrow(filtered_data) < 10) {
    return(NULL)
  }

  filtered_data <- prepare_team_training_data_backtest(filtered_data, individual_chrono, params, retained_rosters) %>%
    filter(!is.na(Points))

  explanatory_vars <- intersect(get_team_explanatory_vars_backtest(sport), names(filtered_data))
  if (length(explanatory_vars) == 0 || nrow(filtered_data) < 10) {
    return(NULL)
  }

  for (col in explanatory_vars) {
    filtered_data[[col]] <- replace_na_with_quartile_backtest(filtered_data[[col]])
  }

  positive_vars <- filter_positive_coefficients_backtest(filtered_data, "Points", explanatory_vars)
  if (length(positive_vars) == 0) {
    positive_vars <- explanatory_vars[1]
  }

  smooth_terms <- paste("s(", positive_vars, ")", collapse = " + ")
  gam_formula <- as.formula(paste("Points ~", smooth_terms))
  points_model <- tryCatch(gam(gam_formula, data = filtered_data, method = "REML"), error = function(e) NULL)

  if (is.null(points_model)) {
    return(NULL)
  }

  residual_sd <- sqrt(points_model$sig2)
  if (!is.finite(residual_sd) || is.na(residual_sd)) {
    residual_sd <- stats::sd(filtered_data$Points, na.rm = TRUE)
  }
  if (!is.finite(residual_sd) || is.na(residual_sd)) {
    residual_sd <- params$sd_max
  }

  feature_defaults <- lapply(positive_vars, function(col) replace_na_with_quartile_backtest(filtered_data[[col]])[1])
  names(feature_defaults) <- positive_vars

  list(
    model = points_model,
    residual_sd = residual_sd,
    features = positive_vars,
    feature_defaults = feature_defaults,
    fallback_points = median(filtered_data$Points, na.rm = TRUE)
  )
}

#' Build athlete distribution from historical data
#'
#' @param athlete_id Athlete ID
#' @param chrono_data Historical race data
#' @param race_date Date of race being predicted
#' @param params List of parameters (decay_lambda, n_history_required, etc.)
#' @return List with mean and sd for athlete's point distribution
build_athlete_distribution_backtest <- function(athlete_id, chrono_data, race_date, params, train_end = NULL, information_cutoff_at = NULL) {

  # Population and personal histories use the identical causal prefix.
  query_id <- canonical_backtest_ids(athlete_id, "history query athlete ID", scalar = TRUE)
  population_data <- chrono_data
  chrono_data <- normalize_history_identity(causal_history_prefix(chrono_data, race_date, information_cutoff_at))
  if (is.null(train_end)) {
    population_data <- chrono_data
  } else {
    population_data <- normalize_history_identity(causal_history_prefix(population_data, min(as.Date(race_date), as.Date(train_end) + 1), information_cutoff_at))
  }
  athlete_history <- chrono_data %>%
    filter(.data$ID == .env$query_id) %>%
    arrange(desc(Date)) %>%
    head(params$n_history_required)

  n_races <- nrow(athlete_history)

  if (n_races == 0) {
    # No history - use population median with high variance
    pop_median <- median(population_data$points[is.finite(population_data$points)], na.rm = TRUE)
    return(list(
      mean = ifelse(is.na(pop_median), 10, pop_median),
      sd = params$sd_max,
      n_races = 0
    ))
  }

  # Calculate decay weights
  days_ago <- as.numeric(race_date - athlete_history$Date)
  weights <- calculate_decay_weights(days_ago, params$decay_lambda)
  weights <- weights / sum(weights)  # Normalize

  # Weighted mean and SD
  weighted_mean <- sum(athlete_history$points * weights)
  weighted_var <- sum(weights * (athlete_history$points - weighted_mean)^2)
  weighted_sd <- sqrt(weighted_var)

  # Apply scaling and bounds
  scaled_sd <- weighted_sd * params$sd_scale_factor
  bounded_sd <- pmax(params$sd_min, pmin(params$sd_max, scaled_sd))

  # If insufficient history, increase uncertainty
  if (n_races < params$n_history_required) {
    history_factor <- n_races / params$n_history_required
    bounded_sd <- bounded_sd + (params$sd_max - bounded_sd) * (1 - history_factor) * params$gam_fill_weight_factor
  }

  return(list(
    mean = weighted_mean,
    sd = bounded_sd,
    n_races = n_races
  ))
}

#' Run Monte Carlo simulation for a race
#'
#' @param athlete_distributions Named list of distributions (name = athlete_id)
#' @param n_simulations Number of simulations
#' @param position_thresholds Vector of position thresholds to calculate
#' @return Data frame with athlete_id and prob_top_X columns
simulate_race_backtest <- function(athlete_distributions, n_simulations = BACKTEST_N_SIMULATIONS,
                                    position_thresholds = POSITION_THRESHOLDS) {

  n_athletes <- length(athlete_distributions)
  athlete_ids <- names(athlete_distributions)

  if (n_athletes < 2) {
    return(data.frame())
  }

  # Extract means and SDs
  means <- sapply(athlete_distributions, function(d) d$mean)
  sds <- sapply(athlete_distributions, function(d) d$sd)

  # Replace any NA/Inf values
  means[is.na(means) | !is.finite(means)] <- 10
  sds[is.na(sds) | !is.finite(sds)] <- 16

  # Run simulations
  position_counts <- matrix(0, nrow = n_athletes, ncol = length(position_thresholds))

  for (sim in 1:n_simulations) {
    # Generate random points for each athlete
    sim_points <- rnorm(n_athletes, mean = means, sd = sds)

    # Rank by points (higher is better)
    ranks <- rank(-sim_points, ties.method = "random")

    # Count position achievements
    for (i in seq_along(position_thresholds)) {
      threshold <- position_thresholds[i]
      position_counts[, i] <- position_counts[, i] + as.numeric(ranks <= threshold)
    }
  }

  # Convert counts to probabilities
  position_probs <- position_counts / n_simulations

  # Build result dataframe
  result <- data.frame(
    athlete_id = as.character(athlete_ids),
    mean_points = means,
    sd_points = sds,
    stringsAsFactors = FALSE
  )

  for (i in seq_along(position_thresholds)) {
    col_name <- paste0("prob_top_", position_thresholds[i])
    result[[col_name]] <- position_probs[, i]
  }

  return(result)
}

# =============================================================================
# BACKTEST FUNCTIONS
# =============================================================================

#' Get actual race results from chrono data
#'
#' @param race_info Data frame row with race metadata (Date, Sex, Distance, etc.)
#' @param chrono_data Full chrono data
#' @return Data frame with athlete_id and Place columns
get_race_results <- function(race_info, chrono_data) {
  event <- backtest_event_id(race_info)
  if (!"event_id" %in% names(chrono_data)) backtest_contract_stop("Results require explicit event_id")
  results <- chrono_data[as.character(chrono_data$event_id) == event, , drop = FALSE]
  if (!all(c("ID", "Place") %in% names(results))) backtest_contract_stop("Missing result identity/place")
  results$ID <- canonical_backtest_ids(results$ID, "result athlete ID", allow_empty = TRUE)
  if (anyDuplicated(results$ID)) backtest_contract_stop("Duplicate event+athlete outcome")
  if ("Date" %in% names(results) && any(as.Date(results$Date) != as.Date(race_info$Date))) backtest_contract_stop("Result event/date mismatch")
  if ("Sex" %in% names(results) && any(as.character(results$Sex) != as.character(race_info$Sex))) backtest_contract_stop("Result event/sex mismatch")
  out <- data.frame(event_id = event, athlete_id = results$ID, Place = results$Place)
  out$Status <- if ("Status" %in% names(results)) toupper(as.character(results$Status)) else "UNKNOWN"
  out
}

#' Get startlist for a historical race (athletes who competed)
#'
#' @param race_info Race metadata
#' @param chrono_data Full chrono data
#' @return Vector of athlete IDs
get_race_startlist <- function(race_info, chrono_data = NULL, retained_rosters = NULL) {
  # chrono_data kept as an ignored positional argument for a clear migration error.
  retained_race_field(race_info, retained_rosters)$athlete_id
}

backtest_team_race <- function(race_info, team_chrono, individual_chrono, params,
                               sport, gender, race_type,
                               n_simulations = BACKTEST_N_SIMULATIONS,
                               retained_rosters = NULL, train_end = NULL) {
  race_date <- as.Date(race_info$Date)
  current_rows <- retained_race_field(race_info, retained_rosters, team = TRUE)
  resolved <- resolve_evaluation_event_route(current_rows, sport, race_type)
  if (!resolved$selected || !resolved$team) backtest_contract_stop("Team event contradicts actual execution route")
  if (nrow(current_rows) < 2L) backtest_contract_stop("Team field must have at least two entrants")
  training_reference <- if (is.null(train_end)) race_date else min(race_date, as.Date(train_end) + 1)
  training_rows <- causal_history_prefix(team_chrono, training_reference, current_rows$information_cutoff_at[1])
  model_info <- train_team_gam_backtest(training_rows, individual_chrono, sport, race_type, gender, params, retained_rosters)
  team_distributions <- list()
  coverage_rows <- list()
  for (i in seq_len(nrow(current_rows))) {
    feature <- current_rows[i, , drop = FALSE]
    member <- compute_team_member_weighted_points_backtest(extract_member_ids_backtest(feature), individual_chrono, race_date, params, feature$information_cutoff_at[1])
    for (col in names(member)) feature[[col]] <- member[[col]]
    coverage_rows[[i]] <- data.frame(event_id = backtest_event_id(race_info),
      athlete_id = feature$athlete_id,
      team_member_count = member$team_member_count,
      team_prev_points_weighted_count = member$team_prev_points_weighted_count,
      team_missing_history_count = member$team_missing_history_count,
      team_missing_history_ids = member$team_missing_history_ids,
      stringsAsFactors = FALSE)
    mean_points <- NA_real_
    if (!is.null(model_info)) {
      for (col in model_info$features) {
        if (!col %in% names(feature) || is.na(feature[[col]][1])) feature[[col]] <- model_info$feature_defaults[[col]]
      }
      mean_points <- as.numeric(predict(model_info$model, newdata = feature, type = "response"))[1]
    }
    if (!is.finite(mean_points)) {
      # Fixed fit cohort if supplied, otherwise strict pre-race prefix. Never current/future rows.
      mean_points <- if (!is.null(model_info)) model_info$fallback_points else median(training_rows$points[is.finite(training_rows$points)], na.rm = TRUE)
    }
    if (!is.finite(mean_points)) mean_points <- 10
    raw_sd <- if (!is.null(model_info)) model_info$residual_sd else params$sd_max
    team_distributions[[feature$athlete_id]] <- list(mean = mean_points,
      sd = pmax(params$sd_min, pmin(params$sd_max, raw_sd * params$sd_scale_factor)))
  }
  predictions <- simulate_race_backtest(team_distributions, n_simulations)
  validate_backtest_prediction_field(predictions, current_rows)
  predictions$event_id <- backtest_event_id(race_info)
  actuals <- field_actuals(current_rows, get_race_results(race_info, team_chrono))
  coverage <- do.call(rbind, coverage_rows)
  # Reporting only: preserve keyed counts/IDs after feature rows leave scope.
  for (col in setdiff(names(coverage), c("event_id", "athlete_id"))) {
    predictions[[col]] <- coverage[[col]][match(predictions$athlete_id, coverage$athlete_id)]
  }
  list(feature_coverage_status = "recorded_team_member_coverage", feature_coverage = coverage,
       predictions = predictions, actuals = actuals, race_info = race_info,
       event_id = backtest_event_id(race_info), n_athletes = nrow(current_rows))
}

#' Backtest a single race with given parameters
#'
#' @param race_info Data frame row with race metadata
#' @param chrono_data Full chrono data
#' @param params List of simulation parameters
#' @param n_simulations Number of Monte Carlo simulations
#' @return List with predictions, actuals, and race_info
backtest_race <- function(race_info, chrono_data, params,
                          n_simulations = BACKTEST_N_SIMULATIONS,
                          sport = NULL, gender = NULL, race_type = NULL,
                          individual_chrono = NULL, retained_rosters = NULL, train_end = NULL) {

  if (!is.null(sport) && !is.null(race_type) && is_team_race_type(sport, race_type)) {
    return(backtest_team_race(
      race_info = race_info,
      team_chrono = chrono_data,
      individual_chrono = individual_chrono,
      params = params,
      sport = sport,
      gender = gender,
      race_type = race_type,
      n_simulations = n_simulations,
      retained_rosters = retained_rosters, train_end = train_end
    ))
  }

  race_date <- as.Date(race_info$Date)

  # Get athletes who competed in this race
  field <- retained_race_field(race_info, retained_rosters)
  if (is.null(sport)) backtest_contract_stop("Explicit sport required for evaluated source agreement")
  resolved <- resolve_evaluation_event_route(field, sport, race_type)
  if (!resolved$selected || resolved$team) backtest_contract_stop("Individual event contradicts actual execution route")
  athlete_ids <- field$athlete_id

  if (length(athlete_ids) < 5) {
    backtest_contract_stop("Individual retained field must have at least five entrants")
  }

  # Build distributions for each athlete
  athlete_distributions <- list()
  for (id in athlete_ids) {
    dist <- build_athlete_distribution_backtest(
      athlete_id = id,
      chrono_data = chrono_data,
      race_date = race_date,
      params = params, train_end = train_end, information_cutoff_at = field$information_cutoff_at[1]
    )
    athlete_distributions[[as.character(id)]] <- dist
  }

  # Run simulation
  predictions <- simulate_race_backtest(
    athlete_distributions = athlete_distributions,
    n_simulations = n_simulations
  )

  if (nrow(predictions) == 0) {
    backtest_contract_stop("Empty forecast output; event cannot be silently skipped")
  }

  # Get actual results
  validate_backtest_prediction_field(predictions, field)
  predictions$event_id <- backtest_event_id(race_info)
  actuals <- field_actuals(field, get_race_results(race_info, chrono_data))

  return(list(
    event_id = backtest_event_id(race_info),
    predictions = predictions,
    actuals = actuals,
    race_info = race_info,
    n_athletes = length(athlete_ids),
    feature_coverage_status = "not_applicable_individual_method"
  ))
}

#' Backtest multiple races with given parameters
#'
#' @param races Data frame of races to backtest
#' @param chrono_data Full chrono data
#' @param params List of simulation parameters
#' @param n_simulations Number of Monte Carlo simulations
#' @param verbose Print progress
#' @return List of backtest results
backtest_races <- function(races, chrono_data, params,
                            n_simulations = BACKTEST_N_SIMULATIONS,
                            verbose = FALSE,
                            sport = NULL, gender = NULL, race_type = NULL,
                            retained_rosters = NULL, train_end = NULL) {

  results <- list()
  n_races <- nrow(races)
  individual_chrono <- NULL
  team_route <- !is.null(sport) && !is.null(race_type) && is_team_race_type(sport, race_type)
  # Direct batch callers receive the actual dispatch gate before team history IO.
  for (i in seq_len(n_races)) {
    retained_race_field(races[i, , drop = FALSE], retained_rosters, team = team_route)
    if (is.null(sport)) backtest_contract_stop("Explicit sport required for evaluated source agreement")
    field <- retained_rosters[as.character(retained_rosters$event_id) == as.character(races$event_id[i]), , drop = FALSE]
    resolved <- resolve_evaluation_event_route(field, sport, race_type)
    if (!resolved$selected || resolved$team != team_route) backtest_contract_stop("Selected event contradicts actual execution route")
  }

  if (!is.null(sport) && !is.null(race_type) && is_team_race_type(sport, race_type)) {
    individual_chrono <- load_individual_chrono_for_team(sport, gender, race_type)
  }

  for (i in seq_len(n_races)) {
    if (verbose && i %% 10 == 0) {
      cat(sprintf("Backtesting race %d/%d\n", i, n_races))
    }

    # Contract failures are never silently dropped into a successful-event subset.
    race_result <- backtest_race(races[i, ], chrono_data, params, n_simulations,
      sport = sport, gender = gender, race_type = race_type,
      individual_chrono = individual_chrono, retained_rosters = retained_rosters, train_end = train_end)

    if (!is.null(race_result)) {
      results[[length(results) + 1]] <- race_result
    }
  }

  return(results)
}

#' Evaluate a parameter set on calibration races
#'
#' @param params List of simulation parameters
#' @param races Data frame of calibration races
#' @param chrono_data Full chrono data
#' @param n_simulations Number of Monte Carlo simulations
#' @return List with metrics
evaluate_params <- function(params, races, chrono_data,
                            n_simulations = BACKTEST_N_SIMULATIONS,
                            sport = NULL, gender = NULL, race_type = NULL,
                            evaluation_context = NULL) {

  validate_evaluation_context(evaluation_context, sport, race_type)
  if (is.null(sport)) backtest_contract_stop("Explicit sport required for evaluated source agreement")
  # Run backtests
  backtest_results <- backtest_races(
    races = races,
    chrono_data = chrono_data,
    params = params,
    n_simulations = n_simulations,
    verbose = FALSE,
    sport = sport,
    gender = gender,
    race_type = race_type,
    retained_rosters = evaluation_context$rosters, train_end = evaluation_context$train_end
  )

  if (length(backtest_results) == 0) {
    return(list(
      composite_score = Inf,
      brier_score = NA,
      log_loss = NA,
      calibration_ece = NA,
      n_races = 0,
      n_predictions = 0
    ))
  }

  # Calculate metrics
  metrics <- calculate_all_metrics(backtest_results)
  metrics$forecast_reports <- lapply(backtest_results, function(result) {
    field <- retained_race_field(result$race_info, evaluation_context$rosters)
    list(event_id = result$event_id, race_info = result$race_info,
      predictions = result$predictions,
      feature_coverage_status = result$feature_coverage_status,
      feature_coverage = result$feature_coverage,
      information_cutoff_at = field$information_cutoff_at[1],
      roster_sha256 = field$roster_sha256[1],
      retention_receipt_id = field$retention_receipt_id[1])
  })
  metrics$rating_state_provenance <- evaluation_context$rating_state_provenance
  metrics$causal_rating_state_attested <- identical(evaluation_context$rating_state_provenance$status, "prefix_verified")
  metrics$history_availability_status <- if ("available_at" %in% names(chrono_data)) "row_timestamps_declared_not_independently_validated" else "date_only_conservative_replay_not_historical_availability_proof"
  metrics$evidence_status <- "corrected_evaluator_only_not_production_accuracy_or_adoption"

  return(metrics)
}

# =============================================================================
# DATA LOADING HELPERS
# =============================================================================

#' Load chrono data for a sport
#'
#' @param sport Sport name ("cross-country", "alpine", "biathlon", "nordic-combined", "skijump")
#' @param gender "men" or "ladies"
#' @return Chrono data frame with standardized columns
load_chrono_data <- function(sport, gender, race_type = NULL) {
  # Map sport to directory
  sport_dirs <- list(
    "cross-country" = "ski",
    "alpine" = "alpine",
    "biathlon" = "biathlon",
    "nordic-combined" = "nordic-combined",
    "skijump" = "skijump"
  )

  sport_dir <- sport_dirs[[sport]]
  if (is.null(sport_dir)) {
    stop(paste("Unknown sport:", sport))
  }

  race_types <- get_sport_race_types(sport)
  race_type_info <- if (!is.null(race_type) && race_type %in% names(race_types)) race_types[[race_type]] else NULL
  is_team_race <- isTRUE(race_type_info$is_team)

  if (is_team_race) {
    relay_base <- file.path("~/ski/elo/python", sport_dir, "polars/relay/excel365")

    team_file <- switch(
      sport,
      "cross-country" = if (identical(race_type, "Mixed_Relay")) NULL else paste0(gender, "_relay_chrono.csv"),
      "biathlon" = switch(
        race_type,
        "Mixed_Relay" = "mixed_relay_chrono.csv",
        "Single_Mixed_Relay" = "single_mixed_relay_chrono.csv",
        paste0(gender, "_relay_chrono.csv")
      ),
      "nordic-combined" = switch(
        race_type,
        "Mixed_Team" = "mixed_team_chrono.csv",
        "Mixed_Team_Sprint" = "team_sprint_chrono.csv",
        "Team_Sprint" = "team_sprint_chrono.csv",
        paste0(gender, "_team_chrono.csv")
      ),
      "skijump" = switch(
        race_type,
        "Mixed_Team" = "mixed_team_chrono.csv",
        paste0(gender, "_team_chrono.csv")
      ),
      NULL
    )

    if (sport == "cross-country" && identical(race_type, "Mixed_Relay")) {
      men_path <- path.expand(file.path(relay_base, "men_relay_chrono.csv"))
      ladies_path <- path.expand(file.path(relay_base, "ladies_relay_chrono.csv"))
      chrono_list <- list()

      if (file.exists(men_path)) {
        men_chrono <- read.csv(men_path, stringsAsFactors = FALSE)
        men_chrono$Sex <- if ("Sex" %in% names(men_chrono)) men_chrono$Sex else "M"
        chrono_list <- c(chrono_list, list(men_chrono))
      }
      if (file.exists(ladies_path)) {
        ladies_chrono <- read.csv(ladies_path, stringsAsFactors = FALSE)
        ladies_chrono$Sex <- if ("Sex" %in% names(ladies_chrono)) ladies_chrono$Sex else "L"
        chrono_list <- c(chrono_list, list(ladies_chrono))
      }

      if (length(chrono_list) == 0) {
        stop("Chrono files not found for cross-country Mixed_Relay")
      }

      chrono <- bind_rows(chrono_list)
      if (!"RaceType" %in% names(chrono) && "Distance" %in% names(chrono)) {
        chrono$RaceType <- dplyr::case_when(
          chrono$Distance == "Rel" ~ "Relay",
          chrono$Distance == "Ts" ~ "Team Sprint",
          TRUE ~ as.character(chrono$Distance)
        )
      }
      if (!"ID" %in% names(chrono) && "Nation" %in% names(chrono)) {
        chrono$ID <- chrono$Nation
      }
      if ("Date" %in% names(chrono)) {
        chrono$Date <- as.Date(chrono$Date)
      }
      if (!"points" %in% names(chrono)) {
        wc_points <- c(100, 80, 60, 50, 45, 40, 36, 32, 29, 26,
                       24, 22, 20, 18, 16, 15, 14, 13, 12, 11,
                       10, 9, 8, 7, 6, 5, 4, 3, 2, 1)
        chrono$points <- sapply(chrono$Place, function(p) {
          if (is.na(p) || p < 1 || p > 30) return(0)
          wc_points[p]
        })
      }
      return(chrono)
    }

    if (is.null(team_file)) {
      stop(paste("No team chrono mapping found for", sport, race_type))
    }

    file_path <- path.expand(file.path(relay_base, team_file))
  } else {
    # Build file path
    file_name <- paste0(gender, "_chrono_elevation.csv")
    file_path <- file.path("~/ski/elo/python", sport_dir, "polars/excel365", file_name)

    if (!file.exists(file_path)) {
      # Try without _elevation suffix
      file_name <- paste0(gender, "_chrono.csv")
      file_path <- file.path("~/ski/elo/python", sport_dir, "polars/excel365", file_name)
    }
  }

  if (!file.exists(file_path)) {
    stop(paste("Chrono file not found:", file_path))
  }

  chrono <- read.csv(file_path, stringsAsFactors = FALSE)

  if (!"RaceType" %in% names(chrono) && "Distance" %in% names(chrono)) {
    chrono$RaceType <- dplyr::case_when(
      chrono$Distance == "Rel" ~ "Relay",
      chrono$Distance == "Ts" ~ "Team Sprint",
      TRUE ~ as.character(chrono$Distance)
    )
  }

  if (!"ID" %in% names(chrono) && "Nation" %in% names(chrono)) {
    chrono$ID <- chrono$Nation
  }

  # Standardize Date column
  if ("Date" %in% names(chrono)) {
    chrono$Date <- as.Date(chrono$Date)
  }

  # Ensure points column exists
  if (!"points" %in% names(chrono)) {
    # Create points from Place using standard WC points system
    wc_points <- c(100, 80, 60, 50, 45, 40, 36, 32, 29, 26,
                   24, 22, 20, 18, 16, 15, 14, 13, 12, 11,
                   10, 9, 8, 7, 6, 5, 4, 3, 2, 1)
    chrono$points <- sapply(chrono$Place, function(p) {
      if (is.na(p) || p < 1 || p > 30) return(0)
      wc_points[p]
    })
  }

  return(chrono)
}

#' Get calibration races for a sport
#'
#' @param sport Sport name
#' @param chrono_data Chrono data (to filter to valid races)
#' @param season_range Vector of seasons to include
#' @param race_type Optional race type filter
#' @param min_field_size Minimum number of competitors
#' @return Data frame of races suitable for calibration
get_calibration_races <- function(sport, chrono_data,
                                   season_range = NULL,
                                   race_type = NULL,
                                   min_field_size = NULL, retained_rosters = NULL) {
  if (is.null(retained_rosters) || !all(c("event_id", "Date", "Sex", "Season") %in% names(retained_rosters))) {
    backtest_contract_stop("Calibration event eligibility requires retained roster metadata, including Season")
  }
  selected_ids <- character()
  for (event in unique(as.character(retained_rosters$event_id))) {
    field <- retained_rosters[as.character(retained_rosters$event_id) == event, , drop = FALSE]
    resolved <- resolve_evaluation_event_route(field, sport, race_type)
    retained_race_field(field[1, , drop = FALSE], field, team = resolved$team)
    if (resolved$selected) selected_ids <- c(selected_ids, event)
  }
  retained_rosters <- retained_rosters[as.character(retained_rosters$event_id) %in% selected_ids, , drop = FALSE]
  retained_rosters$Place <- NULL
  if (is.null(season_range)) {
    current_season <- lubridate::year(Sys.Date())
    season_range <- (current_season - 7):current_season
  }

  if (is.null(min_field_size)) {
    race_types <- get_sport_race_types(sport)
    race_type_info <- if (!is.null(race_type) && race_type %in% names(race_types)) race_types[[race_type]] else NULL
    min_field_size <- if (isTRUE(race_type_info$is_team)) 6 else 20
  }

  if (!"event_id" %in% names(chrono_data)) backtest_contract_stop("Calibration races require explicit source-mapped event_id")

  # Filter out offseason/reset rows before grouping
  filtered_data <- retained_rosters %>%
    filter(Season %in% season_range)

  # Normalize schema differences across sports for grouping/filtering.
  if (!"Distance" %in% names(filtered_data) && "HillSize" %in% names(filtered_data)) {
    filtered_data$Distance <- as.character(filtered_data$HillSize)
  } else if (!"Distance" %in% names(filtered_data)) {
    filtered_data$Distance <- rep(NA_character_, nrow(filtered_data))
  }
  if (!"Technique" %in% names(filtered_data)) {
    filtered_data$Technique <- rep(NA_character_, nrow(filtered_data))
  }
  if (!"Hill" %in% names(filtered_data) && "HillSize" %in% names(filtered_data)) {
    filtered_data$Hill <- dplyr::case_when(
      filtered_data$HillSize >= 185 ~ "Flying",
      filtered_data$HillSize >= 120 ~ "Large",
      filtered_data$HillSize >= 85 ~ "Normal",
      TRUE ~ "Other"
    )
  }
  if (!"MS" %in% names(filtered_data) && "MassStart" %in% names(filtered_data)) {
    filtered_data$MS <- filtered_data$MassStart
  }

  # Exclude offseason rows: Event = "Offseason", Distance = "0", Place = 0
  if ("Event" %in% names(filtered_data)) {
    filtered_data <- filtered_data %>% filter(Event != "Offseason")
  }
  if ("Place" %in% names(filtered_data)) {
    filtered_data <- filtered_data %>% filter(Place > 0)
  }
  # Exclude reset rows only if Distance exists for this sport.
  if ("Distance" %in% names(filtered_data)) {
    filtered_data <- filtered_data %>% filter(!is.na(Distance), Distance != "0")
  }

  # Sport-specific grouping columns.
  group_cols <- switch(
    sport,
    "cross-country" = c("Date", "Sex", "Distance", "Technique", "City", "MS"),
    "alpine" = c("Date", "Sex", "Distance", "City"),
    "biathlon" = c("Date", "Sex", "RaceType", "Distance", "City", "MassStart"),
    "nordic-combined" = c("Date", "Sex", "RaceType", "Distance", "City", "MassStart"),
    "skijump" = c("Date", "Sex", "Hill", "HillSize", "RaceType", "City", "TeamEvent"),
    c("Date", "Sex", "Distance", "Technique", "City")
  )
  group_cols <- unique(c("event_id", intersect(group_cols, names(filtered_data))))

  races <- filtered_data %>%
    group_by(across(all_of(group_cols))) %>%
    summarise(
      n_competitors = n(),
      .groups = "drop"
    ) %>%
    filter(n_competitors >= min_field_size)

  # Route selection already used the same resolver as early preflight. Do not
  # re-select events through overlapping source predicates or legacy aliases.
  return(races)
}

# =============================================================================
# CONVENIENCE WRAPPERS
# =============================================================================

#' Quick evaluation of default parameters on a sport
#'
#' @param sport Sport name
#' @param gender "men" or "ladies"
#' @param n_races Number of races to sample (NULL = all)
#' @return Metrics list
quick_evaluate_defaults <- function(sport, gender = "men", n_races = 50, evaluation_context = NULL) {
  validate_evaluation_context(evaluation_context, sport, NULL)
  # Load data
  chrono <- load_chrono_data(sport, gender)

  # Get calibration races
  races <- evaluation_stage_races(sport, chrono, NULL, evaluation_context, "selection")

  # Sample if too many
  if (!is.null(n_races) && nrow(races) > n_races) {
    races <- races[sample(nrow(races), n_races), ]
  }

  # Default parameters
  default_params <- list(
    decay_lambda = 0.002,
    sd_scale_factor = 0.77,
    sd_min = 4,
    sd_max = 16,
    n_history_required = 10,
    gam_fill_weight_factor = 0.25
  )

  # Evaluate
  cat(sprintf("Evaluating %d races for %s %s...\n", nrow(races), gender, sport))
  metrics <- evaluate_params(default_params, races, chrono, n_simulations = 200,
    sport = sport, gender = gender, evaluation_context = evaluation_context)

  cat(sprintf("Results: %s\n", format_metrics(metrics)))

  return(metrics)
}

cat("backtest-engine.R loaded successfully\n")


# Explicit causal backtest contracts; no result-derived roster fallback.
backtest_contract_stop <- function(...) {
  stop(structure(list(message = paste0(...), call = NULL),
    class = c("backtest_contract_error", "error", "condition")))
}

backtest_event_id <- function(race_info) {
  if (!"event_id" %in% names(race_info) || nrow(race_info) != 1L ||
      is.na(race_info$event_id) || !nzchar(as.character(race_info$event_id))) {
    backtest_contract_stop("Explicit authoritative event_id required on one race_info row")
  }
  as.character(race_info$event_id)
}

validated_member_ids <- function(values) {
  ids <- canonical_backtest_ids(values, "team member ID")
  if (anyDuplicated(ids)) backtest_contract_stop("Empty/malformed/duplicate ordered team member ID")
  ids
}

normalize_history_identity <- function(history) {
  if (!"ID" %in% names(history)) backtest_contract_stop("History requires explicit canonical ID")
  if (!nrow(history)) { history$ID <- character(); return(history) }
  history$ID <- canonical_backtest_ids(history$ID, "history athlete ID", allow_empty = TRUE)
  history
}

backtest_utc_time <- function(x) {
  x <- sub("[+]00:00$", "Z", as.character(x))
  if (anyNA(x) || any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}([.][0-9]+)?Z$", x))) {
    backtest_contract_stop("Explicit UTC timestamp required (normalize offsets to Z)")
  }
  parsed <- as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  if (anyNA(parsed)) backtest_contract_stop("Invalid UTC timestamp")
  parsed
}

causal_history_prefix <- function(history, race_date, information_cutoff_at = NULL) {
  if (is.null(history) || !"Date" %in% names(history)) backtest_contract_stop("History requires Date")
  dates <- as.Date(history$Date)
  if (anyNA(dates)) backtest_contract_stop("Invalid history Date")
  keep <- dates < as.Date(race_date)
  cutoff <- as.POSIXct(as.Date(race_date), tz = "UTC")
  if (!is.null(information_cutoff_at)) cutoff <- min(cutoff, backtest_utc_time(information_cutoff_at))
  # Event time and source-observation time are independent requirements. A
  # predated source timestamp cannot make an event after the cutoff historical.
  keep <- keep & dates <= as.Date(cutoff, tz = "UTC")
  if ("available_at" %in% names(history) && any(keep)) {
    available <- backtest_utc_time(history$available_at[keep])
    if (any(as.Date(available, tz = "UTC") < dates[keep])) {
      backtest_contract_stop("Historical result availability predates its event Date")
    }
    # Even a prior-dated result fetched later is unavailable to the earlier prefix.
    keep[which(keep)] <- available < cutoff
  } else if (!"available_at" %in% names(history)) {
    # A date alone cannot establish intraday availability before an earlier cutoff.
    keep <- keep & dates < as.Date(cutoff, tz = "UTC")
  }
  history[keep, , drop = FALSE]
}

retained_race_field <- function(race_info, retained_rosters, team = FALSE) {
  event <- backtest_event_id(race_info)
  required <- c("event_id", "athlete_id", "source_athlete_id", "source_namespace",
    "source_event_id", "stage", "target", "Date", "Sex", "observed_at",
    "information_cutoff_at", "source_sha256", "event_scope_sha256", "roster_sha256",
    "retention_receipt_id", "retention_verified")
  if (is.null(retained_rosters) || !all(required %in% names(retained_rosters))) {
    backtest_contract_stop("Retained pre-race roster evidence required; cannot reconstruct field from results")
  }
  field <- retained_rosters[as.character(retained_rosters$event_id) == event, , drop = FALSE]
  if (!nrow(field)) backtest_contract_stop("No retained roster for event ", event)
  field$athlete_id <- canonical_backtest_ids(field$athlete_id, "roster canonical athlete ID")
  field$source_athlete_id <- canonical_backtest_ids(field$source_athlete_id, "roster source athlete ID")
  if (anyNA(field[, required]) || any(!nzchar(as.character(field$athlete_id))) ||
      anyDuplicated(as.character(field$athlete_id)) || any(!field$retention_verified %in% TRUE)) {
    backtest_contract_stop("Invalid/duplicate roster identity or unverified retention receipt")
  }
  for (col in c("source_sha256", "event_scope_sha256", "roster_sha256")) {
    if (any(!grepl("^[0-9a-f]{64}$", field[[col]]))) backtest_contract_stop("Invalid roster digest: ", col)
  }
  for (col in setdiff(required, c("athlete_id", "source_athlete_id"))) {
    if (length(unique(field[[col]])) != 1L) backtest_contract_stop("Inconsistent event roster metadata: ", col)
  }
  if (any(!nzchar(field$source_athlete_id)) || anyDuplicated(field$source_athlete_id) ||
      any(!nzchar(field$retention_receipt_id)) || field$stage[1] != "final") {
    backtest_contract_stop("Missing source identity/receipt or non-final stage")
  }
  if (any(as.Date(field$Date) != as.Date(race_info$Date)) ||
      any(as.character(field$Sex) != as.character(race_info$Sex))) backtest_contract_stop("Roster event/date/sex mismatch")
  for (col in intersect(c("source_namespace", "source_event_id", "stage", "target"), names(race_info))) {
    if (any(as.character(field[[col]]) != as.character(race_info[[col]]))) backtest_contract_stop("Roster source/stage mismatch")
  }
  cutoff <- backtest_utc_time(field$information_cutoff_at)
  observed <- backtest_utc_time(field$observed_at)
  if (any(observed > cutoff)) backtest_contract_stop("Roster observed after frozen cutoff")
  day_start <- as.POSIXct(as.Date(race_info$Date), tz = "UTC")
  if (any(cutoff >= day_start)) {
    same_day_required <- c("actual_start_at", "actual_start_verified", "actual_start_evidence_sha256", "schedule_evidence_sha256")
    if (!all(same_day_required %in% names(field)) || anyNA(field[, same_day_required]) ||
        any(!field$actual_start_verified %in% TRUE) ||
        any(!grepl("^[0-9a-f]{64}$", field$actual_start_evidence_sha256)) ||
        any(!grepl("^[0-9a-f]{64}$", field$schedule_evidence_sha256))) {
      backtest_contract_stop("Same-day cutoff requires separately verified actual-start and schedule evidence")
    }
    if (any(cutoff >= backtest_utc_time(field$actual_start_at))) backtest_contract_stop("Cutoff is not before verified actual start")
  }
  field$ID <- field$athlete_id
  # Labels and post-race ratings must not become current-event features.
  field$Place <- NULL
  field$points <- NULL
  field$Points <- NULL
  if (team) {
    if (!"membership_source_sha256" %in% names(field) ||
        anyNA(field$membership_source_sha256) || any(!grepl("^[0-9a-f]{64}$", field$membership_source_sha256))) {
      backtest_contract_stop("Retained ordered team membership evidence required")
    }
    if (!"MemberIDs" %in% names(field) && !length(grep("^Member_[0-9]+_ID$", names(field)))) {
      backtest_contract_stop("Retained team member/leg ordering required")
    }
    # Validate each lineup before any fallback/imputation. Both training and
    # inference call this gate; IDs stay opaque, ordered canonical strings.
    invisible(lapply(seq_len(nrow(field)), function(i) extract_member_ids_backtest(field[i, , drop = FALSE])))
    field <- ensure_team_pelo_columns_backtest(field)
    if (length(grep("^Avg_.*Pelo", names(field)))) {
      if (!all(c("feature_available_at", "feature_snapshot_sha256") %in% names(field)) ||
          any(backtest_utc_time(field$feature_available_at) > cutoff) ||
          anyNA(field$feature_snapshot_sha256) || any(!grepl("^[0-9a-f]{64}$", field$feature_snapshot_sha256))) {
        backtest_contract_stop("Team rating features require retained pre-cutoff feature evidence")
      }
    }
    field <- calculate_team_percentage_columns_backtest(field)
  }
  field
}

field_actuals <- function(field, outcomes) {
  field$athlete_id <- canonical_backtest_ids(field$athlete_id, "roster canonical athlete ID")
  outcomes$athlete_id <- canonical_backtest_ids(outcomes$athlete_id, "outcome athlete ID", allow_empty = TRUE)
  # Preserve every forecast entrant; outcome absence is UNKNOWN, not DNS/DNF/DSQ.
  out <- merge(field[, c("event_id", "athlete_id"), drop = FALSE], outcomes,
    by = c("event_id", "athlete_id"), all.x = TRUE, sort = FALSE)
  out <- out[match(field$athlete_id, out$athlete_id), , drop = FALSE]
  out$Status[is.na(out$Status)] <- "UNKNOWN"
  # Keep unforecast official outcomes for coverage checks in metric_actuals_join.
  attr(out, "unforecast_outcomes") <- outcomes[!outcomes$athlete_id %in% field$athlete_id, , drop = FALSE]
  out
}

validate_backtest_prediction_field <- function(predictions, field) {
  if ("athlete_id" %in% names(predictions)) predictions$athlete_id <- canonical_backtest_ids(predictions$athlete_id, "forecast athlete ID", allow_empty = TRUE)
  field$athlete_id <- canonical_backtest_ids(field$athlete_id, "roster canonical athlete ID")
  if (!"athlete_id" %in% names(predictions) || nrow(predictions) != nrow(field) ||
      anyNA(predictions$athlete_id) || anyDuplicated(as.character(predictions$athlete_id)) ||
      !setequal(as.character(predictions$athlete_id), as.character(field$athlete_id))) {
    backtest_contract_stop("Forecast output does not preserve the complete locked roster")
  }
  invisible(TRUE)
}

# Shared event routing. Canonical keys define exact execution cohorts; the
# registry's source predicates check evidence, not a second selection authority.
normalize_evaluation_route_metadata <- function(rows) {
  if (!"Distance" %in% names(rows) && "HillSize" %in% names(rows)) rows$Distance <- as.character(rows$HillSize)
  if (!"Hill" %in% names(rows) && "HillSize" %in% names(rows)) {
    rows$Hill <- ifelse(rows$HillSize >= 185, "Flying", ifelse(rows$HillSize >= 120, "Large", ifelse(rows$HillSize >= 85, "Normal", "Other")))
  }
  if (!"MS" %in% names(rows) && "MassStart" %in% names(rows)) rows$MS <- rows$MassStart
  rows
}

# Evaluate the registry expression with a distinct absent-field value. Inserting
# ordinary NA is insufficient: is.na(absent) and absent %in% values must remain
# unknown, while TRUE | unknown and FALSE & unknown are decisive.
evaluation_source_route_match <- function(row, route_info) {
  predicate <- route_info$filter
  unknown <- function() list(known = FALSE, value = NA)
  known <- function(value) list(known = TRUE, value = value)
  truth <- function(x) {
    if (!x$known) return(NA)
    if (!is.logical(x$value) || length(x$value) != 1L) backtest_contract_stop("Registry predicate operand must be scalar logical")
    x$value
  }
  visit <- function(expr) {
    if (is.atomic(expr) || is.null(expr)) return(known(expr))
    if (!is.call(expr)) backtest_contract_stop("Unsupported registry predicate symbol")
    op <- as.character(expr[[1]])
    if (op == "$" && is.symbol(expr[[2]]) && as.character(expr[[2]]) %in% names(formals(predicate))) {
      col <- as.character(expr[[3]])
      return(if (col %in% names(row)) known(row[[col]]) else unknown())
    }
    args <- lapply(as.list(expr)[-1L], visit)
    if (op == "(") return(args[[1]])
    if (op %in% c("|", "&")) {
      values <- vapply(args, truth, logical(1))
      if (length(values) != 2L) backtest_contract_stop("Binary registry predicate required")
      value <- if (op == "|") values[1] | values[2] else values[1] & values[2]
      if (is.na(value) && any(!vapply(args, function(x) x$known, logical(1)))) return(unknown())
      return(known(value))
    }
    if (!op %in% c("!", "is.na", "%in%", "==", "!=", ">", "<", ">=", "<=", "c")) {
      backtest_contract_stop("Unsupported registry predicate operation: ", op)
    }
    if (any(!vapply(args, function(x) x$known, logical(1)))) return(unknown())
    known(do.call(op, lapply(args, function(x) x$value)))
  }
  result <- tryCatch(visit(body(predicate)), backtest_contract_error = function(e) stop(e),
    error = function(e) backtest_contract_stop("Invalid retained route metadata: ", conditionMessage(e)))
  truth(result)
}

resolve_evaluation_event_route <- function(field, sport = NULL, race_type = NULL) {
  field <- normalize_evaluation_route_metadata(field)
  types <- if (is.null(sport)) NULL else get_sport_race_types(sport)
  if (!is.null(race_type) && (length(race_type) != 1L || is.na(race_type) || !race_type %in% names(types))) {
    backtest_contract_stop("Preflight requires a known sport and canonical race_type")
  }
  columns <- unique(c("event_mode", "race_type", unlist(lapply(types, function(x) setdiff(all.vars(body(x$filter)), names(formals(x$filter)))))))
  for (col in intersect(columns, names(field))) {
    if (length(unique(field[[col]])) != 1L) backtest_contract_stop("Inconsistent retained event routing metadata: ", col)
  }
  row <- field[1, , drop = FALSE]
  declared <- if ("event_mode" %in% names(row)) as.character(row$event_mode) else NULL
  if (!is.null(declared) && (length(declared) != 1L || is.na(declared) || !declared %in% c("individual", "team"))) {
    backtest_contract_stop("Invalid roster event_mode")
  }
  canonical <- if ("race_type" %in% names(row)) as.character(row$race_type) else NULL
  if (!is.null(canonical) && (length(canonical) != 1L || is.na(canonical) || !canonical %in% names(types))) {
    backtest_contract_stop("Unknown canonical event race_type")
  }
  route <- if (!is.null(canonical)) canonical else race_type
  mode <- if (!is.null(canonical)) {
    if (isTRUE(types[[canonical]]$is_team)) "team" else "individual"
  } else if (!is.null(declared)) declared else if (!is.null(route)) {
    if (isTRUE(types[[route]]$is_team)) "team" else "individual"
  } else NULL
  if (is.null(mode)) backtest_contract_stop("Default/mixed preflight requires per-event event_mode or canonical race_type")
  if (!is.null(declared) && !identical(mode, declared)) backtest_contract_stop("Roster event_mode contradicts execution route")
  # Team predicates identify event families even where individual predicates
  # overlap (e.g. relay leg distances or individual hill-size predicates).
  team_types <- Filter(function(x) isTRUE(x$is_team), types)
  source_team <- lapply(team_types, function(x) evaluation_source_route_match(row, x))
  known_team <- any(vapply(source_team, isTRUE, logical(1)))
  known_individual <- all(vapply(source_team, function(x) identical(x, FALSE), logical(1)))
  if ((known_team && mode != "team") || (known_individual && mode != "individual")) {
    backtest_contract_stop("Retained source event family contradicts declared execution mode")
  }
  if (!is.null(canonical) && identical(evaluation_source_route_match(row, types[[canonical]]), FALSE)) {
    backtest_contract_stop("Canonical event race_type contradicts retained source metadata")
  }
  # Default is the individual comparator. Teams use their explicit method; a
  # mixed context remains valid, with separate exact canonical cohorts.
  selected <- if (is.null(race_type)) mode == "individual" else if (!is.null(canonical)) {
    identical(canonical, race_type)
  } else if (mode != if (isTRUE(types[[race_type]]$is_team)) "team" else "individual") {
    FALSE
  } else {
    !identical(evaluation_source_route_match(row, types[[race_type]]), FALSE)
  }
  if (selected && !is.null(types)) {
    target_match <- if (!is.null(route)) evaluation_source_route_match(row, types[[route]]) else {
      individual_types <- Filter(function(x) !isTRUE(x$is_team), types)
      any(vapply(individual_types, function(x) isTRUE(evaluation_source_route_match(row, x)), logical(1)))
    }
    if (!isTRUE(target_match) || (mode == "team" && !known_team) || (mode == "individual" && !known_individual)) {
      backtest_contract_stop("Insufficient retained source evidence for evaluated execution route")
    }
  }
  list(team = mode == "team", selected = selected, canonical = canonical, mode = mode)
}

evaluation_roster_is_team <- function(row, sport = NULL, race_type = NULL) {
  resolve_evaluation_event_route(row, sport, race_type)$team
}

validate_evaluation_context <- function(context, sport = NULL, race_type = NULL) {
  fields <- c("train_end", "selection_start", "selection_end", "calibration_start",
    "calibration_end", "test_start", "test_end", "rosters", "rating_state_provenance")
  if (is.null(context) || !all(fields %in% names(context))) {
    backtest_contract_stop("Explicit chronological train/selection/calibration/test context and rosters required")
  }
  dates <- vapply(setdiff(fields, c("rosters", "rating_state_provenance")), function(col) {
    value <- as.Date(context[[col]])
    if (length(value) != 1L || is.na(value)) backtest_contract_stop("Invalid evaluation window: ", col)
    as.numeric(value)
  }, numeric(1))
  if (!(dates[1] < dates[2] && dates[2] <= dates[3] && dates[3] < dates[4] &&
        dates[4] <= dates[5] && dates[5] < dates[6] && dates[6] <= dates[7])) {
    backtest_contract_stop("Training, selection, calibration and test windows overlap or are unordered")
  }
  if (!is.data.frame(context$rosters) || !nrow(context$rosters)) backtest_contract_stop("Retained rosters cannot be empty")
  # Preflight the same evidence gate used at inference before callers load data,
  # start workers, or create logs. These are reviewed caller attestations, not
  # authentication of receipts or proof of rating chronology.
  if (!"event_id" %in% names(context$rosters) || anyNA(context$rosters$event_id)) {
    backtest_contract_stop("Retained rosters require explicit event identity")
  }
  selected_events <- 0L
  for (event in unique(as.character(context$rosters$event_id))) {
    row <- context$rosters[as.character(context$rosters$event_id) == event, , drop = FALSE][1, , drop = FALSE]
    mode_cols <- intersect(c("event_mode", "race_type"), names(context$rosters))
    event_rows <- context$rosters[as.character(context$rosters$event_id) == event, , drop = FALSE]
    for (col in mode_cols) if (anyNA(event_rows[[col]]) || length(unique(event_rows[[col]])) != 1L) {
      backtest_contract_stop("Inconsistent event roster mode: ", col)
    }
    resolved <- resolve_evaluation_event_route(event_rows, sport, race_type)
    retained_race_field(row, context$rosters, team = resolved$team)
    selected_events <- selected_events + as.integer(resolved$selected)
  }
  if (!is.null(race_type) && selected_events == 0L) backtest_contract_stop("No retained events agree with explicit execution route")
  provenance <- context$rating_state_provenance
  if (!is.list(provenance) || is.null(provenance$status) ||
      !provenance$status %in% c("supplied_historical_uncertified", "prefix_verified")) {
    backtest_contract_stop("Declare supplied historical versus causally prefix-generated rating state")
  }
  if (provenance$status == "prefix_verified" &&
      (is.null(provenance$receipt_sha256) || !grepl("^[0-9a-f]{64}$", provenance$receipt_sha256) ||
       !isTRUE(provenance$independently_reviewed))) {
    backtest_contract_stop("Prefix rating/K chronology requires a separately reviewed receipt; row cutoffs do not prove it")
  }
  invisible(TRUE)
}

evaluation_stage_races <- function(sport, chrono, race_type, evaluation_context, stage) {
  validate_evaluation_context(evaluation_context, sport, race_type)
  if (!stage %in% c("selection", "calibration", "test")) backtest_contract_stop("Unknown evaluation stage")
  races <- get_calibration_races(sport, chrono, season_range = unique(evaluation_context$rosters$Season),
    race_type = race_type, retained_rosters = evaluation_context$rosters)
  if (!all(c("Date", "event_id") %in% names(races))) backtest_contract_stop("Evaluation races need event_id and Date")
  if (anyNA(races$event_id) || anyDuplicated(as.character(races$event_id))) backtest_contract_stop("Ambiguous/duplicate evaluation event_id")
  dates <- as.Date(races$Date)
  if (anyNA(dates)) backtest_contract_stop("Invalid evaluation event Date")
  races <- races[dates >= as.Date(evaluation_context[[paste0(stage, "_start")]]) &
    dates <= as.Date(evaluation_context[[paste0(stage, "_end")]]), , drop = FALSE]
  if (!nrow(races)) backtest_contract_stop("No eligible races in explicit ", stage, " window")
  # Validate every selected field before searching, including when model errors are caught.
  for (i in seq_len(nrow(races))) {
    row <- evaluation_context$rosters[as.character(evaluation_context$rosters$event_id) == as.character(races$event_id[i]), , drop = FALSE][1, , drop = FALSE]
    retained_race_field(races[i, , drop = FALSE], evaluation_context$rosters,
      team = evaluation_roster_is_team(row, sport, race_type))
  }
  races[order(as.Date(races$Date), as.character(races$event_id)), , drop = FALSE]
}
