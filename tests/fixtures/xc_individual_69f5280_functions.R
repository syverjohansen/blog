# Verbatim function bodies from blog69f5280ec98158032344778631501adb249094b4. No top-level runtime.
get_points <- function(place, points_list = wc_points) {
  if (is.na(place) || place < 1 || place > length(points_list)) {
    return(0)
  } else {
    return(points_list[place])
  }
}


build_athlete_distribution <- function(athlete_id, race_type_key, chrono_data,
                                        gam_prediction, gam_residual_sd,
                                        n_history = N_HISTORY_REQUIRED,
                                        n_gam_samples = N_GAM_SAMPLES,
                                        gam_fill_weight_factor = GAM_FILL_WEIGHT_FACTOR,
                                        decay_lambda = DECAY_LAMBDA,
                                        reference_date = NULL,
                                        today_race = NULL,
                                        min_samples_for_adjustment = 3) {

  # Define race filter
  race_filter <- switch(race_type_key,
    "Sprint_C" = quote(Distance == "Sprint" & Technique == "C"),
    "Sprint_F" = quote(Distance == "Sprint" & Technique == "F"),
    "Distance_C_Ind" = quote(Distance != "Sprint" & Technique == "C" & MS == 0),
    "Distance_C_Ms" = quote(Distance != "Sprint" & Technique == "C" & MS == 1),
    "Distance_F_Ind" = quote(Distance != "Sprint" & Technique == "F" & MS == 0),
    "Distance_F_Ms" = quote(Distance != "Sprint" & Technique == "F" & MS == 1),
    "Distance_Ind" = quote(Distance != "Sprint" & MS == 0),
    "Distance_Ms" = quote(Distance != "Sprint" & MS == 1),
    quote(TRUE)
  )

  # Get athlete's historical results (most recent first)
  athlete_history <- chrono_data %>%
    filter(ID == athlete_id, City != "Summer", City != "Tour De Ski", eval(race_filter)) %>%
    arrange(desc(Date)) %>%
    head(n_history)

  n_actual_races <- nrow(athlete_history)

  all_points <- c()
  all_weights <- c()
  history_points <- c()
  history_weights <- c()

  # Part 1: Historical races with exponential decay weighting
  if (n_actual_races > 0) {
    history_points <- sapply(athlete_history$Place, function(p) get_points(p, wc_points))

    if (is.null(reference_date)) {
      reference_date <- max(chrono_data$Date, na.rm = TRUE)
    }

    days_ago <- as.numeric(reference_date - athlete_history$Date)
    history_weights <- exp(-decay_lambda * days_ago)

    all_points <- c(all_points, history_points)
    all_weights <- c(all_weights, history_weights)
  }

  # Part 2: GAM fill for missing history
  n_missing_history <- n_history - n_actual_races

  if (n_missing_history > 0) {
    gam_fill_points <- rnorm(n_missing_history, mean = gam_prediction, sd = gam_residual_sd)
    gam_fill_points <- pmax(0, pmin(100, gam_fill_points))

    if (n_actual_races > 0) {
      median_weight <- median(all_weights) * gam_fill_weight_factor
    } else {
      median_weight <- exp(-decay_lambda * 365) * gam_fill_weight_factor
    }
    gam_fill_weights <- rep(median_weight, n_missing_history)

    all_points <- c(all_points, gam_fill_points)
    all_weights <- c(all_weights, gam_fill_weights)
  }

  # Part 3: GAM samples spanning variance
  if (n_gam_samples > 0) {
    total_history_weight <- sum(all_weights)
    gam_sample_weight <- total_history_weight / n_gam_samples

    gam_samples <- rnorm(n_gam_samples, mean = gam_prediction, sd = gam_residual_sd)
    gam_samples <- pmax(0, pmin(100, gam_samples))

    gam_sample_weights <- rep(gam_sample_weight, n_gam_samples)

    all_points <- c(all_points, gam_samples)
    all_weights <- c(all_weights, gam_sample_weights)
  }

  # Calculate base distribution parameters (before adjustments)
  weighted_mean <- weighted.mean(all_points, all_weights, na.rm = TRUE)
  weighted_var <- sum(all_weights * (all_points - weighted_mean)^2) / sum(all_weights)
  weighted_sd <- sqrt(weighted_var)
  weighted_sd <- max(weighted_sd, 5)

  # ============================================================================
  # CONDITION-SPECIFIC ADJUSTMENTS
  # Calculate using same decay-weighted approach on historical races only
  # Adjustment = condition_weighted_mean - overall_weighted_mean (from history)
  # ============================================================================

  adjustment <- 0
  altitude_adj <- 0
  period_adj <- 0

  # Only calculate adjustments if we have enough historical races AND today_race info
  if (n_actual_races >= 2 * min_samples_for_adjustment && !is.null(today_race)) {

    # Calculate overall weighted mean from HISTORY ONLY (not GAM fill)
    history_weighted_mean <- weighted.mean(history_points, history_weights, na.rm = TRUE)

    # Get today's race conditions
    today_altitude_cat <- if (!is.null(today_race$Elevation) && !is.na(today_race$Elevation)) {
      ifelse(today_race$Elevation >= 1300, 1, 0)
    } else 0

    today_period <- if (!is.null(today_race$Period) && !is.na(today_race$Period)) {
      today_race$Period
    } else 3

    # --- ALTITUDE ADJUSTMENT ---
    if ("AltitudeCategory" %in% names(athlete_history)) {
      high_idx <- athlete_history$AltitudeCategory == 1
      low_idx <- athlete_history$AltitudeCategory == 0

      if (sum(high_idx) >= min_samples_for_adjustment && sum(low_idx) >= min_samples_for_adjustment) {
        high_points <- history_points[high_idx]
        high_weights <- history_weights[high_idx]
        low_points <- history_points[low_idx]
        low_weights <- history_weights[low_idx]

        # T-test on points
        t_result <- tryCatch({
          t.test(high_points, low_points)
        }, error = function(e) NULL)

        if (!is.null(t_result) && !is.na(t_result$p.value) && t_result$p.value < 0.05) {
          high_wmean <- weighted.mean(high_points, high_weights, na.rm = TRUE)
          low_wmean <- weighted.mean(low_points, low_weights, na.rm = TRUE)

          if (today_altitude_cat == 1) {
            altitude_adj <- high_wmean - history_weighted_mean
          } else {
            altitude_adj <- low_wmean - history_weighted_mean
          }
        }
      }
    }

    # --- PERIOD ADJUSTMENT ---
    if ("Period" %in% names(athlete_history)) {
      same_idx <- athlete_history$Period == today_period
      diff_idx <- athlete_history$Period != today_period

      if (sum(same_idx) >= min_samples_for_adjustment && sum(diff_idx) >= min_samples_for_adjustment) {
        same_points <- history_points[same_idx]
        same_weights <- history_weights[same_idx]
        diff_points <- history_points[diff_idx]

        # T-test on points
        t_result <- tryCatch({
          t.test(same_points, diff_points)
        }, error = function(e) NULL)

        if (!is.null(t_result) && !is.na(t_result$p.value) && t_result$p.value < 0.05) {
          same_wmean <- weighted.mean(same_points, same_weights, na.rm = TRUE)
          period_adj <- same_wmean - history_weighted_mean
        }
      }
    }

    # Note: MS adjustment removed - race type filters now separate mass start from individual
    # races, so athlete history is already filtered to the appropriate race format.
    # This eliminates the need for a post-hoc adjustment.

    # Total adjustment (sum of condition effects)
    adjustment <- altitude_adj + period_adj
  }

  # Apply adjustment to the weighted mean
  adjusted_mean <- weighted_mean + adjustment

  # Ensure adjusted mean stays in reasonable bounds (0-100 points)
  adjusted_mean <- pmax(0, pmin(100, adjusted_mean))

  # Handle invalid distributions - use GAM prediction as fallback
  if (is.na(adjusted_mean) || is.na(weighted_sd)) {
    log_warn(paste("Invalid distribution for athlete:", athlete_id, "- using GAM fallback"))
    # Use GAM prediction as mean, and a reasonable default SD
    adjusted_mean <- if (!is.na(gam_prediction)) gam_prediction else 25
    weighted_sd <- if (!is.na(gam_residual_sd)) gam_residual_sd else 15
    adjustment <- 0
    altitude_adj <- 0
    period_adj <- 0
    weighted_mean <- adjusted_mean
  }

  return(list(
    athlete_id = athlete_id,
    mean = adjusted_mean,
    sd = weighted_sd,
    n_actual_races = n_actual_races,
    n_gam_fill = n_missing_history,
    adjustment = adjustment,
    altitude_adj = altitude_adj,
    period_adj = period_adj,
    unadjusted_mean = weighted_mean
  ))
}


simulate_race_positions <- function(athlete_distributions, n_simulations = N_SIMULATIONS,
                                     position_thresholds = POSITION_THRESHOLDS,
                                     sd_scale_factor = SD_SCALE_FACTOR,
                                     sd_min = SD_MIN, sd_max = SD_MAX,
                                     max_points = 100) {

  # Filter out invalid distributions (NA mean or sd)
  valid_distributions <- Filter(function(dist) {
    !is.null(dist) &&
    !is.null(dist$athlete_id) && !is.na(dist$athlete_id) &&
    !is.null(dist$mean) && !is.na(dist$mean) &&
    !is.null(dist$sd) && !is.na(dist$sd)
  }, athlete_distributions)

  if (length(valid_distributions) == 0) {
    log_error("No valid athlete distributions to simulate")
    return(data.frame())
  }

  if (length(valid_distributions) < length(athlete_distributions)) {
    log_info(paste("Filtered out", length(athlete_distributions) - length(valid_distributions),
                   "invalid distributions, keeping", length(valid_distributions), "valid"))
  }

  n_athletes <- length(valid_distributions)
  athlete_ids <- sapply(valid_distributions, function(x) x$athlete_id)

  # Extract means and sds as vectors for vectorized operations
  means <- sapply(valid_distributions, function(x) x$mean)
  sds <- sapply(valid_distributions, function(x) x$sd)

  # Safety check: ensure no NA values in means/sds after extraction
  valid_idx <- !is.na(means) & !is.na(sds) & sds > 0
  if (sum(valid_idx) < n_athletes) {
    log_warn(paste("Removing", n_athletes - sum(valid_idx), "additional athletes with NA mean/sd"))
    means <- means[valid_idx]
    sds <- sds[valid_idx]
    athlete_ids <- athlete_ids[valid_idx]
    valid_distributions <- valid_distributions[valid_idx]
    n_athletes <- length(athlete_ids)
  }

  # Final check: need at least 1 athlete
  if (n_athletes == 0) {
    log_error("No valid athletes remaining after NA filtering")
    return(data.frame())
  }

  # Apply SD scaling and bounds
  scaled_sds <- pmax(sd_min, pmin(sd_max, sds * sd_scale_factor))

  # Generate all simulations at once (n_athletes x n_simulations matrix)
  log_info(paste("Simulating", n_athletes, "athletes x", n_simulations, "simulations"))

  # Debug: check for any issues with vectors
  if (length(means) == 0 || length(scaled_sds) == 0) {
    log_error(paste("Empty vectors - means:", length(means), "sds:", length(scaled_sds)))
    return(data.frame())
  }

  # Check for infinite/NaN values
  if (any(!is.finite(means)) || any(!is.finite(scaled_sds))) {
    log_warn(paste("Non-finite values found - means:", sum(!is.finite(means)),
                   "sds:", sum(!is.finite(scaled_sds))))
    # Remove non-finite values
    finite_idx <- is.finite(means) & is.finite(scaled_sds)
    if (sum(finite_idx) == 0) {
      log_error("No finite values remaining")
      return(data.frame())
    }
    means <- means[finite_idx]
    scaled_sds <- scaled_sds[finite_idx]
    athlete_ids <- athlete_ids[finite_idx]
    valid_distributions <- valid_distributions[finite_idx]
    n_athletes <- length(athlete_ids)
    log_info(paste("After removing non-finite:", n_athletes, "athletes remaining"))
  }

  # Create simulation matrix with robust error handling
  log_info(paste("Creating matrix:", n_athletes, "x", n_simulations,
                 "| means:", length(means), "| sds:", length(scaled_sds)))

  # Generate random draws
  random_draws <- rnorm(n_athletes * n_simulations)

  # Create matrix
  all_sims <- matrix(random_draws, nrow = n_athletes, ncol = n_simulations)
  log_info(paste("Raw matrix created:", nrow(all_sims), "x", ncol(all_sims)))

  # Apply scaling - need to replicate vectors for proper matrix multiplication
  all_sims <- sweep(all_sims, 1, scaled_sds, "*")  # multiply each row by its SD
  all_sims <- sweep(all_sims, 1, means, "+")       # add each row's mean
  log_info(paste("After scaling:", nrow(all_sims), "x", ncol(all_sims)))

  # Check for NaN/Inf values
  nan_count <- sum(is.nan(all_sims))
  inf_count <- sum(is.infinite(all_sims))
  if (nan_count > 0 || inf_count > 0) {
    log_warn(paste("NaN:", nan_count, "Inf:", inf_count, "- replacing with bounds"))
    all_sims[is.nan(all_sims)] <- 50
    all_sims[is.infinite(all_sims) & all_sims > 0] <- max_points
    all_sims[is.infinite(all_sims) & all_sims < 0] <- 0
  }

  # Apply bounds (preserve matrix structure)
  all_sims[all_sims < 0] <- 0
  all_sims[all_sims > max_points] <- max_points

  # Final dimension check
  if (is.null(dim(all_sims)) || nrow(all_sims) == 0 || ncol(all_sims) == 0) {
    log_error(paste("Invalid matrix after processing:",
                    "dim=", paste(dim(all_sims), collapse="x"),
                    "class=", class(all_sims)))
    return(data.frame())
  }

  log_info(paste("Final matrix:", nrow(all_sims), "x", ncol(all_sims)))

  # Rank each simulation (column) - higher points = better = rank 1
  ranks_matrix <- apply(all_sims, 2, function(x) rank(-x, ties.method = "random"))

  # Count position achievements using vectorized rowSums
  position_counts <- matrix(0, nrow = n_athletes, ncol = length(position_thresholds))
  for (t_idx in seq_along(position_thresholds)) {
    threshold <- position_thresholds[t_idx]
    position_counts[, t_idx] <- rowSums(ranks_matrix <= threshold)
  }

  # Convert to probabilities
  position_probs <- position_counts / n_simulations

  # Build results dataframe
  results <- data.frame(
    athlete_id = athlete_ids,
    mean_points = means,
    sd_points = sds,
    simulation_sd = scaled_sds,
    unadjusted_mean = sapply(valid_distributions, function(x) x$unadjusted_mean),
    period_adjustment = sapply(valid_distributions, function(x) x$period_adj),
    altitude_adjustment = sapply(valid_distributions, function(x) x$altitude_adj),
    n_gam_fill = sapply(valid_distributions, function(x) x$n_gam_fill),
    n_actual_races = sapply(valid_distributions, function(x) x$n_actual_races),
    adjustment = sapply(valid_distributions, function(x) {
      if(!is.null(x$adjustment)) x$adjustment else 0
    }),
    stringsAsFactors = FALSE
  )

  # Add probability columns
  for (t_idx in seq_along(position_thresholds)) {
    col_name <- paste0("prob_top_", position_thresholds[t_idx])
    results[[col_name]] <- position_probs[, t_idx]
  }

  results <- results %>% arrange(desc(mean_points))
  return(results)
}
