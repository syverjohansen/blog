simulate_tds_standings <- function(distributions, n_simulations = N_SIMULATIONS,
                                    position_thresholds = POSITION_THRESHOLDS,
                                    max_points = 300, selection_sex = NULL) {

  # Admission is before draws; no silent removal of unsupported query actors.
  if (!is.list(distributions) || length(distributions) < 2L ||
      !selection_sex %in% c("M", "L") || length(selection_sex) != 1L ||
      length(n_simulations) != 1L || !is.finite(n_simulations) ||
      n_simulations != floor(n_simulations) || n_simulations < 1L || n_simulations > 10000L) stop("invalid Tour sampler field/sex/count")
  valid_actor <- function(x) {
    is.list(x) && length(x$athlete_id) == 1L && !is.na(x$athlete_id) &&
      nzchar(as.character(x$athlete_id)) && trimws(as.character(x$athlete_id)) == as.character(x$athlete_id) &&
      length(x$mean) == 1L && is.numeric(x$mean) && is.finite(x$mean) &&
      length(x$sd) == 1L && is.numeric(x$sd) && is.finite(x$sd) && x$sd > 0
  }
  if (!all(vapply(distributions, valid_actor, logical(1)))) stop("invalid full Tour distribution identity/parameters before RNG")
  declared_ids <- vapply(distributions, function(x) as.character(x$athlete_id), character(1))
  if (anyDuplicated(declared_ids)) stop("duplicate full Tour distribution IDs before RNG")

  # Filter valid distributions
  valid_distributions <- Filter(function(d) {
    !is.null(d) && !is.na(d$mean) && !is.na(d$sd)
  }, distributions)

  if (length(valid_distributions) == 0) {
    log_error("No valid distributions to simulate")
    return(data.frame())
  }

  n_athletes <- length(valid_distributions)
  athlete_ids <- sapply(valid_distributions, function(x) x$athlete_id)

  log_info(paste("Simulating", n_athletes, "athletes over", n_simulations, "iterations"))

  # Extract means and sds as vectors for vectorized operations
  means <- sapply(valid_distributions, function(x) x$mean)
  sds <- sapply(valid_distributions, function(x) x$sd)

  # Generate all simulations at once (n_athletes x n_simulations matrix)
  all_sims <- matrix(rnorm(n_athletes * n_simulations),
                     nrow = n_athletes, ncol = n_simulations)
  all_sims <- all_sims * sds + means
  all_sims[all_sims < 0] <- 0
  all_sims[all_sims > max_points] <- max_points

  if (is.null(dim(all_sims)) || nrow(all_sims) == 0 || ncol(all_sims) == 0) {
    log_error("Simulation matrix is invalid after bounds enforcement")
    return(data.frame())
  }

  # Rank each simulation (column) - higher points = better = rank 1
  ranks_matrix <- apply(all_sims, 2, function(x) rank(-x, ties.method = "random"))

  rank_sink <- getOption("nordic.tour.rank_sink", NULL)
  if (!is.null(rank_sink)) rank_sink(athlete_ids, ranks_matrix, selection_sex)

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
    n_tds_races = sapply(valid_distributions, function(x) x$n_tds_races),
    source = sapply(valid_distributions, function(x) x$source),
    stringsAsFactors = FALSE
  )

  # Add probability columns
  for (t_idx in seq_along(position_thresholds)) {
    col_name <- paste0("prob_top_", position_thresholds[t_idx])
    results[[col_name]] <- round(position_probs[, t_idx] * 100, 2)
  }

  results <- results %>% arrange(desc(mean_points))

  return(results)
}
