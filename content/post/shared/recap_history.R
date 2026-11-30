# Numeric history contract shared by weekly recap simulations.
recap_numeric_scores <- function(values) {
  if (is.null(values) || length(values) == 0) return(numeric())
  if (is.list(values) && any(lengths(values) != 1L)) {
    stop("Recap points must contain exactly one score per result")
  }
  values <- as.numeric(unlist(values, use.names = FALSE))
  values[is.finite(values)]
}

complete_recap_history <- function(real_results, predicted_score, fallback_results,
                                   n_required, max_points, context) {
  real_results <- recap_numeric_scores(real_results)
  if (length(real_results) >= n_required) return(head(real_results, n_required))
  predicted_score <- recap_numeric_scores(predicted_score)
  if (length(predicted_score) > 1L) stop("Ambiguous recap prediction: ", context)
  if (length(predicted_score) == 0L) {
    fallback <- if (length(real_results)) real_results else recap_numeric_scores(fallback_results)
    if (!length(fallback)) stop("No prediction or finite athlete history: ", context)
    predicted_score <- mean(fallback)
    cat("History-derived recap fill:", context, "observations", length(fallback), "mean", predicted_score, "\n")
  }
  variation_sd <- if (length(real_results) > 1L) sd(real_results) else abs(predicted_score) * 0.15
  generated <- rnorm(n_required - length(real_results), predicted_score, variation_sd)
  c(real_results, pmin(pmax(round(generated), 0), max_points))
}

# An open season has no Summer row yet. Predict its active athletes from their
# latest accepted post-race ratings, using one common comparison field.
recap_prediction_cohort <- function(df) {
  cohort <- df %>% filter(Season == max(Season), City != "Summer", Place > 0) %>%
    arrange(Date, Race) %>% group_by(ID) %>% slice_tail(n = 1) %>% ungroup()
  for (previous in grep("Pelo$", names(cohort), value = TRUE)) {
    current <- sub("Pelo$", "Elo", previous)
    if (current %in% names(cohort)) cohort[[previous]] <- cohort[[current]]
  }
  cohort$Race <- 0
  cohort
}
