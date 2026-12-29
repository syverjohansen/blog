# Candidate V1: full supplied same-sex field rating denominator; no RNG.
field_query_features <- function(startlist, general_history, tds_history, cutoff) {
  required <- c("ID", "Date", "Pelo", "Season", "Race")
  if (!all(required %in% names(general_history)) || !"ID" %in% names(startlist)) stop("candidate query schema missing")
  ids <- as.character(startlist$ID)
  if (!length(ids) || anyNA(ids) || any(!nzchar(ids)) || any(trimws(ids) != ids) || anyDuplicated(ids)) stop("invalid complete supplied field IDs")
  if (anyNA(general_history$Date) || any(general_history$Date >= cutoff)) stop("query input is not strict prior")
  if (!is.numeric(general_history$Pelo)) stop("Pelo must be numeric or missing")
  old_max <- if (any(!is.na(general_history$Pelo))) max(general_history$Pelo, na.rm=TRUE) else -Inf
  rows <- lapply(seq_along(ids), function(i) {
    id <- ids[[i]]
    # Match the baseline's latest Date, first stable tied source row. This ordinal
    # addresses prepared general_history, not an original physical file row.
    indices <- which(as.character(general_history$ID) == id)
    selected <- if (length(indices)) indices[order(-as.numeric(general_history$Date[indices]), seq_along(indices))][[1]] else NA_integer_
    row <- if (!is.na(selected)) general_history[selected,,drop=FALSE] else NULL
    rating <- if (!is.null(row)) row$Pelo[[1]] else NA_real_
    status <- if (is.null(row)) "NO_PRIOR_ROW" else if (!is.finite(rating)) "NONFINITE_OR_MISSING" else if (rating <= 0) "NONPOSITIVE" else "AVAILABLE_POSITIVE"
    old <- if (is.null(row)) NA_real_ else if ("Pelo_Pct" %in% names(row)) as.numeric(row$Pelo_Pct[[1]]) else rating / old_max
    n_tds <- sum(as.character(tds_history$ID) == id, na.rm=TRUE)
    data.frame(ID=id, field_ordinal=i, selected_general_row=selected,
      selected_Date=if (is.null(row)) NA_character_ else as.character(row$Date[[1]]),
      selected_Season=if (is.null(row)) NA_character_ else as.character(row$Season[[1]]),
      selected_Race=if (is.null(row)) NA_character_ else as.character(row$Race[[1]]),
      rating=rating, rating_status=status, tds_history_rows=n_tds,
      baseline_feature=old, zero_history_query_present=n_tds == 0 && !is.null(row), stringsAsFactors=FALSE)
  })
  table <- do.call(rbind, rows)
  available <- table$rating_status == "AVAILABLE_POSITIVE"
  denominator <- if (any(available)) max(table$rating[available]) else NA_real_
  table$field_denominator <- denominator
  table$denominator_available_n <- sum(available)
  table$denominator_max_ties <- if (is.finite(denominator)) sum(available & table$rating == denominator, na.rm=TRUE) else 0L
  table$candidate_feature <- ifelse(available & is.finite(denominator), table$rating / denominator, NA_real_)
  table
}
admit_field_query <- function(startlist, general_history, tds_history, cutoff, path) {
  table <- field_query_features(startlist, general_history, tds_history, cutoff)
  if (file.exists(path)) stop("immutable feature receipt collision")
  write.csv(table, path, row.names=FALSE, na="")
  # Missing rows retain the original default branch. Existing but unusable zero-
  # history ratings cannot be repaired or omitted: hold the full case before fit.
  if (!is.finite(table$field_denominator[[1]]) || table$field_denominator[[1]] <= 0) stop("no available positive full-field denominator")
  bad <- table$zero_history_query_present & table$rating_status != "AVAILABLE_POSITIVE"
  if (any(bad)) stop("unusable zero-history query rating; no imputation or actor exclusion")
  table
}
