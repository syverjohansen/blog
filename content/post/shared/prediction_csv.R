# Literal categorical types at prediction CSV boundaries. Other type inference,
# reader options, row order and numerical columns retain the caller's policy.
prediction_character_columns <- function(headers) {
  intersect(c('Technique', 'technique', 'Sex', 'sex'), headers)
}

prediction_base_classes <- function(headers, specified = NA) {
  if (is.null(specified)) specified <- NA
  if (!is.null(names(specified)) && any(nzchar(names(specified)))) {
    if (any(!nzchar(names(specified)))) stop('Mixed named/unnamed CSV column classes')
    classes <- setNames(rep(NA_character_, length(headers)), headers)
    shared <- intersect(names(specified), headers)
    classes[shared] <- as.character(specified[shared])
  } else {
    if (!length(specified) || !length(specified) %in% c(1L, length(headers)))
      stop('CSV column classes must be scalar or match the header')
    classes <- setNames(rep_len(as.character(specified), length(headers)), headers)
  }
  classes[prediction_character_columns(headers)] <- 'character'
  classes
}

read_prediction_csv <- function(file, ...) {
  if (!is.character(file) || length(file) != 1L || is.na(file))
    stop('Prediction CSV reader requires a file path')
  options <- list(...)
  if (length(options) && (is.null(names(options)) || any(!nzchar(names(options)))))
    stop('Prediction CSV reader options must be named')
  # Read only the header first. Never consume a caller-owned connection twice.
  header_options <- options
  header_options$nrows <- 0L
  header_options$colClasses <- NULL
  header_options$stringsAsFactors <- FALSE
  headers <- names(do.call(utils::read.csv, c(list(file = file), header_options)))
  options$colClasses <- prediction_base_classes(headers, options$colClasses)
  do.call(utils::read.csv, c(list(file = file), options))
}

read_prediction_readr_csv <- function(file, ...) {
  if (!is.character(file) || length(file) != 1L || is.na(file))
    stop('Prediction CSV reader requires a file path')
  options <- list(...)
  if (length(options) && (is.null(names(options)) || any(!nzchar(names(options)))))
    stop('Prediction CSV reader options must be named')
  header_options <- options
  header_options$n_max <- 0L
  header_options$col_types <- readr::cols(.default = readr::col_character())
  header_options$show_col_types <- FALSE
  headers <- names(do.call(readr::read_csv, c(list(file = file), header_options)))
  classes <- if (is.null(options$col_types)) readr::cols() else readr::as.col_spec(options$col_types)
  for (name in prediction_character_columns(headers))
    classes$cols[[name]] <- readr::col_character()
  options$col_types <- classes
  do.call(readr::read_csv, c(list(file = file), options))
}
