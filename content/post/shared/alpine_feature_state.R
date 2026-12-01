# Alpine state/performance boundary. Sourcing this file never fits or predicts.
alpine_streams <- c("Elo", "Downhill_Elo", "Super G_Elo", "Giant Slalom_Elo",
                    "Slalom_Elo", "Combined_Elo", "Tech_Elo", "Speed_Elo")
alpine_previous <- sub("Elo$", "Pelo", alpine_streams)
alpine_daily_pct <- c("Pelo_pct", "Downhill_Pelo_pct", "Super_G_Pelo_pct",
                      "Giant_Slalom_Pelo_pct", "Slalom_Pelo_pct", "Combined_Pelo_pct",
                      "Tech_Pelo_pct", "Speed_Pelo_pct")

alpine_read_csv <- function(path, check_names = FALSE) {
  read.csv(path, stringsAsFactors = FALSE, check.names = check_names,
           colClasses = c(ID = "character"))
}

alpine_python <- function() Sys.getenv("NORDIC_PYTHON", "python3")
alpine_sha256 <- function(path) {
  code <- "import hashlib,sys;print(hashlib.sha256(open(sys.argv[1],'rb').read()).hexdigest())"
  out <- system2(alpine_python(), c("-c", shQuote(code), shQuote(path)), stdout = TRUE)
  if (!is.null(attr(out, "status")) || length(out) != 1 || !grepl("^[a-f0-9]{64}$", out))
    stop("Alpine input hashing failed")
  out
}

alpine_load_feature_inputs <- function(input_root, blog_root, cutoff, output_root,
                                      mode = Sys.getenv("NORDIC_ALPINE_FEATURE_MODE", "state-v1")) {
  if (!mode %in% c("state-v1", "legacy-classified")) stop("Unknown Alpine feature mode")
  cutoff <- as.Date(cutoff)
  if (length(cutoff) != 1 || is.na(cutoff)) stop("Explicit Alpine cutoff required")
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("jsonlite required for Alpine input receipts")
  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
  if (mode == "legacy-classified") {
    result <- list(mode = mode, cutoff_exclusive = as.character(cutoff),
      terminal_state_coverage = FALSE,
      paths = list(men = file.path(input_root, "men_chrono.csv"),
                   ladies = file.path(input_root, "ladies_chrono.csv")), state = NULL,
      fields = list())
    message("Alpine legacy-classified compatibility: no terminal-state inference coverage")
  } else {
    bundle <- Sys.getenv("NORDIC_ALPINE_BUNDLE", file.path(input_root, "alpine-repair-bundle", "manifest.json"))
    expected <- Sys.getenv("NORDIC_ALPINE_BUNDLE_SHA256", "")
    if (!file.exists(bundle) || !grepl("^[a-f0-9]{64}$", expected)) stop("Bound Alpine state bundle required; no legacy fallback")
    prepared <- tempfile("alpine-feature-inputs-", tmpdir = output_root)
    json_out <- tempfile(tmpdir = output_root); err <- tempfile(tmpdir = output_root)
    on.exit(unlink(c(json_out, err)), add = TRUE)
    status <- system2(alpine_python(), c(shQuote(file.path(blog_root, "pipelines", "alpine_feature_state.py")),
      "--bundle", shQuote(bundle), "--bundle-sha256", shQuote(expected),
      "--cutoff", as.character(cutoff), "--output", shQuote(prepared)), stdout = json_out, stderr = err)
    if (status != 0) stop("Alpine state preparation failed: ", paste(readLines(err, warn = FALSE), collapse = "\n"))
    receipt <- jsonlite::fromJSON(json_out, simplifyVector = FALSE)
    result <- list(mode = mode, cutoff_exclusive = as.character(cutoff), terminal_state_coverage = TRUE,
      paths = list(men = receipt$files[["men_chrono.csv"]]$path,
                   ladies = receipt$files[["ladies_chrono.csv"]]$path),
      state = alpine_read_csv(receipt$files[["inference-state.csv"]]$path),
      preparation = receipt, fields = list())
  }
  result$adapter_R_sha256 <- alpine_sha256(file.path(blog_root, "content/post/shared/alpine_feature_state.R"))
  result$input_history_sha256 <- lapply(result$paths, function(p) if (file.exists(p)) alpine_sha256(p) else NULL)
  result$receipt_path <- file.path(output_root, "alpine-feature-state-receipt.json")
  alpine_write_feature_receipt(result)
  result
}

alpine_write_feature_receipt <- function(inputs) {
  # Raw state/history stay in private runtime inputs, not the summary receipt.
  value <- inputs[setdiff(names(inputs), c("state", "paths", "receipt_path"))]
  jsonlite::write_json(value, inputs$receipt_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
}

alpine_classified_history <- function(df, cutoff) {
  if (!all(c("ID", "Date", "Place", "Event") %in% names(df))) stop("Classified history schema missing")
  dates <- as.Date(substr(as.character(df$Date), 1, 10))
  place <- suppressWarnings(as.numeric(df$Place))
  competitive <- df$Event != "Offseason"
  if (anyNA(dates) || anyNA(competitive) || any(!is.finite(place[competitive])) ||
      any(place[competitive] < 1 | place[competitive] != floor(place[competitive])))
    stop("Terminal/unknown rows cannot enter classified performance history")
  if ("result_status" %in% names(df) && any(df$result_status[competitive] != "FINISHED"))
    stop("Nonclassified status in performance history")
  # Same-date labels are never admitted to fitting or inference history.
  df[dates < as.Date(cutoff), , drop = FALSE]
}

alpine_state_features <- function(features, cohort, inputs, sex, target_date,
                                  field_id, style = c("daily", "recap"), record = TRUE) {
  style <- match.arg(style)
  if (inputs$mode == "legacy-classified") return(list(features = features, inputs = inputs))
  if (!sex %in% c("M", "L") || length(field_id) != 1 || !nzchar(field_id)) stop("Explicit field identity required")
  if (field_id %in% unlist(inputs$preparation$historical_event_ids)) stop("Target event already in historical bundle")
  target <- as.Date(target_date)
  if (length(target) != 1 || is.na(target) || target < as.Date(inputs$cutoff_exclusive)) stop("Target precedes frozen input cutoff")
  ids <- as.character(cohort$ID)
  if (!length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) stop("Empty/duplicate inference cohort")
  if (!"ID" %in% names(features) || anyDuplicated(as.character(features$ID)) ||
      any(!as.character(features$ID) %in% ids)) stop("Feature rows outside selected inference field")
  state <- inputs$state[inputs$state$Sex == sex & inputs$state$ID %in% ids, , drop = FALSE]
  if (nrow(state) != length(ids) || anyDuplicated(state$ID) || !setequal(state$ID, ids))
    stop("Missing usable prior state for selected field; no cohort intersection/fallback")
  state <- state[match(ids, state$ID), , drop = FALSE]
  dates <- as.Date(substr(state$state_date, 1, 10))
  if (anyNA(dates) || any(dates >= as.Date(inputs$cutoff_exclusive)) || any(dates >= target)) stop("State not strictly prior to cutoff/target")
  for (stream in alpine_streams) {
    x <- suppressWarnings(as.numeric(state[[stream]]))
    if (length(x) != length(ids) || any(!is.finite(x)) || max(x) == 0) stop("Invalid inference state stream")
    state[[stream]] <- x
  }
  # A no-label row: preserve learned-input columns/lag values, remove outcomes.
  features <- features[, setdiff(names(features), c("Points", "Place", "official_place", "result_status", alpine_streams, make.names(alpine_streams))), drop = FALSE]
  for (i in seq_along(alpine_streams)) {
    x <- state[[alpine_streams[i]]]
    raw <- x[match(as.character(features$ID), ids)]
    previous <- if (style == "daily") alpine_previous[i] else make.names(alpine_previous[i])
    features[[previous]] <- raw
    col <- if (style == "daily") alpine_daily_pct[i] else paste0(previous, "_Pct")
    features[[col]] <- raw / max(x)
  }
  if (!record) return(list(features = features, inputs = inputs))
  # Canonical field bytes bind selected members, source state dates and streams;
  # sorting makes the field hash independent of startlist presentation order.
  field_file <- tempfile(tmpdir = dirname(inputs$receipt_path))
  on.exit(unlink(field_file), add = TRUE)
  write.csv(state[order(state$ID), c("Sex", "ID", "state_date", "state_event_id", alpine_streams)],
            field_file, row.names = FALSE, na = "")
  inputs$fields[[length(inputs$fields) + 1L]] <- list(field_id = field_id, sex = sex,
    target_date = as.character(target), cutoff_exclusive = inputs$cutoff_exclusive,
    normalization_field_sha256 = alpine_sha256(field_file), n_entries = length(ids),
    n_feature_rows = nrow(features), n_no_classified_feature_row = sum(!ids %in% features$ID),
    latest_state_date = as.character(max(dates)), normalization = "selected field maximum per stream")
  alpine_write_feature_receipt(inputs)
  list(features = features, inputs = inputs)
}

# One selection policy shared by preflight and actual daily inference.
alpine_selected_field <- function(startlist, index) {
  field <- startlist[!is.na(startlist$ID) & !is.na(startlist$Skier), , drop = FALSE]
  cols <- intersect(c(paste0("Race", index, "_Prob"), paste0("Race_Prob", index)), names(field))
  if (length(cols)) field <- field[!is.na(field[[cols[1]]]) & field[[cols[1]]] > 0, , drop = FALSE]
  field
}

alpine_daily_field_id <- function(race, gender, mode) {
  source <- if ("Startlist" %in% names(race)) as.character(race$Startlist) else ""
  if (mode == "state-v1" && !grepl("raceid=[0-9]+", source)) stop("Authoritative target event ID required for state inference")
  if (mode == "state-v1") {
    sex <- if (gender %in% c("M", "men")) "M" else if (gender %in% c("L", "ladies")) "L" else stop("Unknown field sex")
    race_id <- sub(".*[?&]raceid=([0-9]+).*", "\\1", source)
    return(paste0("FIS:AL:race:", race_id, ":final:", sex))
  }
  paste(gender, source, race$Distance, sep = ":")
}

alpine_preflight_daily <- function(races, startlist, inputs, sex, target_date) {
  if (inputs$mode == "legacy-classified" || !nrow(races)) return(invisible(NULL))
  for (i in seq_len(nrow(races))) {
    cohort <- alpine_selected_field(startlist, i)
    alpine_state_features(data.frame(ID = character()), cohort, inputs, sex, target_date,
      alpine_daily_field_id(races[i, , drop = FALSE], sex, inputs$mode), record = FALSE)
  }
  invisible(NULL)
}
