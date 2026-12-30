# Passive rank-count export for the existing Tour sampler. No RNG or ranking.
tour_rank_sink <- function(output_root) {
  force(output_root)
  function(athlete_ids, ranks_matrix, sex) {
    ids <- as.character(athlete_ids)
    n <- length(ids)
    if (!sex %in% c("M", "L") || n < 2L || n > 500L ||
        anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
        !is.matrix(ranks_matrix) || nrow(ranks_matrix) != n ||
        ncol(ranks_matrix) < 1L || ncol(ranks_matrix) > 10000L ||
        any(!is.finite(ranks_matrix)) || any(ranks_matrix != floor(ranks_matrix)) ||
        any(ranks_matrix < 1L | ranks_matrix > n)) stop("Invalid Tour rank observer input")
    if (!all(apply(ranks_matrix, 2L, function(x) identical(sort(as.integer(x)), seq_len(n))))) {
      stop("Tour ranks are not complete permutations")
    }
    counts <- t(vapply(seq_len(n), function(i) tabulate(ranks_matrix[i, ], nbins = n), integer(n)))
    rows <- data.frame(model_id = rep(ids, each = n), sex = sex,
                       rank = rep(seq_len(n), times = n), count = as.vector(t(counts)),
                       simulations = ncol(ranks_matrix),
                       interpretation = "CONDITIONAL_ALL_MODELED_ACTORS_CLASSIFY",
                       stringsAsFactors = FALSE)
    dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
    destination <- file.path(output_root, paste0("rank-counts-", sex, ".csv"))
    if (file.exists(destination)) stop("Tour rank observer output exists")
    temporary <- tempfile(".rank-", tmpdir = output_root)
    on.exit(unlink(temporary), add = TRUE)
    write.csv(rows, temporary, row.names = FALSE, na = "")
    # A private isolated worker owns this directory. No replacement allowed.
    if (!file.link(temporary, destination)) stop("Cannot install Tour rank counts")
    invisible(destination)
  }
}
