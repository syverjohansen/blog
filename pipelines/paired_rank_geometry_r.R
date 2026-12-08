# Opt-in supplied-latent observation boundary. No history, fitting or normal draws.
rank_geometry_runtime_text <- function() {
  paste(deparse(base::rank, width.cutoff = 500L, control = 'keepNA'), collapse = '\n')
}

rank_geometry_observe <- function(request) {
  fields <- c('schema_id', 'athlete_ids', 'latent_scores',
              'expected_r_version', 'expected_base_rank_text')
  if (!is.list(request) || is.null(names(request)) || anyDuplicated(names(request)) ||
      !setequal(names(request), fields) ||
      !identical(request$schema_id, 'nordicnumbers.rank-geometry-r-request/v1'))
    stop('Invalid closed R geometry request')
  if (!identical(request$expected_r_version, R.version.string) ||
      !identical(request$expected_base_rank_text, rank_geometry_runtime_text()))
    stop('Unreviewed R rank runtime declaration')
  ids <- request$athlete_ids
  x <- request$latent_scores
  if (!is.character(ids) || length(ids) < 2L || anyNA(ids) || any(!nzchar(ids)) ||
      anyDuplicated(ids) || !is.matrix(x) || !is.numeric(x) ||
      nrow(x) != length(ids) || ncol(x) < 1L || any(!is.finite(x)))
    stop('Supplied finite matrix and complete ordered string field required')
  if (!exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE))
    stop('An initialized upstream RNG state is required')
  before <- get('.Random.seed', envir = .GlobalEnv)
  kinds <- RNGkind()
  captured <- list()
  environment <- new.env(parent = baseenv())
  environment$capture_runif <- function(n) {
    if (n != length(ids)) stop('Unexpected rank uniform count')
    u <- stats::runif(n)
    captured[[length(captured) + 1L]] <<- u
    u
  }
  # Change exactly the one RNG call in a LOCAL clone, never the base namespace.
  replacements <- 0L
  rewrite <- function(node) {
    if (identical(node, quote(stats::runif(sum(!nas))))) {
      replacements <<- replacements + 1L
      return(quote(capture_runif(sum(!nas))))
    }
    if (is.call(node)) for (i in seq_along(node)) node[[i]] <- rewrite(node[[i]])
    node
  }
  observed_rank <- base::rank
  body(observed_rank) <- rewrite(body(base::rank))
  if (replacements != 1L) stop('Rank RNG call structure changed')
  environment(observed_rank) <- environment
  bounded <- x
  bounded[bounded < 0] <- 0
  bounded[bounded > 100] <- 100
  a0 <- apply(bounded, 2, function(column) observed_rank(-column, ties.method = 'random'))
  after <- get('.Random.seed', envir = .GlobalEnv)
  if (length(captured) != ncol(x)) stop('Unexpected rank call count')
  u <- do.call(cbind, captured)
  # Candidate is deterministic from EXACT original X/U, consuming no new RNG.
  b1 <- vapply(seq_len(ncol(x)), function(j)
    order(order(-x[, j], u[, j], seq_len(nrow(x)))), integer(nrow(x)))
  if (!identical(after, get('.Random.seed', envir = .GlobalEnv)) || !identical(kinds, RNGkind()))
    stop('Candidate changed RNG')
  thresholds <- c(1L, 3L, 5L, 10L, 30L)
  counts <- function(ranks) {
    vapply(thresholds, function(k) as.integer(rowSums(ranks <= k)), integer(nrow(x)))
  }
  a_counts <- counts(a0); b_counts <- counts(b1)
  list(schema_id = 'nordicnumbers.rank-geometry-r-observation/v1',
       athlete_ids = ids, latent_scores = x, bounded_scores = bounded,
       tie_priorities = u, A0_ranks = a0, B1_ranks = b1,
       A0_counts = a_counts, B1_counts = b_counts,
       A0_probabilities = a_counts / ncol(x), B1_probabilities = b_counts / ncol(x),
       position_thresholds = thresholds, r_version = R.version.string,
       base_rank_text = rank_geometry_runtime_text(), rng_kind = kinds,
       rng_before = before, rng_after = after,
       rank_calls = length(captured), uniform_variates = length(x),
       normal_draws = 0L, fits = 0L, source_production_hook_installed = FALSE,
       real_model_input_authenticated = FALSE)
}
