# Explicit tiny source-parity test, not model execution or default Python discovery.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
repo <- normalizePath(args[[1]])
out <- normalizePath(args[[2]], mustWork = TRUE)
source(file.path(repo, 'pipelines/paired_rank_geometry_r.R'), local = TRUE)
expected <- paste(readLines(file.path(repo, 'tests/fixtures/base_rank_R_4_5_1.txt')), collapse = '\n')
version <- 'R version 4.5.1 (2025-06-13)'
stopifnot(identical(R.version.string, version))
cases <- list(interior = c(10, 30, 20), upper = c(120, 105, 80),
              lower = c(-10, -20, 50), bounds = c(0, 100, 50),
              all_upper = c(150, 120, 110), all_lower = c(-9, -3, -5),
              genuine_tie = c(20, 20, 10), interior_tie = c(20, 20, 20),
              signed_zero = c(-0, 0, 1), near_tie = c(1, 1 + .Machine$double.eps, 0))
checks <- 0L
for (name in names(cases)) for (seed in c(19L, 31L, 47L)) {
  x <- cbind(cases[[name]], rev(cases[[name]]), cases[[name]] + 10)
  request <- list(schema_id = 'nordicnumbers.rank-geometry-r-request/v1',
                  athlete_ids = c('field-z','field-a','field-m'), latent_scores = x,
                  expected_r_version = version, expected_base_rank_text = expected)
  set.seed(seed)
  initial <- .Random.seed
  bounded <- x; bounded[bounded < 0] <- 0; bounded[bounded > 100] <- 100
  literal <- apply(bounded, 2, function(x) rank(-x, ties.method = 'random'))
  literal_after <- .Random.seed
  .Random.seed <- initial
  observed <- rank_geometry_observe(request)
  stopifnot(identical(observed$A0_ranks, literal), identical(.Random.seed, literal_after),
            identical(observed$rng_before, initial), identical(observed$rng_after, literal_after),
            observed$rank_calls == 3L, observed$uniform_variates == 9L,
            observed$normal_draws == 0L, observed$fits == 0L,
            all(colSums(observed$A0_counts) == 3L * pmin(c(1,3,5,10,30), 3)),
            all(colSums(observed$B1_counts) == 3L * pmin(c(1,3,5,10,30), 3)))
  prefix <- file.path(out, paste(name, seed, sep = '-'))
  for (field in c('latent_scores','bounded_scores','tie_priorities','A0_ranks','B1_ranks','A0_counts','B1_counts'))
    writeLines(apply(observed[[field]], 1, function(row) paste(sprintf('%.17g', row), collapse='\t')), paste0(prefix, '-', field, '.tsv'))
  checks <- checks + 1L
}
# Contract failures must occur BEFORE RNG changes.
request <- list(schema_id='nordicnumbers.rank-geometry-r-request/v1', athlete_ids=c('a','b'),
                latent_scores=matrix(c(1,2),2,1), expected_r_version=version, expected_base_rank_text=expected)
mutations <- list(function(q) {q$schema_id <- 'wrong';q},
                  function(q) {q$extra <- TRUE;q},
                  function(q) {q$expected_base_rank_text <- 'wrong';q},
                  function(q) {q$expected_r_version <- 'wrong';q},
                  function(q) {q$athlete_ids <- c('a','a');q},
                  function(q) {q$athlete_ids <- c(1,2);q},
                  function(q) {q$latent_scores[1,1] <- Inf;q},
                  function(q) {q$latent_scores <- matrix(TRUE,2,1);q})
for (mutate in mutations) {
  before <- .Random.seed
  rejected <- inherits(try(rank_geometry_observe(mutate(request)), silent=TRUE), 'try-error')
  stopifnot(rejected, identical(before, .Random.seed))
}
cat('PASS30 fixed-matrix/seed cases exact literal-rank/ranks/counts/RNG-state;8 invalid-before-RNG;0fits/normaldraws\n')
