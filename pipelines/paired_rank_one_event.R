# Cache-only retrospective development adapter; sourcing this file performs no fit.
rank_smoke_load <- function(path, functions, constants, env) {
  literal <- function(x) is.atomic(x) || is.null(x) ||
    (is.call(x) && as.character(x[[1]]) %in% c('c','list') &&
       all(vapply(as.list(x)[-1L], literal, logical(1))))
  found <- character()
  for (x in parse(path, keep.source = FALSE)) {
    if (!is.call(x) || !identical(x[[1]], as.name('<-')) || !is.symbol(x[[2]])) next
    name <- as.character(x[[2]])
    if (name %in% functions) {
      if (!is.call(x[[3]]) || !identical(x[[3]][[1]], as.name('function'))) stop('Expected declaration')
      eval(x, env); found <- c(found, name)
    } else if (name %in% constants) {
      if (!literal(x[[3]])) stop('Nonliteral configuration')
      eval(x, env); found <- c(found, name)
    }
  }
  if (anyDuplicated(found) || !setequal(found, c(functions, constants))) stop('Declaration set mismatch')
}

rank_smoke_port <- function(original, record, env) {
  clamps <- 0L; ranks <- 0L; finite_guards <- 0L
  rewrite <- function(x) {
    if (identical(x, quote(nan_count <- sum(is.nan(all_sims))))) {
      finite_guards <<- finite_guards + 1L
      return(quote({
        if (any(!is.finite(all_sims))) stop('Nonfinite latent field; no replacement/filtering')
        nan_count <- sum(is.nan(all_sims))
      }))
    }
    if (identical(x, quote(all_sims[all_sims < 0] <- 0))) {
      clamps <<- clamps + 1L
      return(quote({
        if (any(!is.finite(all_sims))) stop('Nonfinite latent field; no filtering')
        rank_geometry_latent <- all_sims
        all_sims[all_sims < 0] <- 0
      }))
    }
    if (identical(x, quote(ranks_matrix <- apply(all_sims, 2, function(x) rank(-x, ties.method = 'random'))))) {
      ranks <<- ranks + 1L
      return(quote(ranks_matrix <- rank_geometry_record(rank_geometry_latent, athlete_ids)))
    }
    if (is.call(x)) for (i in seq_along(x)) x[[i]] <- rewrite(x[[i]])
    x
  }
  answer <- original
  body(answer) <- rewrite(body(original))
  if (clamps != 1L || ranks != 1L || finite_guards != 1L) stop('Production clamp/rank declarations changed')
  child <- new.env(parent = env)
  child$rank_geometry_record <- record
  environment(answer) <- child
  answer
}

rank_smoke_main <- function(args) {
  if (length(args) != 2L) stop('request/output required')
  suppressPackageStartupMessages({library(dplyr); library(mgcv); library(leaps); library(jsonlite)})
  r <- fromJSON(args[[1]], simplifyVector = TRUE)
  if (!identical(r$schema_id, 'nordicnumbers.rank-smoke-r-request/v1') ||
      r$n_simulations != 1000L || length(r$athlete_ids) != 111L ||
      !identical(r$event_date, '2025-12-07') || r$seed != 20261201L) stop('One fixed smoke only')
  if (!identical(R.version.string, r$r_version)) stop('R version changed')
  for (name in names(r$packages))
    if (!identical(as.character(packageVersion(name)), r$packages[[name]])) stop('Package version changed')
  source(r$observer_source, local = TRUE)
  expected_rank <- paste(readLines(r$rank_fixture), collapse = '\n')
  if (!identical(rank_geometry_runtime_text(), expected_rank)) stop('Rank declaration changed')
  e <- new.env(parent = globalenv())
  rank_smoke_load(r$production_source,
    c('get_points','filter_positive_coefficients','get_explanatory_vars','train_points_gam',
      'build_athlete_distribution','simulate_race_positions'),
    c('race_types','wc_points','N_GAM_SAMPLES','POSITION_THRESHOLDS'), e)
  rank_smoke_load(r$parameter_source, 'get_sport_params', 'SPORT_PARAMS', e)
  for (name in c('log_info','log_warn','log_error')) assign(name, function(...) invisible(NULL), e)
  e$NN_EVIDENCE_ENABLED <- FALSE; e$ENHANCED_LOGGING <- FALSE
  h <- read.csv(r$history_csv, stringsAsFactors = FALSE,
                colClasses = c(ID='character', Date='character'), na.strings = c('', 'NA'))
  ids <- as.character(r$athlete_ids); cutoff <- as.Date(r$event_date)
  if (anyDuplicated(ids) || nrow(h) != 24015L || !all(grepl('^\\d{4}-\\d{2}-\\d{2}$',h$Date))) stop('Cache/field mismatch')
  h$Date <- as.Date(h$Date)
  if (anyNA(h$Date) || any(h$Date >= cutoff) || max(h$Date) != as.Date('2025-12-06')) stop('Temporal prefix changed')
  if (any(c('Elo','Distance_Elo','status','event_place','event_points') %in% names(h))) stop('Forbidden columns')
  if (!is.numeric(h$Place) || any(!is.finite(h$Place)) || any(h$Place != as.integer(h$Place)) ||
      !identical(as.numeric(h$points), as.numeric(vapply(h$Place, e$get_points, numeric(1))))) stop('Cache target-point contract changed')
  if (sum(with(h, Distance != 'Sprint' & Technique == 'F' & MS == 0)) != 4847L) stop('Route window changed')
  if (!identical(as.integer(e$POSITION_THRESHOLDS), c(1L,3L,5L,10L,30L))) stop('Thresholds changed')
  settings <- e$get_sport_params('cross-country','Distance_F_Ind')
  if (!identical(RNGkind(),c('Mersenne-Twister','Inversion','Rejection'))) stop('RNG kind changed')
  set.seed(r$seed)
  fit_rng_before <- as.integer(.Random.seed)
  fit_started <- proc.time()[['elapsed']]
  fit <- e$train_points_gam(h, 'Distance_F_Ind', 'men')
  fit_seconds <- proc.time()[['elapsed']]-fit_started
  fit_rng_after <- as.integer(.Random.seed)
  if (!identical(fit_rng_before,fit_rng_after)) stop('Unbudgeted fit-stage RNG')
  if (is.null(fit) || !length(fit$features) || any(!is.finite(coef(fit$model))) || nobs(fit$model) != 4847L)
    stop('One automatic fit failed; no retry/stand-in')
  if (any(fit$features %in% c('Place','points','Elo','ID','Date'))) stop('Outcome predictor')
  saveRDS(list(fit=fit,settings=settings), r$model_output, version=3)
  features <- fit$features; coefficients <- coef(fit$model)
  phase <- 'fill'; active_athlete <- NULL; normal_records <- list(); normal_calls <- c(fill=0L,simulation=0L); normal_values <- c(fill=0L,simulation=0L)
  e$rnorm <- function(n, mean=0, sd=1) {
    if (length(n)!=1L || !is.finite(n) || n<0 || n!=as.integer(n)) stop('Unexpected normal request')
    limit <- if (phase=='fill') 1998L else 111000L
    if (normal_values[[phase]]+n > limit) stop('Normal budget exceeded')
    normal_calls[[phase]] <<- normal_calls[[phase]]+1L
    normal_values[[phase]] <<- normal_values[[phase]]+n
    before <- as.integer(.Random.seed)
    values <- stats::rnorm(n,mean,sd)
    normal_records[[length(normal_records)+1L]] <<- list(phase=phase,athlete_id=active_athlete,n=n,
      mean=mean,sd=sd,raw_normal_values=values,rng_before=before,rng_after=as.integer(.Random.seed))
    values
  }
  set.seed(r$seed+1L); fill_rng_before <- as.integer(.Random.seed)
  missing <- character(); fallback <- character()
  distributions <- lapply(ids, function(id) {
    active_athlete <<- id
    latest <- h[h$ID==id,,drop=FALSE]; latest <- head(latest[order(latest$Date,decreasing=TRUE),,drop=FALSE],1)
    prediction <- NA_real_
    if (nrow(latest)) prediction <- tryCatch(as.numeric(predict(fit$model,newdata=latest,type='response'))[1],error=function(error) NA_real_)
    else missing <<- c(missing,id)
    if (!is.finite(prediction)) {prediction <- median(h$points,na.rm=TRUE);fallback <<- c(fallback,id)}
    if (!is.finite(prediction)) stop('No finite prefix fallback')
    e$build_athlete_distribution(id,'Distance_F_Ind',h,prediction,fit$residual_sd,
      n_history=settings$n_history_required,n_gam_samples=e$N_GAM_SAMPLES,
      gam_fill_weight_factor=settings$gam_fill_weight_factor,decay_lambda=settings$decay_lambda,
      reference_date=cutoff,today_race=list(Elevation=r$elevation,Period=r$period))
  })
  active_athlete <- NULL
  fill_rng_after <- as.integer(.Random.seed)
  if (normal_values[['fill']] != sum(vapply(distributions,function(d)as.numeric(d$n_gam_fill),numeric(1)))) stop('Fill RNG count changed')
  if (length(distributions)!=111L || !identical(vapply(distributions,function(d)as.character(d$athlete_id),character(1)),ids) ||
      any(!vapply(distributions,function(d) is.finite(d$mean)&&d$mean>=0&&d$mean<=100&&is.finite(d$sd)&&d$sd>0,logical(1)))) stop('Full finite field required')
  observed <- NULL
  record <- function(x, field) {
    if (!identical(as.character(field),ids) || !identical(dim(x),c(111L,1000L))) stop('Simulation field/order changed')
    observed <<- rank_geometry_observe(list(schema_id='nordicnumbers.rank-geometry-r-request/v1',
      athlete_ids=ids,latent_scores=x,expected_r_version=r$r_version,expected_base_rank_text=expected_rank))
    observed$A0_ranks
  }
  port <- rank_smoke_port(e$simulate_race_positions,record,e)
  phase <- 'simulation'; set.seed(r$seed+2L); simulation_rng_before <- as.integer(.Random.seed)
  a0 <- port(distributions,r$n_simulations,e$POSITION_THRESHOLDS,settings$sd_scale_factor,settings$sd_min,settings$sd_max,max_points=100)
  simulation_rng_after <- as.integer(.Random.seed)
  if (is.null(observed) || normal_calls[['simulation']]!=1L || normal_values[['simulation']]!=111000L ||
      !identical(as.integer(observed$rng_after),simulation_rng_after) ||
      !identical(features,fit$features) || !identical(coefficients,coef(fit$model)) ||
      nrow(a0)!=111L || !identical(as.character(a0$athlete_id),ids)) stop('Common fit/draw/RNG/field invariant failed')
  for (j in seq_along(e$POSITION_THRESHOLDS)) {
    name <- paste0('prob_top_',e$POSITION_THRESHOLDS[[j]])
    if (!identical(as.numeric(a0[[name]]),as.numeric(observed$A0_probabilities[,j]))) stop('Literal A0 output changed')
  }
  answer <- list(schema_id='nordicnumbers.rank-smoke-private-result/v1',
    label='EXPOSED_RETROSPECTIVE_CONDITIONAL_CLASSIFIED_DEVELOPMENT_ONLY',
    fit_count=1L,fit_seconds=fit_seconds,fit_nobs=as.integer(nobs(fit$model)),selected_features=features,coefficients=coefficients,
    settings=settings,distributions=distributions,source_A0=a0,geometry=observed,
    rng=list(fit_before=fit_rng_before,fit_after=fit_rng_after,fill_before=fill_rng_before,fill_after=fill_rng_after,
             simulation_before=simulation_rng_before,simulation_after=simulation_rng_after),
    normal_calls=as.list(normal_calls),normal_values=as.list(normal_values),normal_draw_records=normal_records,
    coverage=list(total=111L,missing_prefix_history=missing,median_fallback=fallback),
    same_fit_features_fills_means_sd_X_U=TRUE,candidate_additional_fit_or_draw=0L)
  connection <- gzfile(args[[2]],'wb')
  on.exit(close(connection),add=TRUE)
  writeLines(toJSON(answer,auto_unbox=TRUE,digits=17,pretty=FALSE,null='null',na='null'),connection,useBytes=TRUE)
}

if (sys.nframe()==0L) rank_smoke_main(commandArgs(trailingOnly=TRUE))
