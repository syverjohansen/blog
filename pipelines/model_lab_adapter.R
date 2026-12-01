# Private, bounded synthetic adapter. Never source the production script.
suppressPackageStartupMessages({library(dplyr);library(mgcv);library(leaps);library(jsonlite)})
args <- commandArgs(trailingOnly=TRUE)
if (length(args)!=2L) stop('request/output arguments required')
request <- fromJSON(args[1], simplifyVector=TRUE)
if (!identical(request$mode,'synthetic_fixture') || !request$operation %in% c('select','fit','forecast','inspect')) stop('No real adapter is enabled')
# Only declarations, and data expressions consisting solely of literal list/c.
literal <- function(x) {
  if(is.atomic(x)||is.null(x))return(TRUE)
  is.call(x) && as.character(x[[1]]) %in% c('c','list') && all(vapply(as.list(x)[-1L],literal,logical(1)))
}
load_declarations <- function(path, functions, constants, env) {
  found<-character()
  for(x in parse(path,keep.source=FALSE)) {
    if(!is.call(x)||!identical(x[[1]],as.name('<-'))||!is.symbol(x[[2]]))next
    name<-as.character(x[[2]])
    if(name %in% functions) {
      if(!is.call(x[[3]])||!identical(x[[3]][[1]],as.name('function')))stop('Expected function declaration')
      eval(x,env);found<-c(found,name)
    } else if(name %in% constants) {
      if(!literal(x[[3]]))stop('Nonliteral configuration rejected')
      eval(x,env);found<-c(found,name)
    }
  }
  if(!setequal(found,c(functions,constants))||anyDuplicated(found))stop('Missing/duplicate production declarations')
}
e<-new.env(parent=globalenv())
functions<-c('get_points','replace_na_with_quartile','filter_positive_coefficients','get_explanatory_vars',
 'calculate_weighted_prev_points','calculate_percentage_columns','train_points_gam','build_athlete_distribution','simulate_race_positions')
load_declarations(request$production_source,functions,c('race_types','wc_points','N_GAM_SAMPLES','POSITION_THRESHOLDS'),e)
load_declarations(request$parameter_source,'get_sport_params','SPORT_PARAMS',e)
for(n in c('log_info','log_warn','log_error'))assign(n,function(...)invisible(NULL),e)
e$NN_EVIDENCE_ENABLED<-FALSE;e$ENHANCED_LOGGING<-FALSE
settings<-e$get_sport_params('cross-country','Distance_F_Ind')
defaults<-e$get_sport_params('cross-country')
e$DECAY_LAMBDA<-defaults$decay_lambda
e$N_HISTORY_REQUIRED<-settings$n_history_required;e$GAM_FILL_WEIGHT_FACTOR<-settings$gam_fill_weight_factor
schema<-function(rows, max_date, cutoff = NULL) {
 if(!is.data.frame(rows)||nrow(rows)>160L||!nrow(rows)||any(!grepl('^synthetic:athlete:[0-9]+$',rows$ID)))stop('Synthetic history only, bounded row count')
 rows$Date<-as.Date(rows$Date)
 if(anyNA(rows$Date)||any(rows$Date>as.Date(max_date)))stop('History outside permitted prefix')
 available<-as.POSIXct(rows$available_at,format='%Y-%m-%dT%H:%M:%SZ',tz='UTC')
 limit<-if(is.null(cutoff))as.POSIXct(as.Date(max_date)+1,tz='UTC') else as.POSIXct(cutoff,format='%Y-%m-%dT%H:%M:%SZ',tz='UTC')
 if(anyNA(available)||is.na(limit)||any(available>=limit)||any(as.Date(available,tz='UTC')<rows$Date))stop('Unavailable/contradictory source labels')
 rows$points<-vapply(rows$Place,e$get_points,numeric(1))
 rows<-e$calculate_weighted_prev_points(rows)
 rows<-e$calculate_percentage_columns(rows)
 # Period and AltitudeCategory are supplied synthetic as-of state, not full-season relabels.
 rows
}
recipe<-list(settings=settings,preparation_decay_lambda=defaults$decay_lambda,source_constants=list(n_gam_samples=e$N_GAM_SAMPLES,thresholds=e$POSITION_THRESHOLDS),
 functions=setNames(lapply(functions,function(n)paste(deparse(e[[n]]),collapse='\n')),functions),
 environment=list(R=R.version.string,RNGkind=RNGkind(),thread_environment=as.list(Sys.getenv(c('OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS'))),mgcv=as.character(packageVersion('mgcv')),leaps=as.character(packageVersion('leaps')),dplyr=as.character(packageVersion('dplyr'))))
if(request$operation %in% c('select','inspect')) {
 answer<-list(recipe=recipe,policy='production-fixed-shared-no-search',top_level_executed=FALSE)
} else if(request$operation=='fit') {
 data<-schema(request$history,request$train_end)
 set.seed(request$seed)
 elapsed<-system.time(fit<-e$train_points_gam(data,'Distance_F_Ind','men'))[['elapsed']]
 if(is.null(fit)||!length(fit$features)||!all(is.finite(coef(fit$model))))stop('Actual automatic fit failed; no stand-in/fallback model')
 bundle<-list(fit=fit,source_sha256=request$source_sha256,parameter_sha256=request$parameter_sha256,training_sha256=request$training_sha256,recipe=recipe)
 saveRDS(bundle,request$model_output,version=3)
 answer<-list(selected_features=fit$features,coefficients=unname(coef(fit$model)),coefficient_names=names(coef(fit$model)),
  residual_sd=fit$residual_sd,fit_elapsed_ms=elapsed*1000,training_rows=nrow(data),recipe=recipe,
  rng_after=as.integer(.Random.seed))
} else {
 if(!request$variant %in% c('legacy','no_extra_adjustment'))stop('Unknown structural variant')
 bundle<-readRDS(request$model_input)
 if(!identical(bundle$source_sha256,request$source_sha256)||!identical(bundle$parameter_sha256,request$parameter_sha256)||!identical(bundle$training_sha256,request$training_sha256))stop('Fitted model provenance mismatch')
 if(!isTRUE(all.equal(as.numeric(coef(bundle$fit$model)),as.numeric(unlist(request$expected_coefficients)),tolerance=0))||!identical(as.character(bundle$fit$features),as.character(unlist(request$expected_features))))stop('Fitted coefficients/features differ from receipt')
 data<-schema(request$history,request$event$cutoff_date,request$event$cutoff_at)
 ids<-unlist(request$event$athlete_ids,use.names=FALSE)
 if(length(ids)!=8L||anyDuplicated(ids)||any(!grepl('^synthetic:athlete:[0-9]+$',ids)))stop('Synthetic eight-entry roster required')
 if(request$n_simulations<1L||request$n_simulations>128L)stop('Fixture simulation bound exceeded')
 set.seed(request$seed)
 distributions<-lapply(ids,function(id){
  latest<-data[data$ID==id,,drop=FALSE];latest<-latest[order(latest$Date,decreasing=TRUE),,drop=FALSE][1,,drop=FALSE]
  if(!nrow(latest)||anyNA(latest[,bundle$fit$features,drop=FALSE]))stop('Missing usable fixture features')
  prediction<-as.numeric(predict(bundle$fit$model,newdata=latest,type='response'))[1]
  e$build_athlete_distribution(id,'Distance_F_Ind',data,prediction,bundle$fit$residual_sd,
   n_history=settings$n_history_required,n_gam_samples=e$N_GAM_SAMPLES,gam_fill_weight_factor=settings$gam_fill_weight_factor,
   decay_lambda=settings$decay_lambda,reference_date=as.Date(request$event$date),today_race=list(Elevation=request$event$elevation,Period=request$event$period))
 })
 before<-distributions
 if(request$variant=='no_extra_adjustment')distributions<-lapply(distributions,function(d){
  d$mean<-pmax(0,pmin(100,d$unadjusted_mean));d$adjustment<-0;d$period_adj<-0;d$altitude_adj<-0;d
 })
 # Production observer hooks capture counts/RNG without consuming draws or changing declarations.
 counts<-NULL;rng_before<-NULL
 e$NN_EVIDENCE_ENABLED<-TRUE;e$NN_EVIDENCE<-list(event=list(id=request$event$event_id))
 e$nn_evidence_safe<-function(x)force(x)
 e$nn_evidence_rng_before<-function(){rng_before<<-as.integer(.Random.seed);invisible(NULL)}
 e$nn_evidence_counts<-function(athlete_ids,means,sds,position_counts,thresholds,n){
  frame<-data.frame(athlete_id=as.character(athlete_ids));for(i in seq_along(thresholds))frame[[paste0('top_',thresholds[i])]]<-as.integer(position_counts[,i])
  counts<<-frame;invisible(NULL)
 }
 predicted<-e$simulate_race_positions(distributions,request$n_simulations,e$POSITION_THRESHOLDS,settings$sd_scale_factor,settings$sd_min,settings$sd_max)
 if(nrow(predicted)!=length(ids)||is.null(counts))stop('Production simulation dropped entrants or counts absent')
 answer<-list(predictions=predicted,counts=counts,base_distributions=before,applied_distributions=distributions,rng_before=rng_before,
  n_simulations=request$n_simulations,recipe=recipe)
}
write_json(answer,args[2],auto_unbox=TRUE,digits=17,pretty=TRUE,null='null',na='null')
