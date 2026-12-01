# Separate observed-field development adapter. Load declarations only, never top-level scripts.
suppressPackageStartupMessages({library(dplyr);library(mgcv);library(leaps);library(jsonlite)})
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=2)stop('request/output required')
r<-fromJSON(args[1],simplifyVector=TRUE)
if(!identical(r$manifest$role,'development_smoke_not_final')||!isTRUE(r$manifest$diagnostic_only)||r$n_simulations!=1000L)stop('One development smoke only')
literal<-function(x){if(is.atomic(x)||is.null(x))return(TRUE);is.call(x)&&as.character(x[[1]])%in%c('c','list')&&all(vapply(as.list(x)[-1L],literal,logical(1)))}
load_declarations<-function(path,functions,constants,env){
 found<-character()
 for(x in parse(path,keep.source=FALSE)){
  if(!is.call(x)||!identical(x[[1]],as.name('<-'))||!is.symbol(x[[2]]))next
  name<-as.character(x[[2]])
  if(name%in%functions){if(!is.call(x[[3]])||!identical(x[[3]][[1]],as.name('function')))stop('Expected function declaration');eval(x,env);found<-c(found,name)}
  else if(name%in%constants){if(!literal(x[[3]]))stop('Nonliteral configuration');eval(x,env);found<-c(found,name)}
 }
 if(!setequal(found,c(functions,constants))||anyDuplicated(found))stop('Missing/duplicate declarations')
}
e<-new.env(parent=globalenv())
functions<-c('get_points','filter_positive_coefficients','get_explanatory_vars','train_points_gam','build_athlete_distribution','simulate_race_positions')
load_declarations(r$production_source,functions,c('race_types','wc_points','N_GAM_SAMPLES','POSITION_THRESHOLDS'),e)
load_declarations(r$parameter_source,'get_sport_params','SPORT_PARAMS',e)
for(n in c('log_info','log_warn','log_error'))assign(n,function(...)invisible(NULL),e)
e$NN_EVIDENCE_ENABLED<-FALSE;e$ENHANCED_LOGGING<-FALSE
history<-read.csv(r$history_csv,stringsAsFactors=FALSE,colClasses=c(ID='character',Date='character'),na.strings=c('','NA'))
history$Date<-as.Date(history$Date);cutoff<-as.Date(r$event_date);ids<-as.character(r$athlete_ids)
if(anyNA(history$Date)||any(history$Date>=cutoff)||length(ids)!=111||anyDuplicated(ids))stop('Temporal/cohort gate')
if(any(c('Elo','Distance_Elo','status','event_place','event_points')%in%names(history)))stop('Forbidden predictor input')
settings<-e$get_sport_params('cross-country','Distance_F_Ind')
set.seed(r$seed)
fit_started<-proc.time()[['elapsed']]
fit<-e$train_points_gam(history,'Distance_F_Ind','men')
fit_seconds<-proc.time()[['elapsed']]-fit_started
if(is.null(fit)||!length(fit$features)||any(!is.finite(coef(fit$model))))stop('Actual automatic fit failed; no stand-in/retry')
if(any(fit$features%in%c('Place','points','Elo','ID','Date','Period','AltitudeCategory')))stop('Outcome or unexpected learned predictor')
saveRDS(list(fit=fit,settings=settings,source_sha256=r$source_hash,history_sha256=r$history_hash,seed=r$seed),r$model_output,version=3)
coefs_before<-coef(fit$model);features_before<-fit$features
fallback_ids<-character();missing_ids<-character();latest_dates<-character();predictions<-list()
# Build once: both arms share exactly the same real learned fit and stochastic fills.
set.seed(r$seed+1L)
distributions<-lapply(ids,function(id){
 latest<-history[history$ID==id,,drop=FALSE];latest<-latest[order(latest$Date,decreasing=TRUE),,drop=FALSE];latest<-head(latest,1)
 prediction<-NA_real_
 if(nrow(latest)){
  latest_dates<<-c(latest_dates,as.character(latest$Date))
  prediction<-tryCatch(as.numeric(predict(fit$model,newdata=latest,type='response'))[1],error=function(x)NA_real_)
 }else missing_ids<<-c(missing_ids,id)
 if(!is.finite(prediction)){prediction<-median(history$points,na.rm=TRUE);fallback_ids<<-c(fallback_ids,id)}
 if(!is.finite(prediction))stop('No usable prefix fallback')
 predictions[[id]]<<-prediction
 e$build_athlete_distribution(id,'Distance_F_Ind',history,prediction,fit$residual_sd,
  n_history=settings$n_history_required,n_gam_samples=e$N_GAM_SAMPLES,gam_fill_weight_factor=settings$gam_fill_weight_factor,
  decay_lambda=settings$decay_lambda,reference_date=cutoff,today_race=list(Elevation=r$elevation,Period=r$period))
})
no_extra<-lapply(distributions,function(d){d$mean<-pmax(0,pmin(100,d$unadjusted_mean));d$adjustment<-0;d$altitude_adj<-0;d$period_adj<-0;d})
if(!all(vapply(seq_along(ids),function(i){a<-distributions[[i]];b<-no_extra[[i]];identical(a$athlete_id,b$athlete_id)&&identical(a$sd,b$sd)&&identical(a$n_actual_races,b$n_actual_races)&&identical(a$n_gam_fill,b$n_gam_fill)&&identical(a$unadjusted_mean,b$unadjusted_mean)},logical(1))))stop('Arms differ outside mean ablation')
# Existing pure observer hooks; no extra draws.
e$NN_EVIDENCE_ENABLED<-TRUE;e$NN_EVIDENCE<-list(event=list(id='historical-development-trondheim'))
e$nn_evidence_safe<-function(x)force(x)
counts<-NULL;rng_before<-NULL
e$nn_evidence_rng_before<-function(){rng_before<<-as.integer(.Random.seed);invisible(NULL)}
e$nn_evidence_counts<-function(athlete_ids,means,sds,position_counts,thresholds,n){frame<-data.frame(athlete_id=as.character(athlete_ids));for(i in seq_along(thresholds))frame[[paste0('top_',thresholds[i])]]<-as.integer(position_counts[,i]);counts<<-frame;invisible(NULL)}
run_arm<-function(d){
 set.seed(r$seed+2L);counts<<-NULL;rng_before<<-NULL
 started<-proc.time()[['elapsed']]
 p<-e$simulate_race_positions(d,r$n_simulations,e$POSITION_THRESHOLDS,settings$sd_scale_factor,settings$sd_min,settings$sd_max)
 if(nrow(p)!=length(ids)||is.null(counts)||!setequal(counts$athlete_id,ids))stop('Full field lost')
 list(distributions=d,probabilities=p,counts=counts,rng_before=rng_before,rng_after=as.integer(.Random.seed),latency_seconds=proc.time()[['elapsed']]-started)
}
a<-run_arm(distributions);b<-run_arm(no_extra)
if(!identical(a$rng_before,b$rng_before)||!identical(coef(fit$model),coefs_before)||!identical(fit$features,features_before))stop('Fit/RNG parity failed')
fit_summary<-list(fits=1,training_route_rows=sum(with(history,Distance!='Sprint'&Technique=='F'&MS==0)),fit_nobs=as.integer(nobs(fit$model)),selected_feature_count=length(fit$features),automatic_selection='source_BIC_positive_filter_REML',fit_seconds=fit_seconds,parameters=settings,preparation_decay_lambda=r$preparation_decay_lambda,calibration='identity',hyperparameter_search='none',parameter_generation_note='source_generated2026-03-20_postdates_development_event')
coverage<-list(total=length(ids),forecasted=length(ids),missing_any_prefix_history_count=length(missing_ids),missing_any_prefix_history_ids=missing_ids,median_fallback_count=length(fallback_ids),median_fallback_ids=fallback_ids,needing_GAM_fill_count=sum(vapply(distributions,function(d)d$n_gam_fill>0,logical(1))),complete_target_history_count=sum(vapply(distributions,function(d)d$n_gam_fill==0,logical(1))),feature_latest_max_date=max(latest_dates))
parity<-list(one_fit_shared=TRUE,same_learned_features_coefficients=TRUE,same_base_distributions_and_fills=TRUE,same_raw_SD_and_history_counts=TRUE,same_simulator_seed=TRUE,same_rng_before=identical(a$rng_before,b$rng_before),same_rng_after=identical(a$rng_after,b$rng_after),only_extra_mean_ablation=TRUE,gate_fired_count=sum(vapply(distributions,function(d)d$adjustment!=0,logical(1))),period_gate_nonzero_count=sum(vapply(distributions,function(d)d$period_adj!=0,logical(1))),altitude_gate_nonzero_count=sum(vapply(distributions,function(d)d$altitude_adj!=0,logical(1))))
answer<-list(arms=list(current_extra_mean=a,no_extra_mean=b),n_simulations=r$n_simulations,fit_summary=fit_summary,coverage=coverage,parity=parity,private_selected_features=fit$features,private_coefficients=coef(fit$model),private_GAM_predictions=predictions,environment=list(R=R.version.string,mgcv=as.character(packageVersion('mgcv')),leaps=as.character(packageVersion('leaps')),threads=as.list(Sys.getenv(c('OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','VECLIB_MAXIMUM_THREADS')))))
write_json(answer,args[2],auto_unbox=TRUE,digits=17,pretty=TRUE,null='null',na='null')
