# Side-channel evidence capture. No random draws, refits or changes to return values.
NN_EVIDENCE_ENABLED <- nzchar(Sys.getenv('NORDIC_MODEL_EVIDENCE_ROOT', ''))
NN_EVIDENCE <- new.env(parent=emptyenv())
NN_EVIDENCE$fits <- list(); NN_EVIDENCE$errors <- character(); NN_EVIDENCE$event <- NULL
nn_evidence_safe <- function(action) {
  tryCatch(force(action), error=function(e) {
    NN_EVIDENCE$errors <- c(NN_EVIDENCE$errors, conditionMessage(e)); invisible(NULL)
  })
}
nn_evidence_root <- function() {
  root <- Sys.getenv('NORDIC_MODEL_EVIDENCE_ROOT'); dir.create(root, recursive=TRUE, showWarnings=FALSE); root
}
nn_rows <- function(df, columns) {
  if (is.null(df) || !nrow(df)) return(list())
  df <- as.data.frame(df[,intersect(columns,names(df)),drop=FALSE])
  lapply(seq_len(nrow(df)), function(i) as.list(df[i,,drop=FALSE]))
}
nn_history_columns <- c('ID','Date','Season','Race','City','Distance','Technique','MS','Place','Period','AltitudeCategory','points')
nn_evidence_fit <- function(gender, race_type, model, selected_features, filtered_data, candidate_features=selected_features) {
  key <- paste(gender,race_type,sep='_'); root <- nn_evidence_root()
  dir.create(file.path(root,'models'),showWarnings=FALSE)
  name <- paste0('models/',key,'.rds'); saveRDS(model,file.path(root,name),version=3)
  serialized_sha256 <- digest::digest(file=file.path(root,name),algo='sha256',serialize=FALSE)
  used <- if(is.null(model$na.action)) seq_len(nrow(filtered_data)) else setdiff(seq_len(nrow(filtered_data)), as.integer(model$na.action))
  co <- stats::coef(model)
  NN_EVIDENCE$fits[[key]] <- list(
    fit_id=key, serialized_path=name, serialized_sha256=serialized_sha256, model_class=class(model), selected_features=selected_features,candidate_features=candidate_features,
    coefficient_representation='mgcv_basis_coefficients_not_feature_slopes',
    response_scale=list(family=model$family$family,link=model$family$link,unit='placing_points'),
    coefficients=lapply(seq_along(co),function(i)list(term=names(co)[i],value=unname(co[i]))),
    formula=paste(deparse(stats::formula(model)),collapse=' '),
    smooths=lapply(model$smooth,function(s)list(label=s$label,variables=s$term,basis_class=class(s),
      basis_dimension=s$bs.dim,first_coefficient=s$first.para,last_coefficient=s$last.para)),
    training_rows=nn_rows(filtered_data[used,,drop=FALSE],c(nn_history_columns,selected_features)),
    training_rows_scope='Rows after original GAM na.action; feature selection used the full filtered cohort.',
    selection_rows=nn_rows(filtered_data,c('ID','Date','Season','Race',candidate_features,'points')))
}
nn_evidence_begin_event <- function(race, gender, race_type, active_parameters, startlist) {
  url <- as.character(race$Startlist[1]); m <- regexec('[?&]raceid=([0-9]+)',url); hits<-regmatches(url,m)[[1]]
  if(length(hits)!=2L) stop('Event lacks explicit FIS raceid; do not infer from sport/date')
  NN_EVIDENCE$event <- list(event_id=paste0('fis:CC:',hits[2],':final'),source_namespace='FIS:CC',
    source_event_id=hits[2],stage='final',variant_id=paste0('xc-individual:',tolower(gsub('_','-',race_type))),
    race_type=race_type,gender=gender,source_url=url,
    schedule=nn_rows(race,c('Date','Startlist','Sex','City','Country','Distance','Technique','MS','Period','Elevation','Race'))[[1]],
    active_parameters=active_parameters,fit_id=paste(gender,race_type,sep='_'),
    roster=nn_rows(startlist,c('ID','Skier','Nation','FIS_Code','FISCode','In_FIS_List')),
    athlete_inputs=list(),distributions=list())
}
nn_evidence_input <- function(id, features, gam_prediction, gam_residual_sd, selected_features) {
  allowed <- unique(c('ID','Date','Season','Race','Distance','Technique','MS','points',selected_features,
    grep('(^Pelo$|_Pelo$|_Pelo_pct$|^Pelo_pct$)',names(features),value=TRUE),'prev_points_weighted'))
  NN_EVIDENCE$event$athlete_inputs[[as.character(id)]] <- list(raw_transformed_input=nn_rows(features,allowed),
    gam_prediction=unname(gam_prediction),gam_residual_sd=gam_residual_sd,
    input_scope='Latest historical feature row actually passed to predict, not a fabricated current-event input',
    feature_input_status=if(nrow(features))'observed' else 'not_recorded',
    feature_input_reason=if(nrow(features))NULL else 'No historical feature row; original runtime used median fallback')
}
nn_condition_tests <- function(history, points, weights, today_race) {
  compute <- function(column,target) {
    eligible<-nrow(history)>=6 && !is.null(today_race) && column %in% names(history)
    same<-if(eligible) history[[column]]==target else rep(FALSE,nrow(history))
    eligible<-eligible && !anyNA(same) && sum(same)>=3 && sum(!same)>=3 && all(is.finite(points)) && all(is.finite(weights))
    p<-NULL
    if(eligible) p<-tryCatch(stats::t.test(points[same],points[!same])$p.value,error=function(e)NULL)
    list(eligible=isTRUE(eligible),p_value=if(is.null(p)||!is.finite(p))NULL else unname(p),applied=isTRUE(!is.null(p)&&is.finite(p)&&p<.05))
  }
  period<-if(!is.null(today_race$Period)&&!is.na(today_race$Period))today_race$Period else 3
  altitude<-if(!is.null(today_race$Elevation)&&!is.na(today_race$Elevation)&&today_race$Elevation>=1300)1 else 0
  list(period=compute('Period',period),altitude=compute('AltitudeCategory',altitude))
}
nn_evidence_distribution <- function(id, history, all_points, all_weights, n_history, n_fill, n_gam,
                                     mean, sd, base_mean, period_adj, altitude_adj, adjustment, today_race) {
  n_actual<-nrow(history); total<-sum(all_weights); normalized<-all_weights/total
  kinds<-c(rep('history',n_actual),rep('gam_fill',n_fill),rep('gam_variance',n_gam))
  finite<-length(all_points)>0 && length(all_points)==length(all_weights) && is.finite(total) && total>0 && all(is.finite(all_weights)) && all(all_weights>=0) && all(is.finite(normalized)) && all(is.finite(all_points))
  part<-function(kind)if(finite)sum(all_points[kinds==kind]*normalized[kinds==kind]) else NULL
  hpart<-part('history');fpart<-part('gam_fill');vpart<-part('gam_variance')
  fallback<-if(finite)base_mean-sum(hpart,fpart,vpart) else base_mean
  if(!finite){hpart<-NULL;fpart<-NULL;vpart<-NULL}
  samples<-lapply(seq_along(all_points),function(i)list(sample_index=i,history_row_index=if(kinds[i]=='history')i else NULL,kind=kinds[i],points=all_points[i],weight=all_weights[i],
    normalized_weight=if(finite)normalized[i] else NULL,contribution=if(finite)all_points[i]*normalized[i] else NULL))
  NN_EVIDENCE$event$distributions[[as.character(id)]] <- list(
    athlete_id=id,history=nn_rows(history,nn_history_columns),weighted_samples=samples,
    history_count=n_actual,gam_fill_count=n_fill,gam_variance_count=n_gam,
    base_mean=base_mean,mean=mean,raw_sd=sd,adjustment=adjustment,
    components=list(history=hpart,gam_fill=fpart,gam_variance=vpart,fallback=fallback,
      period=period_adj,altitude=altitude_adj,mean_clamp=mean-(base_mean+period_adj+altitude_adj)),
    component_status=if(finite)'observed' else 'incomplete_fallback',unit='placing_points',
    condition_tests=nn_condition_tests(history,head(all_points,n_actual),head(all_weights,n_actual),today_race),
    condition_context=list(target_period=if(is.null(today_race$Period))NULL else today_race$Period,
      target_elevation_m=if(is.null(today_race$Elevation))NULL else today_race$Elevation,
      gate='Unweighted Welch p<0.05 with at least3 rows per group; adjustments relative to historical weighted mean'))
}
nn_evidence_rng_before <- function() {
  NN_EVIDENCE$event$rng_before <- as.list(unname(get('.Random.seed',envir=.GlobalEnv)))
}
nn_evidence_counts <- function(ids, means, scaled_sds, position_counts, thresholds, simulations) {
  NN_EVIDENCE$event$simulation <- list(participant_order=as.list(unname(ids)),means=as.list(unname(means)),
    simulation_sds=as.list(unname(scaled_sds)),thresholds=as.list(thresholds),simulations=simulations,
    counts=lapply(seq_along(ids),function(i)list(athlete_id=unname(ids[i]),counts=as.list(unname(position_counts[i,])))),
    rng_state_before=NN_EVIDENCE$event$rng_before,
    rng_state_after=as.list(unname(get('.Random.seed',envir=.GlobalEnv))),
    seed=SIMULATION_SEED,rng_kind=as.list(RNGkind()),tie_rule='rank(-score, ties.method=random)',
    score_bounds=c(0,100))
}
nn_evidence_end_event <- function() {
  root<-nn_evidence_root(); e<-NN_EVIDENCE$event
  if(is.null(e))stop('No active event for export')
  e$model<-NN_EVIDENCE$fits[[e$fit_id]]
  if(is.null(e$model))stop('No retained fitted model for event')
  dir.create(file.path(root,'events'),showWarnings=FALSE)
  jsonlite::write_json(e,file.path(root,'events',paste0(e$source_event_id,'.json')),
    auto_unbox=TRUE,pretty=TRUE,digits=NA,na='null',null='null')
  NN_EVIDENCE$event<-NULL
  nn_evidence_finish(completed=FALSE)
}
nn_evidence_finish <- function(completed=TRUE) {
  jsonlite::write_json(list(completed=completed,errors=as.list(NN_EVIDENCE$errors),
    environment=list(BLAS=unname(extSoftVersion()['BLAS']),R_version=as.character(getRversion()),platform=R.version$platform,
      packages=as.list(vapply(c('dplyr','mgcv','leaps','jsonlite','digest'),function(x)as.character(utils::packageVersion(x)),character(1))))),
    file.path(nn_evidence_root(),'capture-status.json'),auto_unbox=TRUE,pretty=TRUE,null='null')
}
