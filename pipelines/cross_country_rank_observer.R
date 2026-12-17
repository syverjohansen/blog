# SOURCE ONLY. No sampler, ranking, fitting, table law, q scaling or publication.
nn_rank_rng_state <- function() {
  list(kind=RNGkind(), present=exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE),
       seed=if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)) serialize(get('.Random.seed',envir=.GlobalEnv),NULL,version=2) else NULL)
}

nn_observe_original_ranks <- function(observer, actor_ids, ranks_matrix) {
  before <- nn_rank_rng_state()
  original_ids <- actor_ids; original_ranks <- ranks_matrix
  failure <- NULL;value <- NULL
  tryCatch(value <- observer(actor_ids,ranks_matrix),error=function(e)failure <<- conditionMessage(e))
  # Never restore/reset seed to conceal an invalid observer or restart baseline.
  if(!identical(before,nn_rank_rng_state())) stop('Rank observer changed RNG; baseline continuation forbidden')
  if(!identical(original_ids,actor_ids)||!identical(original_ranks,ranks_matrix)) stop('Rank observer changed supplied input; continuation forbidden')
  # A bounded sink stages bytes first; publish its final filename only after
  # the computation/RNG guard. A failed stage remains preserved, never retried.
  if(is.null(failure)&&inherits(value,'nn_component_staged_capture')) {
    tryCatch(value$commit(),error=function(e)failure <<- conditionMessage(e))
    if(!identical(before,nn_rank_rng_state())) stop('Rank observer commit changed RNG; continuation forbidden')
  }
  if(!is.null(failure)) {
    message('Optional rank observer unavailable: ',substr(failure,1L,200L))
    return(invisible(list(state='failed_nonblocking',rng_unchanged=TRUE)))
  }
  invisible(list(state='captured',rng_unchanged=TRUE))
}

# payoff_api(ranks,context) returns a shared-API-projected lookup frame only:
# rank,points,state. It must not implement its own scoring table. Context binds
# explicit actor order/sex/event and shared API/rule/source/column handshake.
nn_make_component_rank_observer <- function(context, payoff_api, sink) {
  stopifnot(is.list(context),is.function(payoff_api),is.function(sink))
  required <- c('sex','actor_ids','event_id','component_type','scope','n_columns','projection_supported',
                'rule_body_sha256','shared_api_source_sha256','event_column_binding_ref','lookup_context_sha256',
                'canonical_model_source_sha256','executed_simulator_source_sha256','observer_source_sha256')
  if(!all(required %in% names(context))||!context$sex %in% c('M','L')||
     !identical(context$scope,'SIMULATED_FULL_FINISHER_POOL'))stop('Explicit hypothetical event/typed actor context required')
  if(!is.logical(context$projection_supported)||length(context$projection_supported)!=1L||is.na(context$projection_supported))stop('Explicit shared projection support required')
  ids <- context$actor_ids
  if(!is.character(ids)||!length(ids)||length(ids)>500L||anyNA(ids)||any(!nzchar(ids))||anyDuplicated(ids)||any(nchar(ids)>80L))stop('Bounded original typed actor order required')
  if(!is.numeric(context$n_columns)||length(context$n_columns)!=1L||!is.finite(context$n_columns)||context$n_columns<1||context$n_columns>100000||context$n_columns!=floor(context$n_columns))stop('Bounded original column count required')
  strings <- context[c('event_id','component_type','rule_body_sha256','shared_api_source_sha256','event_column_binding_ref','lookup_context_sha256','canonical_model_source_sha256','executed_simulator_source_sha256','observer_source_sha256')]
  if(any(!vapply(strings,function(x)is.character(x)&&length(x)==1L&&!is.na(x)&&nzchar(x)&&nchar(x)<=256L,logical(1))))stop('Source/rule/event/column handshake required')
  force(context);force(payoff_api);force(sink)
  function(actor_ids,ranks_matrix) {
    if(!identical(as.character(actor_ids),ids))stop('Original actor order changed')
    n <- length(ids)
    if(!is.matrix(ranks_matrix)||!is.numeric(ranks_matrix)||!identical(dim(ranks_matrix),c(as.integer(n),as.integer(context$n_columns))))stop('Invalid supplied original rank dimensions/values')
    # Validate each original column with O(field) scratch space; no sorting,
    # re-ranking or full-matrix copy/serialization.
    for(j in seq_len(ncol(ranks_matrix))) {
      column<-ranks_matrix[,j]
      if(anyNA(column)||any(!is.finite(column))||any(column<1|column>n)||any(column!=as.integer(column))||any(tabulate(as.integer(column),nbins=n)!=1L))stop('Original column is not full-field permutation')
    }
    supported <- context$component_type %in% c('STAGE_FINISH','ORDINARY_FINISH') && context$projection_supported
    lookup <- if(supported) payoff_api(seq_len(n),context) else
      data.frame(rank=seq_len(n),points=rep(NA_real_,n),state=rep('UNSUPPORTED_FORECAST_COMPONENT',n),stringsAsFactors=FALSE)
    # One shared-API projection per event; no per-draw IPC or re-ranking.
    if(!is.data.frame(lookup)||!all(c('rank','points','state') %in% names(lookup))||nrow(lookup)!=n||
       !is.numeric(lookup$rank)||anyNA(lookup$rank)||any(!is.finite(lookup$rank))||any(lookup$rank!=floor(lookup$rank))||!identical(as.integer(lookup$rank),seq_len(n))||!is.numeric(lookup$points)||
       any(!lookup$state %in% c('HYPOTHETICAL_PAYOFF','UNKNOWN','UNSUPPORTED_FORECAST_COMPONENT','SOURCE_CONFLICT'))||
       any(lookup$state=='HYPOTHETICAL_PAYOFF' & (!is.finite(lookup$points)|is.na(lookup$points)|lookup$points<0))||
       any(lookup$state!='HYPOTHETICAL_PAYOFF' & !is.na(lookup$points)))stop('Invalid shared API lookup projection')
    means <- rep(NA_real_,n);states <- rep(if(supported)'UNKNOWN' else 'UNSUPPORTED_FORECAST_COMPONENT',n)
    for(i in seq_len(n)) {
      counts <- tabulate(as.integer(ranks_matrix[i,]),nbins=n)
      used <- counts>0L
      if(all(lookup$state[used]=='HYPOTHETICAL_PAYOFF')) {
        means[i] <- sum(counts[used]*lookup$points[used])/ncol(ranks_matrix)
        states[i] <- 'HYPOTHETICAL_COMPONENT_MEAN'
      }
    }
    frame <- data.frame(sex=context$sex,canonical_athlete_id=ids,event_id=context$event_id,
      component_type=context$component_type,scope=context$scope,mean_basis='CONDITIONAL_ON_HYPOTHETICAL_FULL_FINISHER_POOL',n_columns=ncol(ranks_matrix),
      model_full_finisher_pool_component_mean=means,state=states,units='OFFICIAL_WC_POINTS',
      rule_body_sha256=context$rule_body_sha256,shared_api_source_sha256=context$shared_api_source_sha256,
      event_column_binding_ref=context$event_column_binding_ref,lookup_context_sha256=context$lookup_context_sha256,
      canonical_model_source_sha256=context$canonical_model_source_sha256,executed_simulator_source_sha256=context$executed_simulator_source_sha256,observer_source_sha256=context$observer_source_sha256,p_start=NA_real_,
      conditional_mean_points=NA_real_,unconditional_mean_points=NA_real_,joint_weekend_available=FALSE,complete_race_total=FALSE,official_results_claimed=FALSE,start_conditioned_forecast_available=FALSE,
      stringsAsFactors=FALSE)
    invisible(sink(frame)) # aggregate only; staged commit is finalized by RNG guard
  }
}

nn_bounded_component_csv_sink <- function(path,max_bytes=1048576L) {
  force(path);force(max_bytes)
  function(frame) {
    if(file.exists(path)||file.exists(paste0(path,'.writing')))stop('First component capture already exists')
    if(!dir.exists(dirname(path)))stop('Explicit aggregate output directory required')
    if(!is.data.frame(frame)||nrow(frame)>500L)stop('Aggregate row bound exceeded')
    con <- textConnection('lines','w',local=TRUE)
    tryCatch(write.csv(frame,con,row.names=FALSE,na=''),finally=close(con))
    raw <- charToRaw(paste0(paste(lines,collapse='\n'),'\n'))
    if(length(raw)>max_bytes)stop('Aggregate byte bound exceeded')
    temporary <- paste0(path,'.writing');out <- file(temporary,'wb')
    tryCatch(writeBin(raw,out),finally=close(out))
    structure(list(commit=function(){if(file.exists(path)||!file.rename(temporary,path))stop('Aggregate capture finalization failed');invisible(NULL)}),class='nn_component_staged_capture')
  }
}

# A normal preflight must verify the independent Python transport manifest
# before/after the model. Read the bounded projected files ONCE before sampling;
# this function never calls Python or consumes ranks outside the observer seam.
nn_observer_from_projected_files <- function(actor_file,payoff_file,expected,sink) {
  if(any(file.info(c(actor_file,payoff_file))$size>1048576L))stop('Projected metadata byte bound')
  actors<-read.csv(actor_file,colClasses='character',check.names=FALSE,stringsAsFactors=FALSE)
  payoff<-read.csv(payoff_file,colClasses='character',check.names=FALSE,stringsAsFactors=FALSE)
  metadata<-c('sex','event_id','component_type','scope','n_columns','projection_supported','rule_body_sha256','shared_api_source_sha256','context_sha256',
              'canonical_model_source_sha256','executed_simulator_source_sha256','observer_source_sha256','event_column_binding_ref')
  comparison_fields<-c('target_rule_season','source_event_day','scoring_policy','historical_source_season','target_rule_reference_date','field_mask_sha256','label_measure','target_rule_id')
  metadata<-c(metadata,intersect(comparison_fields,names(actors)))
  if(!nrow(actors)||nrow(actors)>500L||!all(c(metadata,'actor_index','actor_id') %in% names(actors))||
     !all(c(metadata,'rank','points','state') %in% names(payoff))||nrow(payoff)!=nrow(actors))stop('Invalid projected event/actor support')
  for(k in metadata)if(anyNA(actors[[k]])||length(unique(actors[[k]]))!=1L||any(payoff[[k]]!=actors[[k]][1]))stop('Projected context/type/source mismatch')
  for(k in c('context_sha256','canonical_model_source_sha256','executed_simulator_source_sha256','observer_source_sha256'))
    if(!identical(actors[[k]][1],expected[[k]]))stop('Independent projected source binding differs')
  for(k in intersect(c('sex','event_id',comparison_fields),names(expected)))
    if(!k %in% names(actors)||!identical(actors[[k]][1],expected[[k]]))stop('Independent projected event/rule binding differs')
  if(!identical(as.integer(actors$actor_index),seq_len(nrow(actors)))||anyDuplicated(actors$actor_id))stop('Original projected actor order differs')
  context<-as.list(actors[1,metadata]);context$n_columns<-as.numeric(context$n_columns);context$actor_ids<-actors$actor_id
  context$lookup_context_sha256<-context$context_sha256
  if(!context$projection_supported %in% c('true','false'))stop('Invalid shared projection support flag')
  context$projection_supported<-identical(context$projection_supported,'true')
  frame<-data.frame(rank=as.numeric(payoff$rank),points=as.numeric(ifelse(payoff$points=='',NA,payoff$points)),state=payoff$state,stringsAsFactors=FALSE)
  if(any(payoff$points!='' & is.na(frame$points))||any(!is.na(frame$points)&!is.finite(frame$points)))stop('Invalid projected payoff number')
  nn_make_component_rank_observer(context,function(ranks,ctx)frame,sink)
}

# Optional normal-caller preparation is guarded as well as the post-rank call.
# Errors with unchanged RNG/input merely leave this optional export unavailable.
nn_prepare_point_observer <- function(factory, gender, race_index, race,
                                       requested_actor_ids, athlete_distributions, reference_date) {
  before <- nn_rank_rng_state()
  original <- list(gender,race_index,race,requested_actor_ids,athlete_distributions,reference_date)
  failure <- NULL; observer <- NULL
  tryCatch({
    if(!is.function(factory))stop('Point observer factory must be a function')
    observer <- factory(gender,race_index,race,requested_actor_ids,athlete_distributions,reference_date)
    if(!is.null(observer)&&!is.function(observer))stop('Point observer must be a function or NULL')
  },error=function(e)failure <<- conditionMessage(e))
  if(!identical(before,nn_rank_rng_state()))stop('Point observer preparation changed RNG; baseline continuation forbidden')
  if(!identical(original,list(gender,race_index,race,requested_actor_ids,athlete_distributions,reference_date)))stop('Point observer preparation changed input; continuation forbidden')
  if(!is.null(failure)) {
    message('Optional point observer preparation unavailable: ',substr(failure,1L,200L))
    return(NULL)
  }
  observer
}

# Each supplied binding is independently preflighted/pinned by the source owner.
# This adapter checks its literal per-event mapping and actor mask, not primary
# history cells, historical issuance or participation/finish authority.
nn_point_observer_factory <- function(bindings) {
  if(!is.list(bindings)||!length(bindings)||is.null(names(bindings))||anyDuplicated(names(bindings)))stop('Explicit unique per-event bindings required')
  force(bindings)
  function(gender,race_index,race,requested_actor_ids,athlete_distributions,reference_date) {
    sex <- switch(gender,men='M',ladies='L',stop('Explicit normal gender required'))
    key <- paste(sex,race_index,sep=':');binding<-bindings[[key]]
    if(is.null(binding))stop('No supplied binding for normal event')
    if(!identical(binding$sex,sex)||!identical(as.integer(binding$race_index),as.integer(race_index))||
       !is.character(binding$event_id)||length(binding$event_id)!=1L||!nzchar(binding$event_id))stop('Event/sex/index binding differs')
    if(!is.data.frame(race)||nrow(race)!=1L||!is.list(binding$race)||
       !identical(names(binding$race),names(race))||
       !all(vapply(names(race),function(k)identical(as.character(race[[k]]),as.character(binding$race[[k]])),logical(1))))stop('Literal model race row differs')
    ids<-requested_actor_ids
    if(!is.character(ids)||!length(ids)||length(ids)>500L||anyNA(ids)||any(!grepl('^-?[1-9][0-9]*$',ids))||anyDuplicated(ids)||length(athlete_distributions)!=length(ids))stop('Explicit requested actor field required')
    valid<-logical(length(ids));locations<-rep(NA_real_,length(ids))
    for(j in seq_along(ids)) {
      d<-athlete_distributions[[j]]
      # Same validity checks as the existing sampler, without altering admission.
      valid[j]<-!is.null(d)&&!is.null(d$athlete_id)&&!is.na(d$athlete_id)&&!is.null(d$mean)&&!is.na(d$mean)&&!is.null(d$sd)&&!is.na(d$sd)
      if(valid[j]) {
        if(!identical(as.character(d$athlete_id),ids[j])||!is.numeric(d$mean)||length(d$mean)!=1L||!is.finite(d$mean))stop('Distribution/field legacy location differs')
        locations[j]<-d$mean
      }
    }
    if(!all(valid))stop('Declared comparison field cannot shrink to valid distributions')
    meta<-binding$metadata
    hashes<-c('source_context_sha256','prefix_receipt_sha256','field_mask_sha256')
    context_fields<-c('target_rule_season','source_event_day','scoring_policy','historical_source_season','target_rule_reference_date','label_measure','target_rule_id')
    if(!is.list(meta)||!identical(sort(names(meta)),sort(unique(c(hashes,'cutoff_exclusive',context_fields))))||
       !all(vapply(meta[hashes],function(v)is.character(v)&&length(v)==1L&&!is.na(v)&&grepl('^[0-9a-f]{64}$',v),logical(1)))||
       !is.character(meta$cutoff_exclusive)||length(meta$cutoff_exclusive)!=1L||is.na(meta$cutoff_exclusive)||
       !grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$',meta$cutoff_exclusive)||is.na(as.Date(meta$cutoff_exclusive))||
       !all(vapply(meta[context_fields],function(v)is.character(v)&&length(v)==1L&&!is.na(v),logical(1)))||
       !grepl('^[0-9]{4}/[0-9]{2}$',meta$target_rule_season)||
       !grepl('^[0-9]{4}-[0-9]{2}-[0-9]{2}$',meta$source_event_day)||is.na(as.Date(meta$source_event_day))||
       !identical(as.character(reference_date),meta$cutoff_exclusive)||as.Date(meta$cutoff_exclusive)>as.Date(meta$source_event_day))stop('Explicit actual source cutoff/context/rule binding required')
    sink<-nn_bounded_component_csv_sink(binding$output)
    paired_sink<-function(frame) {
      if(!identical(frame$sex,rep(sex,sum(valid)))||!identical(frame$event_id,rep(binding$event_id,sum(valid)))||
         !identical(frame$canonical_athlete_id,ids[valid]))stop('Projected actual model field/event differs')
      # Full declared comparison field only; no smaller-opponent reranking.
      rows<-frame;rownames(rows)<-NULL
      rows$modelled_row<-valid
      rows$legacy_performance_location<-locations
      rows$legacy_units<-'legacy_surrogate'
      rows$award_units<-'official_wc_points'
      rows$p_classified_given_start<-NA_real_
      rows$participation_authority<-'UNKNOWN';rows$finish_status_authority<-'UNKNOWN'
      rows$requested_actor_count<-length(ids);rows$modelled_actor_count<-sum(valid)
      rows$race_index<-race_index
      rows$forecast_cutoff_exclusive<-paste0(meta$cutoff_exclusive,'T00:00:00Z')
      for(k in names(meta))rows[[k]]<-meta[[k]]
      rows$prefix_evidence_scope<-'EXTERNAL_PINNED_RECEIPT_NOT_REPARSED_BY_OBSERVER'
      rows$issued_forecast_authority<-'NOT_ESTABLISHED_BY_OBSERVER'
      rows$generated_at<-format(Sys.time(),'%Y-%m-%dT%H:%M:%OS6Z',tz='UTC')
      sink(rows)
    }
    expected<-binding$expected
    expected$sex<-sex;expected$event_id<-binding$event_id
    for(k in unique(c(context_fields,'field_mask_sha256')))expected[[k]]<-meta[[k]]
    nn_observer_from_projected_files(binding$actor_file,binding$payoff_file,expected,paired_sink)
  }
}
