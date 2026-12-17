# Supplied numeric scores/ranks only. No actual fit or random draw.
args <- commandArgs(trailingOnly=TRUE)
source(args[1]);suppressPackageStartupMessages(library(dplyr))
extract_sampler <- function(file) {
  expr <- Filter(function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name('simulate_race_positions')),as.list(parse(file)))
  stopifnot(length(expr)==1L)
  env <- new.env(parent=.GlobalEnv);eval(expr[[1]],env);env$simulate_race_positions
}
baseline <- extract_sampler(args[2]);instrumented <- extract_sampler(args[3])
# Stubs supply original columns and deterministic state advances. Every original
# sampler call is still accounted; ties.method must stay random in the source.
fixture_scores <- as.vector(matrix(c(3,2,1,2,3,1,1,2,3,3,3,3),nrow=3))
fixture_rank_columns <- matrix(c(1,2,3,2,1,3,3,2,1,1,3,2),nrow=3)
counts <- new.env();counts$rnorm<-0L;counts$rank<-0L
advance <- function() {s<-get('.Random.seed',.GlobalEnv);s[3]<-s[3]+1L;assign('.Random.seed',s,.GlobalEnv)}
rnorm <- function(n) {stopifnot(n==length(fixture_scores));counts$rnorm<-counts$rnorm+1L;advance();fixture_scores-rep(fixture_means,4)}
rank <- function(x,ties.method) {stopifnot(identical(ties.method,'random'));counts$rank<-counts$rank+1L;stopifnot(identical(as.numeric(x),as.numeric(-matrix(fixture_scores,nrow=3)[,counts$rank])));advance();fixture_rank_columns[,counts$rank]}
log_error <- function(x)stop(x)
fixture_means<-c(10,30,20)
dists <- lapply(seq_along(fixture_means),function(i)list(athlete_id=c('42','43','-110925')[i],mean=fixture_means[i],sd=1,n_actual_races=3,n_gam_fill=0,adjustment=0))
run <- function(fn,observer=NULL,omit=FALSE) {
  set.seed(1729);counts$rnorm<-0L;counts$rank<-0L
  call <- list(athlete_distributions=dists,n_simulations=4L,position_thresholds=c(1,3,5,10,30),sd_scale_factor=1,sd_min=1,sd_max=1,max_points=100)
  if(!omit)call$rank_observer<-observer
  result<-do.call(fn,call)
  list(table=serialize(result,NULL),rng=nn_rank_rng_state(),calls=c(counts$rnorm,counts$rank))
}
base <- run(baseline,omit=TRUE);off <- run(instrumented,omit=TRUE)
stopifnot(identical(base,off),identical(base$calls,c(1L,4L)),unserialize(base$table)$athlete_id[1]=='43')
# Generic lookup controls exercise aggregation only. B6 shared dated lookup is
# separately supplied below; this fake linear lookup is not a scoring rule.
context<-list(sex='M',actor_ids=c('42','43','-110925'),event_id='FICTIONAL_M_FINAL',component_type='STAGE_FINISH',projection_supported=TRUE,scope='SIMULATED_FULL_FINISHER_POOL',n_columns=4L,rule_body_sha256=paste(rep('a',64),collapse=''),shared_api_source_sha256=paste(rep('b',64),collapse=''),event_column_binding_ref='fixture:original-column-order')
for(k in c('lookup_context_sha256','canonical_model_source_sha256','executed_simulator_source_sha256','observer_source_sha256'))context[[k]]<-paste(rep('c',64),collapse='')
lookup_calls<-0L;captured<-NULL
linear_lookup<-function(ranks,ctx){lookup_calls<<-lookup_calls+1L;data.frame(rank=ranks,points=as.numeric(ranks),state='HYPOTHETICAL_PAYOFF',stringsAsFactors=FALSE)}
observer<-nn_make_component_rank_observer(context,linear_lookup,function(frame)captured<<-frame)
on<-run(instrumented,observer)
stopifnot(identical(base,on),lookup_calls==1L,nrow(captured)==3L,identical(captured$canonical_athlete_id,context$actor_ids),all(is.na(captured$p_start)),all(is.na(captured$conditional_mean_points)),all(is.na(captured$unconditional_mean_points)),all(!captured$joint_weekend_available))
stopifnot(!any(grepl('rank|scenario',names(captured))),all(captured$scope=='SIMULATED_FULL_FINISHER_POOL'))
# Nonblocking errors cannot add calls or change baseline table/RNG.
failed<-run(instrumented,function(ids,ranks)stop('supplied optional failure'))
stopifnot(identical(base,failed))
bad<-tryCatch({run(instrumented,function(ids,ranks)advance());FALSE},error=function(e)grepl('changed RNG',conditionMessage(e)))
stopifnot(bad,!identical(nn_rank_rng_state(),base$rng)) # no reset/restart permitted
bad_error<-tryCatch({run(instrumented,function(ids,ranks){advance();stop('failed after state change')});FALSE},error=function(e)grepl('changed RNG',conditionMessage(e)))
stopifnot(bad_error)
bad_input<-tryCatch({nn_observe_original_ranks(function(ids,ranks)assign('actor_ids',rev(ids),envir=parent.frame()),context$actor_ids,matrix(rep(1:3,4),nrow=3));FALSE},error=function(e)grepl('supplied input',conditionMessage(e)))
stopifnot(bad_input)
# Invalid original full-rank columns/order rejected; no synthetic replacement.
set.seed(1);bad_ranks<-matrix(rep(1,12),nrow=3)
stopifnot(inherits(try(observer(context$actor_ids,bad_ranks),silent=TRUE),'try-error'))
stopifnot(inherits(try(observer(rev(context$actor_ids),matrix(rep(1:3,4),nrow=3)),silent=TRUE),'try-error'))
for(kind in c('TOUR_FINAL_GC','SPRINT_QUALIFIER_WC','MASS_START_INTERMEDIATE_WC')) {
  c<-context;c$component_type<-kind
  obs<-nn_make_component_rank_observer(c,function(...)stop('unsupported must not call payoff API'),function(f)captured<<-f)
  stopifnot(identical(run(instrumented,obs),base),all(is.na(captured$model_full_finisher_pool_component_mean)),all(captured$state=='UNSUPPORTED_FORECAST_COMPONENT'))
}
# Sex is a distinct namespace even for identical local42.
c<-context;c$sex<-'L';c$event_id<-'FICTIONAL_L_FINAL'
invisible(run(instrumented,nn_make_component_rank_observer(c,linear_lookup,function(f)captured<<-f)))
stopifnot(captured$sex[1]=='L',captured$canonical_athlete_id[1]=='42')
# Aggregate writer is bounded, immutable and stores no column/rank dump.
output<-tempfile(fileext='.csv');writer<-nn_bounded_component_csv_sink(output);staged<-writer(captured)
stopifnot(!file.exists(output),file.exists(paste0(output,'.writing')));staged$commit()
readback<-read.csv(output,colClasses='character',check.names=FALSE)
stopifnot(nrow(readback)==3L,!any(grepl('rank|scenario',names(readback))),inherits(try(writer(captured),silent=TRUE),'try-error'))
unlink(output)
output<-tempfile(fileext='.csv');obs<-nn_make_component_rank_observer(context,linear_lookup,nn_bounded_component_csv_sink(output))
stopifnot(identical(run(instrumented,obs),base),file.exists(output),!file.exists(paste0(output,'.writing')));unlink(output)
stopifnot(inherits(try(nn_bounded_component_csv_sink(tempfile(),max_bytes=1L)(captured),silent=TRUE),'try-error'))
cat('PASS default/off/on/error table+RNG+call parity; typed keys; bounded aggregate; unsupported; no actual draws\n')
