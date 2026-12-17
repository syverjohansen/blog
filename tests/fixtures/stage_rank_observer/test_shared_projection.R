args<-commandArgs(trailingOnly=TRUE);source(args[1])
expected<-list(context_sha256=args[4],canonical_model_source_sha256=args[5],executed_simulator_source_sha256=args[6],observer_source_sha256=args[7])
observer<-nn_observer_from_projected_files(args[2],args[3],expected,nn_bounded_component_csv_sink(args[8]))
# These are supplied original rank columns, not generated/re-ranked here.
ranks<-matrix(c(1,2,3,3,1,2,2,3,1,1,3,2),nrow=3)
set.seed(1729);before<-nn_rank_rng_state();status<-nn_observe_original_ranks(observer,c('42','43','-110925'),ranks)
stopifnot(status$state=='captured',identical(before,nn_rank_rng_state()))
rows<-read.csv(args[8],colClasses='character',check.names=FALSE)
stopifnot(nrow(rows)==3,identical(rows$canonical_athlete_id,c('42','43','-110925')),all(rows$p_start==''),all(rows$conditional_mean_points==''),all(rows$unconditional_mean_points==''),all(rows$joint_weekend_available=='FALSE'))
if(args[9]=='STAGE_FINISH') {
 stopifnot(all(rows$state=='HYPOTHETICAL_COMPONENT_MEAN'),as.numeric(rows$model_full_finisher_pool_component_mean[1])==47.75,as.numeric(rows$model_full_finisher_pool_component_mean[2])==46.25,as.numeric(rows$model_full_finisher_pool_component_mean[3])==47)
} else if(args[9]=='ORDINARY_FINISH') {
 stopifnot(all(rows$state=='HYPOTHETICAL_COMPONENT_MEAN'),identical(as.numeric(rows$model_full_finisher_pool_component_mean),c(96.25,93.75,95)))
} else stopifnot(all(rows$model_full_finisher_pool_component_mean==''),all(rows$state=='UNSUPPORTED_FORECAST_COMPONENT'))
cat('PASS shared context-only projection -> original ranks -> bounded hypothetical aggregate; no q/start/game/GC claim\n')
