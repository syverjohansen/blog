# Supplied inputs through ACTUAL normal per-event function. No actual fits/draws.
a<-commandArgs(trailingOnly=TRUE);source(a[1]);suppressPackageStartupMessages(library(dplyr))
extract_function<-function(file,name) {
 expressions<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name(name)),as.list(parse(file)))
 stopifnot(length(expressions)==1L);env<-new.env(parent=.GlobalEnv);eval(expressions[[1]],env);env[[name]]
}
baseline<-extract_function(a[2],'predict_races_simulation');current<-extract_function(a[3],'predict_races_simulation')
simulate_race_positions<-extract_function(a[3],'simulate_race_positions');determine_race_type_key<-extract_function(a[3],'determine_race_type_key')
sex<-a[11];gender<-if(sex=='M')'men' else 'ladies';ids<-c('42','43','-110925');means<-c(10,30,20)
scores<-matrix(c(3,2,1,2,3,1,1,2,3,3,3,3),nrow=3);ranks<-matrix(c(1,2,3,2,1,3,3,2,1,1,3,2),nrow=3)
counts<-new.env();counts$fit<-0L;counts$normal<-0L;counts$rank<-0L
advance<-function(){s<-get('.Random.seed',.GlobalEnv);s[3]<-s[3]+1L;assign('.Random.seed',s,.GlobalEnv)}
exclude_last<-FALSE
rnorm<-function(n){fixture_n<-if(exclude_last)2L else 3L;stopifnot(n==fixture_n*4L);counts$normal<-counts$normal+1L;advance();as.vector(scores[seq_len(fixture_n),])-rep(means[seq_len(fixture_n)],4)}
rank<-function(x,ties.method){stopifnot(identical(ties.method,'random'));counts$rank<-counts$rank+1L;advance();if(exclude_last)matrix(c(1,2,2,1,2,1,1,2),nrow=2)[,counts$rank] else ranks[,counts$rank]}
log_info<-log_warn<-function(...)invisible(NULL);log_error<-function(x)stop(x)
wc_points<-1;get_points<-function(...)1
add_period_column<-add_altitude_category<-calculate_weighted_prev_points<-calculate_percentage_columns<-function(x)x
train_points_gam<-function(...){counts$fit<-counts$fit+1L;NULL}
build_athlete_distribution<-function(athlete_id,...) {
 j<-match(athlete_id,ids);if(exclude_last&&j==3L)return(NULL)
 list(athlete_id=athlete_id,mean=means[j],sd=1,n_actual_races=3,n_gam_fill=0,adjustment=0)
}
get_sport_params<-function(...)list(n_history_required=10,gam_fill_weight_factor=.25,decay_lambda=.002,sd_scale_factor=1,sd_min=1,sd_max=1)
N_SIMULATIONS<-4L;POSITION_THRESHOLDS<-c(1,3,5,10,30);SD_SCALE_FACTOR<-SD_MIN<-SD_MAX<-1;LOGICAL_DATE<-as.Date('2024-12-15')
race<-data.frame(distance='20',technique='C',ms=1,altitude=1200,period=1,Pursuit=0,stringsAsFactors=FALSE)
startlist<-data.frame(ID=ids,FIS_Code=c('fixture1','fixture2','fixture3'),Skier=paste('Fictional',ids),Nation='FIX',Race1_Prob=c(1,.4,.8),stringsAsFactors=FALSE)
chrono<-data.frame(ID='42',Date='2024-12-01',Place=1,stringsAsFactors=FALSE)
expected<-list(context_sha256=a[6],canonical_model_source_sha256=a[7],executed_simulator_source_sha256=a[8],observer_source_sha256=a[9])
actors<-read.csv(a[4],colClasses='character',check.names=FALSE)
LOGICAL_DATE<-as.Date(actors$source_event_day[1])
context_fields<-c('target_rule_season','source_event_day','scoring_policy','historical_source_season','target_rule_reference_date','label_measure','target_rule_id')
metadata<-c(list(source_context_sha256=paste(rep('a',64),collapse=''),prefix_receipt_sha256=paste(rep('b',64),collapse=''),field_mask_sha256=actors$field_mask_sha256[1],cutoff_exclusive=as.character(LOGICAL_DATE)),as.list(actors[1,context_fields]))
binding<-list(sex=sex,race_index=1L,event_id=paste0('FICTIONAL_',sex,'_FINAL'),race=as.list(race),actor_file=a[4],payoff_file=a[5],expected=expected,output=file.path(a[10],'paired.csv'),metadata=metadata)
factory<-function(b)nn_point_observer_factory(setNames(list(b),paste(sex,'1',sep=':')))
run<-function(fn,hook=NULL,omit=FALSE) {
 set.seed(1729);counts$fit<-counts$normal<-counts$rank<-0L
 args<-list(gender=gender,races=race,startlist=startlist,chrono_data=chrono,weekend_date=LOGICAL_DATE)
 if(!omit)args$rank_observer_factory<-hook
 result<-do.call(fn,args)
 list(bytes=serialize(result,NULL),rng=nn_rank_rng_state(),calls=c(counts$fit,counts$normal,counts$rank))
}
base<-run(baseline,omit=TRUE);off<-run(current,omit=TRUE);on<-run(current,factory(binding))
stopifnot(identical(base,off),identical(base,on),identical(base$calls,c(1L,1L,4L)))
rows<-read.csv(binding$output,colClasses='character',check.names=FALSE)
stopifnot(identical(rows$canonical_athlete_id,ids),identical(as.numeric(rows$legacy_performance_location[1:3]),means),all(rows$modelled_row=='TRUE'))
stopifnot(identical(as.numeric(rows$model_full_finisher_pool_component_mean[1:3]),c(96.25,95,93.75)),all(rows$state=='HYPOTHETICAL_COMPONENT_MEAN'))
stopifnot(all(rows$legacy_units=='legacy_surrogate'),all(rows$award_units=='official_wc_points'),all(rows$mean_basis=='CONDITIONAL_ON_HYPOTHETICAL_FULL_FINISHER_POOL'),all(rows$p_start==''),all(rows$p_classified_given_start==''),all(rows$conditional_mean_points==''),all(rows$unconditional_mean_points==''),all(rows$participation_authority=='UNKNOWN'),all(rows$finish_status_authority=='UNKNOWN'),all(rows$source_context_sha256==binding$metadata$source_context_sha256),all(nzchar(rows$generated_at)))
stopifnot(identical(base,run(current,factory(binding))))
for(kind in c('race','event','sex','rule','extra_metadata','order','mask','cutoff','measure')) {
 bad<-binding;bad$output<-file.path(a[10],paste0('bad-',kind,'.csv'))
 if(kind=='race')bad$race$technique<-'F'
 if(kind=='event')bad$event_id<-'WRONG_EVENT'
 if(kind=='sex')bad$sex<-if(sex=='M')'L' else 'M'
 if(kind=='rule')bad$metadata$target_rule_season<-'2024/25'
 if(kind=='extra_metadata')bad$metadata$p_start<-1
 if(kind=='mask')bad$metadata$field_mask_sha256<-paste(rep('d',64),collapse='')
 if(kind=='cutoff')bad$metadata$cutoff_exclusive<-if(nzchar(bad$metadata$target_rule_reference_date))bad$metadata$target_rule_reference_date else '2030-01-01'
 if(kind=='measure')bad$metadata$label_measure<-'WRONG_TARGET_MEASURE'
 if(kind=='order'){bad$actor_file<-file.path(a[10],'wrong-actor-order.csv');wrong<-actors;wrong$actor_id<-rev(wrong$actor_id);write.csv(wrong,bad$actor_file,row.names=FALSE)}
 stopifnot(identical(base,run(current,factory(bad))),!file.exists(bad$output))
}
# An invalid actor cannot silently shrink the declared comparison field.
exclude_last<-TRUE
bad<-binding;bad$output<-file.path(a[10],'invalid-field.csv')
smaller_baseline<-run(baseline,omit=TRUE)
stopifnot(identical(smaller_baseline,run(current,factory(bad))),!file.exists(bad$output))
exclude_last<-FALSE
stopifnot(all(rows$source_event_day==as.character(LOGICAL_DATE)),all(rows$forecast_cutoff_exclusive==paste0(as.character(LOGICAL_DATE),'T00:00:00Z')))
if(metadata$scoring_policy=='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES')stopifnot(as.character(LOGICAL_DATE)=='2024-12-15',all(rows$target_rule_reference_date=='2025-11-28'),all(rows$historical_source_season=='2024/25'),all(rows$target_rule_season=='2025/26'))
if(metadata$scoring_policy!='HISTORICAL_FINISH_RESCORED_UNDER_TARGET_RULES')stopifnot(all(rows$scoring_policy=='DATED_EVENT_RULES'))
failed<-run(current,function(...)stop('supplied optional preparation failure'));stopifnot(identical(base,failed))
stopifnot(inherits(try(run(current,function(...){advance();stop('after RNG change')}),silent=TRUE),'try-error'))
stopifnot(inherits(try(run(current,function(...){assign('requested_actor_ids',rev(ids),envir=parent.frame());NULL}),silent=TRUE),'try-error'))
cat('PASS actual normal caller baseline/default/on/error byte+RNG parity; full typed field/no shrink; true historical cutoff vs scoring reference; legacy vs dated award units; no actual fits/draws\n')
