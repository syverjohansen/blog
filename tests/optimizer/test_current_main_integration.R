# Actual evaluator/caller functions; deterministic IO/simulation doubles only.
# No fits, optimizer search, real forecasts, or real data.
suppressPackageStartupMessages(library(dplyr))
a <- commandArgs(trailingOnly=TRUE)
tree <- normalizePath(a[[1]],mustWork=TRUE)
e <- new.env(parent=globalenv())
for (file in c('scoring-metrics.R','backtest-engine.R','param-grid.R','param-optimizer.R')) {
  for (expr in parse(file.path(tree,'content/post/optimization',file))) {
    if(is.call(expr) && identical(expr[[1]],as.name('<-')) && is.symbol(expr[[2]]) &&
       is.call(expr[[3]]) && identical(expr[[3]][[1]],as.name('function'))) eval(expr,e)
  }
}
source(file.path(tree,'content/post/optimization/param-grid.R'),local=e)
check <- function(x,msg) if(!isTRUE(x)) stop(msg)
reject <- function(expr) {
  err <- tryCatch({force(expr);NULL},error=identity)
  check(inherits(err,'backtest_contract_error'),paste('Expected contract rejection, got',conditionMessage(if(is.null(err))simpleError('success') else err)))
}
hash <- strrep('a',64)
race <- data.frame(event_id='fixture:event',Date=as.Date('2022-01-01'),Sex='M',Season=2022,RaceType='Relay')
field <- data.frame(event_id=race$event_id,athlete_id=c('team:A','team:B'),source_athlete_id=c('team:A','team:B'),
  RaceType='Relay',Distance=7.5,event_mode='team',source_namespace='fixture',source_event_id='event',stage='final',target='unconditional_final',
  Date=race$Date,Sex='M',Season=2022,observed_at='2021-12-31T22:00:00Z',
  information_cutoff_at='2021-12-31T23:00:00Z',source_sha256=hash,event_scope_sha256=hash,roster_sha256=hash,
  retention_receipt_id='SYNTHETIC-TEST-ONLY-NOT-REAL-EVIDENCE',retention_verified=TRUE,
  MemberIDs=c('athlete:A,athlete:new','athlete:B,athlete:C'),membership_source_sha256=hash)
ctx <- list(train_end='2019-12-31',selection_start='2020-01-01',selection_end='2020-12-31',
  calibration_start='2021-01-01',calibration_end='2021-12-31',test_start='2022-01-01',test_end='2022-12-31',
  rosters=field,rating_state_provenance=list(status='supplied_historical_uncertified'))
individual <- data.frame(ID=paste0('athlete:',c('A','B','C')),Date=as.Date('2019-01-01'),points=c(10,20,30))
past <- data.frame(event_id='fixture:past',ID='team:past',Date=as.Date('2019-01-01'),Sex='M',Season=2019,
  RaceType='Relay',Place=1,Status='FINISHED',points=10)
truth <- data.frame(event_id=race$event_id,ID=field$athlete_id,Date=race$Date,Sex='M',Season=2022,
  RaceType='Relay',Place=1:2,Status='FINISHED',points=c(20,10))
history <- rbind(past,truth)
params <- list(sd_max=20,sd_min=4,sd_scale_factor=1,n_history_required=5,decay_lambda=.002,gam_fill_weight_factor=.2)
e$BACKTEST_N_SIMULATIONS <- 2L
e$POSITION_THRESHOLDS <- c(1,3,5,10,30)
e$gam <- function(...) stop('Unexpected fit')
e$load_individual_chrono_for_team <- function(...) individual
e$simulate_race_backtest <- function(athlete_distributions,...) {
  out <- data.frame(athlete_id=rev(names(athlete_distributions))) # verify keyed order
  for(k in c(1,3,5,10,30)) out[[paste0('prob_top_',k)]] <- if(k==1)c(.25,.75) else c(1,1)
  out
}
res <- e$backtest_team_race(race,history,individual,params,'biathlon','men','Relay',2,field,ctx$train_end)
check(identical(res$feature_coverage_status,'recorded_team_member_coverage'),'coverage status lost')
check(identical(res$predictions$team_member_count,c(2L,2L)),'total membership lost')
check(identical(res$predictions$team_missing_history_count,c(0L,1L)),'missing coverage not joined by ID')
check(identical(res$predictions$team_missing_history_ids,c('','athlete:new')),'missing IDs lost')
check(identical(res$predictions$team_prev_points_weighted_count,c(2L,1L)),'usable counts lost')
cat('PASS actual team backtest persists totals/usable/missing counts and ordered IDs keyed to final predictions\n')
empty_field <- field;empty_field$MemberIDs[1] <- '001,athlete:new'
empty_res <- e$backtest_team_race(race,history,individual,params,'biathlon','men','Relay',2,empty_field,ctx$train_end)
i <- match('team:A',empty_res$predictions$athlete_id)
check(empty_res$predictions$team_prev_points_weighted_count[i]==0 &&
      empty_res$predictions$team_missing_history_count[i]==2 &&
      identical(empty_res$predictions$team_missing_history_ids[i],'001,athlete:new'),
      'zero-history roster lost ordered opaque missing IDs in final output')
cat('PASS zero-history members remain in final output with exact ordered opaque IDs\n')
metrics <- e$evaluate_params(params,race,history,2,'biathlon','men','Relay',ctx)
check(metrics$feature_coverage$total_member_count==4 && metrics$feature_coverage$missing_usable_history_count==1,
  'aggregate coverage lost')
check(identical(metrics$forecast_reports[[1]]$predictions,res$predictions),'final forecast report lost metadata')
check(identical(metrics$forecast_reports[[1]]$feature_coverage,res$feature_coverage),'report rows lost')
check(identical(metrics$forecast_reports[[1]]$information_cutoff_at,field$information_cutoff_at[1]) &&
      identical(metrics$forecast_reports[[1]]$roster_sha256,hash),'report cutoff/roster provenance lost')
check(!metrics$causal_rating_state_attested,'uncertified historical ratings promoted')
cat('PASS actual evaluate_params preserves event forecast, coverage and caller evidence provenance\n')
res2 <- res;res2$event_id <- 'fixture:other';res2$feature_coverage$event_id <- res2$event_id
res2$predictions$event_id <- res2$event_id;res2$actuals$event_id <- res2$event_id
multi <- e$calculate_all_metrics(list(res,res2))
check(multi$feature_coverage$total_member_count==8 && multi$feature_coverage$missing_usable_history_count==2,
  'repeated members across events incorrectly deduplicated')
plain <- res;plain$feature_coverage <- NULL;plain$feature_coverage_status <- NULL
for(col in grep('^team_',names(plain$predictions),value=TRUE)) plain$predictions[[col]] <- NULL
old <- e$calculate_all_metrics(list(plain));new <- e$calculate_all_metrics(list(res))
for(col in c('brier_score','log_loss','calibration_ece','composite_score')) check(identical(old[[col]],new[[col]]),'metadata changed scoring')
check(old$feature_coverage$not_recorded_event_count==1 && is.null(old$feature_coverage$total_member_count),'missing metadata falsely zero')
check(!any(grepl('member_count|missing_history|weighted_count',e$get_team_explanatory_vars_backtest('biathlon'))),'diagnostics entered predictors')
cat('PASS cross-event appearances counted separately; metadata changes no metrics or predictors; absent coverage unrecorded\n')
malformed <- res;malformed$feature_coverage$athlete_id <- rev(malformed$feature_coverage$athlete_id)
malformed$feature_coverage$event_id[1]<-'wrong'
check(inherits(tryCatch(e$calculate_all_metrics(list(malformed)),error=identity),'error'),'mismatched coverage event accepted')
malformed<-res;malformed$feature_coverage$team_missing_history_count[1]<-0
check(inherits(tryCatch(e$calculate_all_metrics(list(malformed)),error=identity),'error'),'inconsistent coverage count accepted')
outdir <- tempfile('research-results-');dir.create(outdir)
path <- e$save_results(metrics,'biathlon','men','fixture.rds',output_dir=outdir)
check(identical(readRDS(path),metrics),'saved research report lost data')
unlink(outdir,recursive=TRUE)
cat('PASS complete returned report survives research RDS serialization\n')
# All public evaluation callers reject absent context before IO/logging/search.
for(name in c('load_chrono_data','init_optim_logging','save_results','optimize_sport','optimize_params','run_grid_search')) {
  # Keep API functions needed for tests; replace only IO boundaries here.
  if(name %in% c('load_chrono_data','init_optim_logging','save_results')) assign(name,function(...)stop('Unexpected side effect'),e)
}
callers <- list(
  grid=function(context=NULL)e$run_grid_search('biathlon','men',evaluation_context=context),
  random=function(context=NULL)e$run_random_search('biathlon','men',evaluation_context=context),
  optimize=function(context=NULL)e$optimize_params('biathlon','men',evaluation_context=context),
  sport=function(context=NULL)e$optimize_sport('biathlon','men',evaluation_context=context),
  evaluate=function(context=NULL)e$evaluate_params(params,race,history,evaluation_context=context),
  quick=function(context=NULL)e$quick_evaluate_defaults('biathlon','men',evaluation_context=context),
  test=function(context=NULL)e$test_optimization('biathlon','men',evaluation_context=context),
  sd=function(context=NULL)e$test_sd_ranges('biathlon','men',evaluation_context=context),
  parallel=function(context=NULL)e$test_parallel('biathlon','men',evaluation_context=context),
  compare=function(context=NULL)e$compare_to_default('biathlon','men',params,evaluation_context=context))
for(fn in callers)reject(fn())
reject(e$run_full_optimization(sports='biathlon',genders='men'))
reject(e$optimize_event_and_update_sport_params('biathlon','men'))
for(col in c('information_cutoff_at','retention_receipt_id','retention_verified')) {
  invalid<-ctx;invalid$rosters[[col]]<-NULL
  for(fn in callers) reject(fn(invalid))
  reject(e$run_full_optimization('biathlon','men',evaluation_contexts=list(biathlon_men=invalid)))
}
invalid<-ctx;invalid$rosters$retention_verified<-FALSE
for(fn in callers) reject(fn(invalid))
cat('PASS 55 public caller negative paths reject absent context/cutoff/receipt/unverified flags before IO\n')
# Research batch actual control flow: tiny doubles; never search/read old RDS/publish.
e$LOG_DIR<-tempfile('research-log-');dir.create(e$LOG_DIR)
e$DEBUG<-1;e$log_threshold<-function(...)NULL;e$log_appender<-function(...)NULL;e$appender_tee<-function(...)NULL
e$log_info<-function(...)NULL;e$log_warn<-function(...)NULL
seen<-list()
e$optimize_sport<-function(sport,gender,verbose,evaluation_context){seen$context<<-evaluation_context;list(fixture=TRUE)}
e$save_results<-function(results,sport,gender,filename=NULL,output_dir){seen$output_dir<<-output_dir;'fixture.rds'}
for(name in c('merge_with_saved_sport_results','generate_sport_params_file','readRDS','regenerate_sport_params'))assign(name,function(...)stop('Unexpected adoption'),e)
batch<-e$run_full_optimization('biathlon','men',FALSE,list(biathlon_men=ctx),output_dir='explicit-research')
check(identical(seen$context,ctx)&&identical(seen$output_dir,'explicit-research')&&isTRUE(batch$biathlon_men$fixture),'batch research context/output forwarding')
unlink(e$LOG_DIR,recursive=TRUE)
cat('PASS actual research batch forwards context/output and never reads old RDS or generates production parameters\n')
# Convenience wrappers forward valid evidence into the search rather than drop it.
e$run_grid_search<-function(...,evaluation_context){check(identical(evaluation_context,ctx),'context dropped');NULL}
invisible(e$test_optimization('biathlon','men',ctx))
invisible(e$test_sd_ranges('biathlon','men',ctx))
cat('PASS convenience test callers forward explicit reviewed context\n')
cat('SUMMARY integration checks PASS; no fits/search/simulation/real forecasts\n')
