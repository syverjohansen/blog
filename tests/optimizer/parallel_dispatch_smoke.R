# Exercise the actual foreach/doParallel branch. Only IO and evaluate_params
# are deterministic doubles; no fitting, simulation, forecasts or real data.
args<-commandArgs(trailingOnly=TRUE)
tree<-normalizePath(args[[1]],mustWork=TRUE)
source(file.path(tree,"content/post/optimization/param-optimizer.R"))
for(fn in ls(globalenv()))if(grepl("^(log_|optim_phase_|init_optim_logging)",fn))assign(fn,function(...)invisible(NULL),globalenv())
log_info<-function(...)invisible(NULL);log_warn<-function(...)invisible(NULL)
N_CORES<-2L;COARSE_N_SIMS<-1L
combo<-data.frame(decay_lambda=(1:11)*.001,sd_scale_factor=1,sd_min=4,sd_max=20,n_history_required=5,gam_fill_weight_factor=.2)
expand_param_grid<-function(...)combo
pool<-data.frame(event_id="synthetic-selection",Date=as.Date("2020-01-01"),Sex="M",Season=2020)
load_chrono_data<-function(...)pool
get_calibration_races<-function(...)pool
fields<-data.frame(event_id="synthetic-selection",athlete_id=c("fixture:A","fixture:B"),
  Distance="20",Technique="C",MS=0,event_mode="individual",source_athlete_id=c("fixture:A","fixture:B"),source_namespace="fixture",source_event_id="synthetic-selection",
  stage="final",target="unconditional_final",Date=as.Date("2020-01-01"),Sex="M",Season=2020,
  observed_at="2019-12-31T22:00:00Z",information_cutoff_at="2019-12-31T23:00:00Z",
  source_sha256=strrep("a",64),event_scope_sha256=strrep("a",64),roster_sha256=strrep("a",64),
  retention_receipt_id="SYNTHETIC-NOT-ELIGIBLE-REAL-EVIDENCE",retention_verified=TRUE)
ctx<-list(train_end="2019-12-31",selection_start="2020-01-01",selection_end="2020-12-31",
  calibration_start="2021-01-01",calibration_end="2021-12-31",test_start="2022-01-01",test_end="2022-12-31",
  rosters=fields,rating_state_provenance=list(status="supplied_historical_uncertified"),
  expected_source_dir=normalizePath(file.path(tree,"content/post/optimization")),controller_pid=Sys.getpid(),inject_contract_error=FALSE)

evaluate_params<-function(params,races,chrono_data,n_simulations,sport,gender,race_type,evaluation_context){
  if(Sys.getpid()==evaluation_context$controller_pid)stop("Test must dispatch on real workers")
  if(!identical(optimization_source_dir,evaluation_context$expected_source_dir))stop("Worker loaded wrong source tree")
  if(!exists("aggregate_metric_cases",mode="function")||!identical(as.character(races$event_id),"synthetic-selection"))stop("Worker helper/context mismatch")
  if(!identical(evaluation_context$rosters$retention_receipt_id[1],"SYNTHETIC-NOT-ELIGIBLE-REAL-EVIDENCE"))stop("Roster context not propagated")
  if(isTRUE(evaluation_context$inject_contract_error)&&abs(params$decay_lambda-.006)<1e-12)backtest_contract_stop("Injected worker contract violation")
  list(composite_score=params$decay_lambda,brier_score=0,log_loss=0,calibration_ece=0,n_races=1,n_predictions=2)
}
answer<-run_grid_search("cross-country","men",param_grid=list(),n_simulations=1,max_races=1,parallel=TRUE,verbose=FALSE,evaluation_context=ctx)
stopifnot(nrow(answer)==11,identical(sort(answer$combo_id),1:11),foreach::getDoParWorkers()==1L)
cat("PASS actual parallel dispatch:11 deterministic tasks on2 real workers; source/context/roster verified\n")
ctx$inject_contract_error<-TRUE
error<-tryCatch({run_grid_search("cross-country","men",param_grid=list(),n_simulations=1,max_races=1,parallel=TRUE,verbose=FALSE,evaluation_context=ctx);NULL},error=identity)
stopifnot(inherits(error,"backtest_contract_error"),grepl("no partial results",conditionMessage(error)),
          grepl("Injected worker contract",conditionMessage(error)),foreach::getDoParWorkers()==1L)
cat("PASS one worker contract error aborts full grid; no successful subset; backend reset\n")
