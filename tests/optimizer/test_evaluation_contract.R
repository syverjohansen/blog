# Actual production function bodies; only simulators/fits/data IO replaced with tiny doubles.
suppressPackageStartupMessages(library(dplyr))
args <- commandArgs(trailingOnly = TRUE)
tree <- normalizePath(args[[1]], mustWork = TRUE)
mode <- args[[2]]

load_functions <- function() {
  env <- new.env(parent = globalenv())
  for (name in c("backtest-engine.R", "scoring-metrics.R", "param-optimizer.R")) {
    for (expr in parse(file.path(tree, "content/post/optimization", name))) {
      if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
          is.symbol(expr[[2]]) && is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function"))) eval(expr, env)
    }
  }
  source(file.path(tree,"content/post/optimization/param-grid.R"),local=env)
  env$BACKTEST_N_SIMULATIONS <- 2L
  env$POSITION_THRESHOLDS <- c(1,3,5,10,30)
  env
}

invoke <- function(fn, ...) {
  supplied <- list(...)
  if (!"..." %in% names(formals(fn))) supplied <- supplied[names(supplied) %in% names(formals(fn))]
  do.call(fn, supplied)
}
check <- function(value, message) if (!isTRUE(value)) stop(message)
must_error <- function(expr, pattern) {
  error <- tryCatch({force(expr); NULL}, error = identity)
  check(inherits(error, "error") && grepl(pattern, conditionMessage(error)), paste("Expected error:", pattern))
}
hash <- paste(rep("a",64),collapse="")
params <- list(sd_max=20,sd_min=4,sd_scale_factor=1,n_history_required=5,decay_lambda=.002,gam_fill_weight_factor=.2)
race <- function(event="race",date="2021-01-01") data.frame(event_id=event,Date=as.Date(date),Sex="M")
roster <- function(ids=c("1","2"),event="race",date="2021-01-01",team=FALSE) {
  day <- as.Date(date)-1
  out <- data.frame(event_id=event,athlete_id=as.character(ids),source_athlete_id=paste0("fixture:",ids),
    Distance=if(team) "Rel" else "20",Technique="C",MS=0,RaceType=if(team) "Relay" else "Individual",
    event_mode=if(team) "team" else "individual",source_namespace="fixture",source_event_id=event,stage="final",target="unconditional_final",
    Date=as.Date(date),Sex="M",observed_at=paste0(day,"T22:00:00Z"),
    information_cutoff_at=paste0(day,"T23:00:00Z"),source_sha256=hash,event_scope_sha256=hash,
    roster_sha256=hash,retention_receipt_id="SYNTHETIC-TEST-RECEIPT",retention_verified=TRUE)
  if (team) {out$MemberIDs<-as.character(ids);out$membership_source_sha256<-hash;out$Nation<-as.character(ids)}
  out
}
history <- function() data.frame(ID="9",Date=as.Date("2019-01-01"),points=10,
  Place=1,Sex="M",event_id="past",Nation="9",RaceType="Relay",Season=2019,Race=1,MemberIDs="9")
team_current <- function() data.frame(ID=c("1","2"),Date=as.Date("2021-01-01"),points=10,
  Place=c(1,2),Sex="M",event_id="race",Nation=c("1","2"),RaceType="Relay",Season=2021,Race=1,MemberIDs=c("1","2"))
context <- function(fields) list(train_end="2019-12-31",selection_start="2020-01-01",selection_end="2020-12-31",
  calibration_start="2021-01-01",calibration_end="2021-12-31",test_start="2022-01-01",test_end="2022-12-31",rosters=fields,
  rating_state_provenance=list(status="supplied_historical_uncertified",reason="Synthetic test; no rating replay/certification"))

cases <- list()
cases$newcomer_future_append <- function() {
  e<-load_functions();past<-history()
  future<-past;future$Date<-as.Date("2030-01-01");future$points<-1000
  a<-e$build_athlete_distribution_backtest("new",past,as.Date("2021-01-01"),params)$mean
  b<-e$build_athlete_distribution_backtest("new",rbind(past,future),as.Date("2021-01-01"),params)$mean
  check(a==10 && b==10,sprintf("future result changes newcomer fallback: %g -> %g",a,b))
  sprintf("newcomer means=%g,%g",a,b)
}
cases$team_future_append <- function() {
  e<-load_functions();e$train_team_gam_backtest<-function(...)NULL
  e$simulate_race_backtest<-function(athlete_distributions,...) data.frame(athlete_id=names(athlete_distributions),mean_points=vapply(athlete_distributions,function(x)x$mean,numeric(1)))
  past<-history();current<-team_current();future<-past[rep(1,4),];future$Date<-as.Date("2030-01-01");future$points<-1000
  run<-function(h)invoke(e$backtest_team_race,race_info=race(),team_chrono=h,individual_chrono=past,params=params,
    sport="biathlon",gender="men",race_type="Relay",n_simulations=2,retained_rosters=roster(team=TRUE))$predictions$mean_points
  a<-run(rbind(past,current));b<-run(rbind(past,current,future))
  check(identical(unname(a),unname(b)) && all(a==10),paste("future result changes team fallback:",paste(a,collapse=","),"->",paste(b,collapse=",")))
  "team fallback remains10 for both retained entrants"
}
cases$roster_independent_of_classification <- function() {
  e<-load_functions();truth<-team_current();truth$Place[2]<-0
  a<-invoke(e$get_race_startlist,race_info=race(),chrono_data=truth,retained_rosters=roster())
  truth$Place[2]<-2
  b<-invoke(e$get_race_startlist,race_info=race(),chrono_data=truth,retained_rosters=roster())
  check(identical(a,c("1","2")) && identical(a,b),paste("classified outcomes determine field:",paste(a,collapse=","),"vs",paste(b,collapse=",")))
  "both entrants retained when one Place becomes0"
}
cases$event_keyed_ECE <- function() {
  e<-load_functions()
  result<-function(id,p,place)list(event_id=id,predictions=data.frame(athlete_id="A",prob_top_1=p),actuals=data.frame(athlete_id="A",Place=place))
  score<-e$calculate_calibration_ece_aggregate(list(result("e1",1,1),result("e2",0,2)),1)
  check(score==0,paste("event-misjoined calibration ECE",score,"instead of0"))
  paste("changing athlete outcome gives ECE",score)
}
cases$optimizer_chronological_stage_separation <- function() {
  e<-load_functions()
  for (fn in ls(e)) if (grepl("^(log_|optim_phase_|init_optim_logging)",fn)) assign(fn,function(...)invisible(NULL),e)
  e$log_info<-function(...)invisible(NULL);e$log_warn<-function(...)invisible(NULL)
  e$.optim_log<-new.env();e$N_CORES<-1L;e$COARSE_N_SIMS<-2;e$FINE_N_SIMS<-2;e$FINAL_N_SIMS<-2
  e$COARSE_PARAM_GRID<-list();e$DEFAULT_PARAM_GRID<-list()
  combo<-data.frame(decay_lambda=.002,sd_scale_factor=1,sd_min=4,sd_max=20,n_history_required=5,gam_fill_weight_factor=.2)
  e$DEFAULT_PARAMS<-as.list(combo);e$expand_param_grid<-function(...)combo
  e$sample_params<-function(...)combo[rep(1,30),,drop=FALSE]
  e$create_fine_grid<-function(...)list(decay_lambda=c(.001,.003))
  pool<-data.frame(event_id=c("select","calibrate","final"),Date=as.Date(c("2020-01-01","2021-01-01","2022-01-01")),Sex="M",Season=2020:2022)
  fields<-bind_rows(roster("A","select","2020-01-01"),roster("A","calibrate","2021-01-01"),roster("A","final","2022-01-01"))
  e$load_chrono_data<-function(...)pool;e$get_calibration_races<-function(...)pool
  seen<-list()
  e$evaluate_params<-function(params,races,chrono_data,...) {
    seen[[length(seen)+1L]]<<-as.character(races$event_id)
    list(composite_score=.1,brier_score=.1,log_loss=.1,calibration_ece=.1,n_races=nrow(races),n_predictions=nrow(races))
  }
  invisible(invoke(e$optimize_params,sport="cross-country",gender="men",verbose=FALSE,evaluation_context=context(fields)))
  searched<-unique(unlist(seen[seq_len(31)]));last<-tail(seen,2)
  check(identical(searched,"select") && all(vapply(last,function(x)identical(x,"final"),logical(1))) &&
        any(vapply(seen,function(x)identical(x,"calibrate"),logical(1))),
    paste("selection/final reuse: searched",paste(searched,collapse=","),"last",paste(tail(seen,1)[[1]],collapse=",")))
  "actual grid/random orchestrators selection-only; calibration and final disjoint"
}
cases$team_features_do_not_use_result_rating <- function() {
  e<-load_functions();h<-history();h$Avg_Pelo<-900;h$Avg_Elo<-999
  f<-roster("9","past","2019-01-01",team=TRUE);f$Avg_Pelo<-1200
  f$feature_available_at<-f$observed_at;f$feature_snapshot_sha256<-hash
  a<-invoke(e$prepare_team_training_data_backtest,team_chrono=h,individual_chrono=h,params=params,retained_rosters=f)
  h$Avg_Pelo<-100
  b<-invoke(e$prepare_team_training_data_backtest,team_chrono=h,individual_chrono=h,params=params,retained_rosters=f)
  check(a$Avg_Pelo==1200 && b$Avg_Pelo==1200,paste("training predictors hydrated from result rows",a$Avg_Pelo,b$Avg_Pelo))
  "retained training rating1200 invariant to outcome-row rating mutation"
}
cases$event_eligibility_uses_roster_count <- function() {
  e<-load_functions()
  f<-roster(as.character(1:20));f$Season<-2021;f$Distance<-"10";f$Technique<-"C";f$City<-"fixture";f$MS<-0;f$Event<-"World Cup"
  h<-f;h$ID<-h$athlete_id;h$Place<-1:20
  run<-function(h)invoke(e$get_calibration_races,sport="cross-country",chrono_data=h,season_range=2021,min_field_size=2,retained_rosters=f)
  a<-run(h);h$Place[2:20]<-0;b<-run(h)
  check(nrow(a)==1 && nrow(b)==1 && b$n_competitors==20,paste("classified counts alter event eligibility",nrow(a),nrow(b)))
  "event field-size eligibility remains20 when19 result places become0"
}

# Extra adversarial guards target the new explicit API rather than pretending old APIs supported it.
guards <- list()
guards$missing_roster_fails_clearly <- function() {
  e<-load_functions();must_error(e$get_race_startlist(race(),team_current()),"Retained pre-race roster")
  must_error(e$backtest_races(race(),team_current(),params),"Retained pre-race roster")
  "no result-derived field or silent skipped event"
}
guards$late_roster_and_same_day_time_evidence <- function() {
  e<-load_functions();f<-roster();f$observed_at<-"2021-01-01T00:00:00Z"
  must_error(e$retained_race_field(race(),f),"after frozen cutoff")
  f<-roster();f$information_cutoff_at<-"2021-01-01T06:00:00Z"
  must_error(e$retained_race_field(race(),f),"actual-start")
  f$actual_start_at<-"2021-01-01T09:00:00Z";f$actual_start_verified<-TRUE
  f$actual_start_evidence_sha256<-hash;f$schedule_evidence_sha256<-hash
  check(nrow(e$retained_race_field(race(),f))==2,"verified same-day fixture rejected")
  "late receipts rejected; same-day requires separate start/schedule evidence"
}
guards$delayed_availability_and_member_prefix <- function() {
  e<-load_functions();h<-history();future<-h;future$Date<-as.Date("2030-01-01");future$points<-1000
  a<-e$get_weighted_prev_points_all_backtest(h,"9",as.Date("2021-01-01"),params)
  b<-e$get_weighted_prev_points_all_backtest(rbind(h,future),"9",as.Date("2021-01-01"),params)
  check(identical(a,b),"future member evidence changes prefix")
  h$available_at<-"2022-01-01T00:00:00Z"
  check(nrow(e$causal_history_prefix(h,as.Date("2021-01-01")))==0,"late-observed past row leaked")
  "historical features use date+availability prefix"
}
guards$no_postrace_Elo_alias <- function() {
  e<-load_functions();must_error(e$ensure_team_pelo_columns_backtest(data.frame(Avg_Elo=999)),"Missing retained pre-race")
  "post-race Elo cannot become Pelo"
}
guards$scoring_unknown_status_and_DNS <- function() {
  e<-load_functions();p<-data.frame(athlete_id=c("1","2"),prob_top_1=c(.8,.2))
  a<-data.frame(athlete_id=c("1","2"),Place=c(1,NA),Status=c("CLASSIFIED","UNKNOWN"))
  must_error(e$calculate_brier_score(p,a,1),"Unknown outcome")
  a$Status[2]<-"DNS";check(abs(e$calculate_brier_score(p,a,1)-.04)<1e-12,"known DNS scoring wrong")
  check(abs(e$calculate_log_loss(p,a,1)+log(.8))<1e-12,"binary threshold log score wrong")
  "unknown not dropped; explicit DNS retained with zero target"
}
guards$duplicate_and_unforecast_positive_outcome <- function() {
  e<-load_functions();p<-data.frame(athlete_id="1",prob_top_1=.5);a<-data.frame(athlete_id="1",Place=1)
  must_error(e$calculate_brier_score(rbind(p,p),a,1),"Duplicate")
  a$Place<-2;a<-rbind(a,data.frame(athlete_id="2",Place=1))
  must_error(e$calculate_brier_score(p,a,1),"absent from locked")
  "duplicate keys and missing winner cannot be silently inner-joined away"
}
guards$overlapping_windows_rejected <- function() {
  e<-load_functions();c<-context(roster());c$test_start<-c$selection_end
  must_error(e$validate_evaluation_context(c),"overlap")
  must_error(e$optimize_params("ski","men"),"Explicit chronological")
  "overlap/missing context rejected before search or IO"
}
guards$uncertified_K_not_called_prefix_verified <- function() {
  e<-load_functions();c<-context(roster());check(isTRUE(e$validate_evaluation_context(c)),"uncertified status must be explicit but supported")
  c$rating_state_provenance<-list(status="prefix_verified")
  must_error(e$validate_evaluation_context(c),"reviewed receipt")
  "supplied historical rating state cannot self-certify prefix/K chronology"
}
guards$team_fit_labels_stop_at_train_end <- function() {
  e<-load_functions();seen<-NULL
  e$train_team_gam_backtest<-function(team_chrono,...) {seen<<-team_chrono;NULL}
  e$simulate_race_backtest<-function(athlete_distributions,...)data.frame(athlete_id=names(athlete_distributions))
  h<-history();later<-h;later$Date<-as.Date("2020-01-01");later$points<-1000
  invisible(e$backtest_team_race(race(),bind_rows(h,later,team_current()),h,params,"biathlon","men","Relay",2,
    retained_rosters=roster(team=TRUE),train_end="2019-12-31"))
  check(nrow(seen)==1 && seen$Date==as.Date("2019-01-01"),"selection/final labels entered team fit")
  "GAM fit cohort fixed before selection, inference history still separate"
}
guards$missing_probability_and_shrunken_output_rejected <- function() {
  e<-load_functions();p<-data.frame(athlete_id="1",prob_top_1=1);a<-data.frame(athlete_id="1",Place=1)
  must_error(e$calculate_brier_score(p,a,3),"Missing required probability")
  must_error(e$validate_backtest_prediction_field(p,roster()),"complete locked roster")
  "missing threshold probabilities and partial forecast field rejected"
}
guards$ECE_preserves_unforecast_outcome_evidence <- function() {
  e<-load_functions();field<-roster("1")
  outcomes<-data.frame(event_id="race",athlete_id=c("1","2"),Place=c(2,1),Status="CLASSIFIED")
  actuals<-e$field_actuals(field,outcomes)
  result<-list(event_id="race",predictions=data.frame(athlete_id="1",prob_top_1=1),actuals=actuals)
  must_error(e$calculate_calibration_ece_aggregate(list(result),1),"absent from locked")
  "coverage attributes checked before cross-event binding"
}
guards$event_cutoff_applies_to_historical_features <- function() {
  e<-load_functions();h<-history();h$available_at<-"2019-01-02T00:00:00Z"
  late<-h;late$Date<-as.Date("2020-12-31");late$points<-1000;late$available_at<-"2020-12-31T23:30:00Z"
  a<-e$get_weighted_prev_points_all_backtest(bind_rows(h,late),"9",as.Date("2021-01-01"),params,
    information_cutoff_at="2020-12-31T23:00:00Z")
  check(a$mean==10 && a$n==1,"pre-race-day but post-cutoff observation leaked")
  d<-bind_rows(h,late);d$available_at<-NULL
  check(nrow(e$causal_history_prefix(d,as.Date("2021-01-01"),"2020-12-31T23:00:00Z"))==1,"date-only intraday availability assumed")
  "actual frozen cutoff bounds member features; date-only availability conservative"
}
guards$frozen_population_and_fit_availability <- function() {
  e<-load_functions();h<-history();h$available_at<-"2019-01-02T00:00:00Z"
  late<-h;late$Date<-as.Date("2019-06-01");late$points<-1000;late$available_at<-"2020-01-01T01:00:00Z"
  a<-e$build_athlete_distribution_backtest("new",bind_rows(h,late),as.Date("2021-01-01"),params,
    train_end="2019-12-31",information_cutoff_at="2020-12-31T23:00:00Z")
  check(a$mean==10,"late training label entered frozen population prior")
  seen<-NULL;e$train_team_gam_backtest<-function(team_chrono,...) {seen<<-team_chrono;NULL}
  e$simulate_race_backtest<-function(athlete_distributions,...)data.frame(athlete_id=names(athlete_distributions))
  current<-team_current();current$available_at<-"2021-01-02T00:00:00Z"
  invisible(e$backtest_team_race(race(),bind_rows(h,late,current),h,params,"biathlon","men","Relay",2,
    retained_rosters=roster(team=TRUE),train_end="2019-12-31"))
  check(nrow(seen)==1,"late-observed historical label entered fixed GAM fit")
  "population/GAM fit use training availability boundary, separate from inference prefix"
}

failures<-0L
for (name in names(cases)) {
  answer<-tryCatch(cases[[name]](),error=identity)
  if (inherits(answer,"error")) {failures<-failures+1L;cat(name,"FAIL",conditionMessage(answer),sep="\t")} else cat(name,"PASS",answer,sep="\t")
  cat("\n")
}
if (mode=="candidate") for (name in names(guards)) {
  answer<-tryCatch(guards[[name]](),error=identity)
  if (inherits(answer,"error")) {failures<-failures+1L;cat(name,"FAIL",conditionMessage(answer),sep="\t")} else cat(name,"PASS",answer,sep="\t")
  cat("\n")
}
quit(status=if (failures) 1L else 0L)
