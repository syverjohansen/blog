# Reviewer fixtures/assertions against actual metric, roster and prefix functions.
suppressPackageStartupMessages(library(dplyr))
args <- commandArgs(trailingOnly=TRUE)
tree <- normalizePath(args[[1]],mustWork=TRUE)
e <- new.env(parent=globalenv())
for (name in c("backtest-engine.R","scoring-metrics.R")) for (expr in parse(file.path(tree,"content/post/optimization",name))) {
  if (is.call(expr) && identical(expr[[1]],as.name("<-")) && is.symbol(expr[[2]]) &&
      is.call(expr[[3]]) && identical(expr[[3]][[1]],as.name("function"))) eval(expr,e)
}
check <- function(x,message) if(!isTRUE(x))stop(message)
equal <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-12,check.attributes=FALSE))
must_error <- function(expr,pattern=NULL) {
  answer <- tryCatch({force(expr);NULL},error=identity)
  check(inherits(answer,"error") && (is.null(pattern)||grepl(pattern,conditionMessage(answer))),paste("Expected rejection",pattern))
}
fixture <- function() {
  p <- data.frame(event_id="e",athlete_id=c("A","B"),prob_top_1=c(1,0))
  a <- data.frame(event_id="e",athlete_id=c("A","B"),Place=c(1,0),Status=c("FINISHED","DNS"))
  list(event_id="e",predictions=p,actuals=a)
}
field <- function() data.frame(event_id="e",athlete_id=c("A","B"),source_athlete_id=c("A","B"),
  source_namespace="fixture",source_event_id="e",stage="final",target="unconditional_final",
  Date=as.Date("2021-01-01"),Sex="M",observed_at="2020-12-31T22:00:00Z",
  information_cutoff_at="2020-12-31T23:00:00Z",source_sha256=strrep("a",64),event_scope_sha256=strrep("a",64),
  roster_sha256=strrep("a",64),retention_receipt_id="SYNTHETIC-TEST-ONLY",retention_verified=TRUE,
  membership_source_sha256=strrep("a",64),MemberIDs=c("athlete:A,athlete:B","athlete:C,athlete:D"))
race <- data.frame(event_id="e",Date=as.Date("2021-01-01"),Sex="M")

cases <- list()
cases$F1_DNS_aggregate_losses_match_single <- function() {
  r<-fixture()
  for(place in c(0,NA_real_)) {
    r$actuals$Place[2]<-place
    b<-e$calculate_brier_score_aggregate(list(r),1);l<-e$calculate_log_loss_aggregate(list(r),1)
    check(equal(b,0)&&equal(b,e$calculate_brier_score(r$predictions,r$actuals,1)),paste("aggregate DNS Brier",b))
    check(equal(l,e$calculate_log_loss(r$predictions,r$actuals,1)),paste("aggregate DNS log loss",l))
  }
  "Place0 and NA DNS stay in denominator with explicit zero targets"
}
cases$F1_UNKNOWN_rejected_by_each_aggregate <- function() {
  r<-fixture();r$actuals$Place[2]<-NA;r$actuals$Status[2]<-"UNKNOWN"
  for(fn in c("calculate_brier_score_aggregate","calculate_log_loss_aggregate","calculate_calibration_ece_aggregate")) {
    must_error(e[[fn]](list(r),1),"Unknown outcome")
  }
  "no aggregate silently drops unresolved field outcomes"
}
cases$F1_calculate_all_metrics_uses_same_targets <- function() {
  r<-fixture();for(k in c(3,5,10,30))r$predictions[[paste0("prob_top_",k)]]<-c(1,0)
  a<-e$calculate_all_metrics(list(r))
  check(equal(a$brier_score,0)&&equal(a$calibration_ece,0)&&a$log_loss<1e-6,
    paste("composite input losses inconsistent",a$brier_score,a$log_loss,a$calibration_ece))
  r$actuals$Place[2]<-NA;r$actuals$Status[2]<-"UNKNOWN"
  must_error(e$calculate_all_metrics(list(r)),"Unknown outcome")
  "real composite path consumes validated DNS/unknown target policy"
}
cases$F1_duplicate_probability_and_coverage_rejected <- function() {
  for(fn in c("calculate_brier_score_aggregate","calculate_log_loss_aggregate")) {
    r<-fixture();r$predictions<-rbind(r$predictions,r$predictions[1,,drop=FALSE]);must_error(e[[fn]](list(r),1),"Duplicate")
    r<-fixture();r$predictions$prob_top_1[1]<-NA;must_error(e[[fn]](list(r),1),"Invalid forecast")
    r<-fixture();r$predictions<-r$predictions[2,,drop=FALSE];must_error(e[[fn]](list(r),1),"absent from locked")
  }
  "standalone losses enforce cardinality, probabilities and unforecast positives"
}
cases$F2_empty_and_NA_lineups_rejected <- function() {
  for(value in c("",NA_character_," ","a,,b","a,b,",",a")) {
    f<-field();f$MemberIDs<-value;must_error(e$retained_race_field(race,f,team=TRUE),"[Mm]ember")
  }
  "retained-team gate rejects every empty/malformed row"
}
cases$F2_opaque_namespace_members_preserved <- function() {
  f<-e$retained_race_field(race,field(),team=TRUE)
  ids<-e$extract_member_ids_backtest(f[1,,drop=FALSE])
  check(identical(ids,c("athlete:A","athlete:B")),paste("canonical IDs lost",paste(ids,collapse=",")))
  row<-data.frame(MemberIDs="001,fis:CC:123,athlete:uuid-a")
  check(identical(e$extract_member_ids_backtest(row),c("001","fis:CC:123","athlete:uuid-a")),"namespace/leading zeros changed")
  "opaque canonical IDs/namespace/leading zeros retained without numeric coercion"
}
cases$F2_duplicate_conflicting_and_leg_order <- function() {
  must_error(e$extract_member_ids_backtest(data.frame(MemberIDs="a,a")),"duplicate")
  numbered<-as.data.frame(setNames(as.list(paste0("athlete:",c(2,1,3:10))),paste0("Member_",c(2,1,3:10),"_ID")))
  check(identical(e$extract_member_ids_backtest(numbered),paste0("athlete:",1:10)),"numbered legs not numerically ordered")
  numbered$MemberIDs<-paste(paste0("athlete:",c(2,1,3:10)),collapse=",")
  must_error(e$extract_member_ids_backtest(numbered),"Conflicting")
  must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID="a",Member_3_ID="b")),"contiguous")
  must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID="a",Member_01_ID="b")),"unique")
  "duplicates/conflicts/gaps rejected; numeric leg order preserved"
}
cases$F3_event_date_cannot_be_overridden_by_availability <- function() {
  h<-data.frame(Date=as.Date("2020-12-31"),available_at="2020-12-29T00:00:00Z",points=999)
  result<-e$causal_history_prefix(h,as.Date("2021-01-01"),"2020-12-30T23:00:00Z")
  check(nrow(result)==0,"future-to-cutoff event retained using predated availability")
  "event after cutoff calendar day excluded independently of source timestamp"
}

failures<-0
for(name in names(cases)) {
  answer<-tryCatch(cases[[name]](),error=identity)
  if(inherits(answer,"error")){failures<-failures+1;cat(name,"FAIL",conditionMessage(answer),sep="\t")}else cat(name,"PASS",answer,sep="\t")
  cat("\n")
}
if(length(args)<2||args[[2]]!="before") {
  checks<-list()
  checks$aggregate_entry_weighting_unchanged <- function() {
    r<-fixture();r$predictions$prob_top_1<-c(.8,.2)
    s<-list(event_id="f",predictions=data.frame(event_id="f",athlete_id=c("C","D","E"),prob_top_1=c(.9,.2,.1)),
      actuals=data.frame(event_id="f",athlete_id=c("C","D","E"),Place=1:3,Status="FINISHED"))
    expected<-(-log(.8)*2-log(.9)-log(.8)-log(.9))/5
    for(place in c(0,NA_real_)) {
      r$actuals$Place[2]<-place
      check(equal(e$calculate_brier_score_aggregate(list(r,s),1),.028),"legacy pooled-entry mean changed or DNS dropped")
      check(equal(e$calculate_log_loss_aggregate(list(r,s),1),expected),"legacy binary log/entry weighting changed or DNS dropped")
    }
    "unequal event fields retain pooled-entry weighting, not event macro weighting"
  }
  checks$known_status_population_explicit <- function() {
    r<-fixture()
    for(status in c("DNS","DNF","DSQ"))for(place in c(0,NA_real_)){
      r$actuals$Status[2]<-status;r$actuals$Place[2]<-place
      check(equal(e$calculate_brier_score_aggregate(list(r),1),0),"explicit nonfinish target population changed")
    }
    r$actuals$Place[2]<-2;must_error(e$calculate_brier_score_aggregate(list(r),1),"Contradictory")
    "only declared DNS/DNF/DSQ map to zero; contradictory positive placing rejected"
  }
  checks$all_aggregates_reject_duplicate_event_sets <- function() {
    r<-fixture()
    for(fn in c("calculate_brier_score_aggregate","calculate_log_loss_aggregate","calculate_calibration_ece_aggregate"))must_error(e[[fn]](list(r,r),1),"Duplicate aggregate")
    "repeated event result cannot double-count a cohort"
  }
  checks$calibration_plot_targets_match_metrics <- function() {
    r<-fixture()
    for(place in c(0,NA_real_)){
      r$actuals$Place[2]<-place
      bins<-e$get_calibration_data(list(r),1)
      check(sum(bins$n)==2 && equal(sum(bins$n*bins$mean_observed)/sum(bins$n),.5),"plot DNS target/population disagrees with metrics")
    }
    r$actuals$Status[2]<-"UNKNOWN";must_error(e$get_calibration_data(list(r),1),"Unknown outcome")
    "calibration plot bins share validated DNS targets and reject unknowns"
  }
  checks$member_history_matches_character_ID <- function() {
    ids<-e$extract_member_ids_backtest(field()[1,,drop=FALSE])
    h<-data.frame(ID=c("athlete:A","athlete:B"),Date=as.Date("2019-01-01"),points=c(10,20))
    params<-list(n_history_required=5,decay_lambda=.002)
    result<-e$compute_team_member_weighted_points_backtest(ids,h,as.Date("2021-01-01"),params)
    check(result$team_prev_points_weighted_count==2&&equal(result$team_prev_points_weighted_avg,15),"string ID history did not match")
    "actual member feature helper retains both canonical-string histories"
  }
  checks$membership_encoding_and_type_guards <- function() {
    for(value in c("NA","NaN","Inf","a b","a;b"))must_error(e$extract_member_ids_backtest(data.frame(MemberIDs=value)))
    must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID=NA_character_)))
    must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID=1.5)))
    must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID=2^54)))
    f<-data.frame(Member_2_ID="b",Member_1_ID="a",MemberIDs="a,b")
    check(identical(e$extract_member_ids_backtest(f),c("a","b")),"matching dual encoding rejected")
    "malformed/unsafe numeric IDs rejected; consistent dual ordered encoding allowed"
  }
  checks$cutoff_day_validity_and_chronology_contradiction <- function() {
    h<-data.frame(Date=as.Date("2020-12-30"),available_at="2020-12-30T22:00:00Z",points=10)
    check(nrow(e$causal_history_prefix(h,as.Date("2021-01-01"),"2020-12-30T23:00:00Z"))==1,"valid cutoff-day observation rejected")
    h$available_at<-"2020-12-29T22:00:00Z";must_error(e$causal_history_prefix(h,as.Date("2021-01-01"),"2020-12-30T23:00:00Z"),"predates")
    "same cutoff-day evidence retained only with consistent pre-cutoff availability"
  }
  for(name in names(checks)){
    answer<-tryCatch(checks[[name]](),error=identity)
    if(inherits(answer,"error")){failures<-failures+1;cat(name,"FAIL",conditionMessage(answer),sep="\t")}else cat(name,"PASS",answer,sep="\t")
    cat("\n")
  }
}
quit(status=if(failures)1L else 0L)
