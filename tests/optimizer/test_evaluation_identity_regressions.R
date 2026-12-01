# Actual parser, prefix, feature and join functions. No IO/model/fit/simulation doubles.
suppressPackageStartupMessages(library(dplyr))
args<-commandArgs(trailingOnly=TRUE);tree<-normalizePath(args[[1]],mustWork=TRUE)
e<-new.env(parent=globalenv())
for(name in c("backtest-engine.R","scoring-metrics.R"))for(expr in parse(file.path(tree,"content/post/optimization",name))){
  if(is.call(expr)&&identical(expr[[1]],as.name("<-"))&&is.symbol(expr[[2]])&&is.call(expr[[3]])&&identical(expr[[3]][[1]],as.name("function")))eval(expr,e)
}
check<-function(x,message)if(!isTRUE(x))stop(message)
eq<-function(x,y)isTRUE(all.equal(x,y,tolerance=1e-12,check.attributes=FALSE))
must_error<-function(expr){a<-tryCatch({force(expr);NULL},error=identity);check(inherits(a,"error"),"Malformed/unsupported ID was accepted")}
params<-list(n_history_required=5,decay_lambda=.002,sd_max=20,sd_min=4,sd_scale_factor=1,gam_fill_weight_factor=.2)
reference<-as.Date("2021-01-01")
history<-function(ids,points=c(10,20))data.frame(ID=ids,Date=as.Date("2019-01-01"),points=points)
numbered<-function(a,b)data.frame(Member_1_ID=a,Member_2_ID=b)

core<-list()
core$F1_numeric_member_numeric_history <- function(){
  ids<-e$extract_member_ids_backtest(numbered(100000,100001))
  result<-e$compute_team_member_weighted_points_backtest(ids,history(c(100000,100001)),reference,params)
  check(result$team_prev_points_weighted_count==2L&&eq(result$team_prev_points_weighted_avg,15),
    paste("numeric history count/mean",result$team_prev_points_weighted_count,result$team_prev_points_weighted_avg))
  "numeric scientific-print boundary retains count2/mean15"
}
core$F1_string_query_numeric_history <- function(){
  r<-e$get_weighted_prev_points_all_backtest(history(c(100000,100001)),"100000",reference,params)
  check(r$n==1L&&eq(r$mean,10),paste("query lost numeric history",r$n,r$mean))
  "full-decimal query and supported numeric history use same key"
}
core$F2_matrix_numbered_cell_rejected <- function(){
  row<-data.frame(Member_1_ID=I(matrix(c("athlete:A","athlete:B"),nrow=1)))
  must_error(e$extract_member_ids_backtest(row));"matrix column rejected instead of truncating to first member"
}
core$F2_logical_numbered_cell_rejected <- function(){
  must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID=TRUE)));"logical cell rejected instead of becoming string TRUE"
}
failures<-0L;passed<-0L
record<-function(name,fn){
  answer<-tryCatch(fn(),error=identity)
  if(inherits(answer,"error")){failures<<-failures+1L;cat(name,"FAIL",conditionMessage(answer),sep="\t")}else{passed<<-passed+1L;cat(name,"PASS",answer,sep="\t")}
  cat("\n")
}
for(name in names(core))record(name,core[[name]])
if(length(args)>1L&&args[[2]]=="before")quit(status=if(failures)1L else 0L)

roster<-function(ids,event="identity-event",team=FALSE){
  f<-data.frame(event_id=event,athlete_id=ids,source_athlete_id=paste0("source:",seq_along(ids)),
    source_namespace="fixture",source_event_id=event,stage="final",target="unconditional_final",Date=reference,Sex="M",
    observed_at="2020-12-31T22:00:00Z",information_cutoff_at="2020-12-31T23:00:00Z",
    source_sha256=strrep("a",64),event_scope_sha256=strrep("a",64),roster_sha256=strrep("a",64),
    retention_receipt_id="SYNTHETIC-TEST-ONLY-NOT-OPERATIONAL",retention_verified=TRUE)
  if(team){f$membership_source_sha256<-strrep("a",64);f$MemberIDs<-"athlete:A,athlete:B"}
  f
}
race<-data.frame(event_id="identity-event",Date=reference,Sex="M")

# Expected keys are declared independently, not computed by the candidate normalizer.
sets<-list(
  small=list(values=c(1,2),keys=c("1","2")),
  scientific_100k=list(values=c(100000,100001),keys=c("100000","100001")),
  scientific_million=list(values=c(1000000,1000001),keys=c("1000000","1000001")),
  promoted_double=list(values=c(2147483648,2147483649),keys=c("2147483648","2147483649")),
  safe_integer_limit=list(values=c(9007199254740990,9007199254740991),keys=c("9007199254740990","9007199254740991")))
cross_count<-0L
for(set_name in names(sets)){
  set<-sets[[set_name]]
  histories<-list(double=set$values,character=set$keys,factor=factor(set$keys,levels=rev(set$keys)))
  if(all(set$values<=.Machine$integer.max))histories$integer<-as.integer(set$values)
  lineups<-list(
    double=numbered(set$values[1],set$values[2]),
    character=numbered(set$keys[1],set$keys[2]),
    factor=numbered(factor(set$keys[1]),factor(set$keys[2])),
    delimited=data.frame(MemberIDs=paste(set$keys,collapse=",")),
    delimited_factor=data.frame(MemberIDs=factor(paste(set$keys,collapse=","))))
  if(all(set$values<=.Machine$integer.max))lineups$integer<-numbered(as.integer(set$values[1]),as.integer(set$values[2]))
  for(history_type in names(histories))for(lineup_type in names(lineups)){
    name<-paste("cross",set_name,history_type,lineup_type,sep="/")
    record(name,local({hist_ids<-histories[[history_type]];row<-lineups[[lineup_type]];keys<-set$keys
      function(){
        ids<-e$extract_member_ids_backtest(row)
        check(identical(ids,keys),"parser changed exact ID representation")
        h<-history(hist_ids);h$athlete_id<-"must_not_shadow_query"
        result<-e$compute_team_member_weighted_points_backtest(ids,h,reference,params)
        check(result$team_member_count==2L&&result$team_prev_points_weighted_count==2L&&
          result$team_missing_history_count==0L&&identical(result$team_missing_history_ids,"")&&eq(result$team_prev_points_weighted_avg,15),"lookup cardinality/member coverage changed")
        for(i in 1:2){
          lookup<-e$get_weighted_prev_points_all_backtest(h,ids[i],reference,params)
          individual<-e$build_athlete_distribution_backtest(ids[i],h,reference,params)
          check(lookup$n==1L&&eq(lookup$mean,c(10,20)[i])&&individual$n_races==1L&&eq(individual$mean,c(10,20)[i]),"shared personal/member caller lost identity")
        }
        "exact keys,2/2 member matches and both personal queries preserved"
      }}))
    cross_count<-cross_count+1L
  }
}

# Roster/results/scoring boundary permutations use the same independent keys.
boundary_count<-0L
for(set_name in names(sets)){
  set<-sets[[set_name]]
  representations<-list(double=set$values,character=set$keys,factor=factor(set$keys,levels=rev(set$keys)))
  if(all(set$values<=.Machine$integer.max))representations$integer<-as.integer(set$values)
  for(roster_type in names(representations))for(result_type in names(representations)){
    name<-paste("boundary",set_name,roster_type,result_type,sep="/")
    record(name,local({roster_ids<-representations[[roster_type]];result_ids<-representations[[result_type]];keys<-set$keys
      function(){
        raw_field<-roster(roster_ids);raw_field$source_athlete_id<-roster_ids
        f<-e$retained_race_field(race,raw_field)
        truth<-data.frame(event_id="identity-event",ID=result_ids,Place=1:2,Date=reference,Sex="M")
        actual<-e$get_race_results(race,truth);merged<-e$field_actuals(f,actual)
        check(identical(f$athlete_id,keys)&&identical(f$source_athlete_id,keys)&&identical(actual$athlete_id,keys)&&nrow(merged)==2L&&!anyNA(merged$Place),"roster/result join lost or duplicated identity")
        p<-data.frame(event_id="identity-event",athlete_id=roster_ids,prob_top_1=c(.8,.2))
        check(eq(e$calculate_brier_score(p,actual,1),.04),"scoring ID join differs from roster/history rule")
        "roster/result/field/scoring identities match2-to2"
      }}))
    boundary_count<-boundary_count+1L
  }
}

guards<-list()
guards$opaque_leading_zero_namespace_and_scientific_strings <- function(){
  ids<-c("001","1","athlete:1","fis:CC:1","1e+05","100000","000100000")
  check(identical(e$validated_member_ids(ids),ids),"opaque labels/namespace/zeros changed")
  h<-history(ids,seq_along(ids)*10)
  for(i in seq_along(ids)){r<-e$get_weighted_prev_points_all_backtest(h,ids[i],reference,params);check(r$n==1L&&eq(r$mean,i*10),"opaque ID aliases another key")}
  r<-e$get_weighted_prev_points_all_backtest(h,1,reference,params);check(r$n==1L&&eq(r$mean,20),"numeric key aliased a leading-zero or namespace ID")
  r<-e$get_weighted_prev_points_all_backtest(h,100000,reference,params);check(r$n==1L&&eq(r$mean,60),"numeric key aliased a scientific-looking string")
  "seven opaque namespaces stay distinct; no guessed source-ID crosswalk"
}
guards$missing_history_is_explicit_not_member_discard <- function(){
  h<-history(c(100000,100001));ids<-c("100000","athlete:new")
  r<-e$compute_team_member_weighted_points_backtest(ids,h,reference,params)
  check(r$team_member_count==2L&&r$team_prev_points_weighted_count==1L&&r$team_missing_history_count==1L&&identical(r$team_missing_history_ids,"athlete:new")&&eq(r$team_prev_points_weighted_avg,10),"partial lookup silently discarded a member")
  r<-e$compute_team_member_weighted_points_backtest("001",history(1,10),reference,params)
  check(r$team_member_count==1L&&r$team_missing_history_count==1L&&identical(r$team_missing_history_ids,"001")&&is.na(r$team_prev_points_weighted_avg),"leading-zero mismatch silently recoded")
  "real no-history cases retain member count and exact missing IDs"
}
guards$strict_numbered_scalar_types <- function(){
  bad<-list(TRUE,FALSE,NA,logical(),matrix("a",nrow=1),matrix(c("a","b"),nrow=1),
    array("a",dim=c(1,1,1)),list("a"),list(c("a","b")),c("a","b"),character(),
    as.raw(1),1+0i,as.Date("2020-01-01"),as.POSIXct("2020-01-01",tz="UTC"),I("a"),structure(1,class="custom_id"))
  for(value in bad){
    row<-structure(list(Member_1_ID=value),class="data.frame",row.names=1L)
    must_error(e$extract_member_ids_backtest(row))
  }
  check(identical(e$extract_member_ids_backtest(numbered(factor("athlete:A"),factor("athlete:B"))),c("athlete:A","athlete:B")),"factor labels not deliberately supported")
  "17 unsupported container/logical/class/scalar shapes rejected; factor labels supported"
}
guards$unsafe_ids_reject_at_both_lookup_sides <- function(){
  for(value in c(0,-1,1.5,NA_real_,NaN,Inf,2^53)){
    must_error(e$extract_member_ids_backtest(data.frame(Member_1_ID=value)))
    must_error(e$get_weighted_prev_points_all_backtest(history(value,10),"1",reference,params))
    must_error(e$get_weighted_prev_points_all_backtest(history(1,10),value,reference,params))
    must_error(e$retained_race_field(race,roster(value)))
  }
  "unsafe numeric keys rejected consistently at parser/history/query/roster boundaries"
}
guards$training_label_boundary_uses_shared_identity <- function(){
  f<-roster("100000",team=TRUE);label<-data.frame(event_id="identity-event",ID=100000,Place=1,points=100,Date=reference,Sex="M")
  prepared<-e$prepare_team_training_data_backtest(label,history(c("athlete:A","athlete:B")),params,f)
  check(nrow(prepared)==1L&&identical(prepared$athlete_id,"100000")&&prepared$team_member_count==2L&&eq(prepared$team_prev_points_weighted_avg,15),"numeric training label failed retained string roster lookup")
  for(sport in c("cross-country","alpine","biathlon","skijump","nordic-combined"))check(!any(c("team_member_count","team_missing_history_count","team_missing_history_ids")%in%e$get_team_explanatory_vars_backtest(sport)),"coverage metadata entered model predictor allowlist")
  "training identity matches; added coverage metadata never selected as predictors"
}
guards$canonical_duplicate_members_and_scoring_rows_reject <- function(){
  must_error(e$validated_member_ids(c(100000,100000)))
  p<-data.frame(event_id="identity-event",athlete_id=c(100000,100000),prob_top_1=c(.8,.2))
  a<-data.frame(event_id="identity-event",athlete_id=c("100000","100001"),Place=1:2)
  must_error(e$calculate_brier_score(p,a,1))
  must_error(e$compute_team_member_weighted_points_backtest(character(),history(1,10),reference,params))
  "no member deduplication, duplicate join expansion or empty-lineup fallback"
}
for(name in names(guards))record(name,guards[[name]])
cat("SUMMARY",if(failures)"FAIL"else"PASS",paste("core",length(core),"cross_product",cross_count,"boundary_product",boundary_count,"guards",length(guards),"total_passed",passed,"failures",failures),sep="\t");cat("\n")
quit(status=if(failures)1L else 0L)
