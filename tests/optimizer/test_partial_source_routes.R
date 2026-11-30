# Actual predicate/preflight/selection/dispatch functions; no real IO/inference.
a<-commandArgs(trailingOnly=TRUE);tree<-normalizePath(a[[1]],mustWork=TRUE)
text<-readLines(file.path(tree,'tests/optimizer/test_route_coherence.R'))
# Reuse constructors and alias fixtures only, never prior assertions/resolver doubles.
header<-text[seq_len(which(grepl('^# Exact review',text))[1]-1L)]
eval(parse(text=header),globalenv())
for(n in c('init_optim_logging','optim_phase_start','load_chrono_data','load_individual_chrono_for_team','build_athlete_distribution_backtest','log_info','log_threshold','log_appender','dir.create'))assign(n,local({name<-n;function(...)stop(paste('REACHED',name))}),e)
reject<-function(expr){x<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(x,'backtest_contract_error'));invisible(x)}
e$LOG_DIR<-file.path(tempdir(),'NO-WRITES-ALLOWED-partial-source')
e$dir.exists<-function(...)FALSE
failures<-0L;public_cases<-0L
for(source in c('Team','Team Sprint'))for(partial in c('Distance-only','RaceType-only'))for(can in list('Sprint',NULL)){
 rows<-field(mode='individual',canonical=can,source=source,distance=source,n=20)
 if(partial=='Distance-only')rows$RaceType<-NULL else rows$Distance<-NULL
 rows$membership_source_sha256<-NULL;ctx<-context(rows)
 races<-data.frame(event_id='event',Date=as.Date('2020-01-01'),Sex='M',Season=2020)
 probes<-list(
  function()e$validate_evaluation_context(ctx,'nordic-combined','Sprint'),
  function()e$evaluation_stage_races('nordic-combined',data.frame(event_id='event'),'Sprint',ctx,'selection'),
  function()e$optimize_params('nordic-combined','men','Sprint',evaluation_context=ctx),
  function()e$run_grid_search('nordic-combined','men','Sprint',evaluation_context=ctx),
  function()e$run_random_search('nordic-combined','men','Sprint',evaluation_context=ctx),
  function()e$optimize_sport('nordic-combined','men',evaluation_context=ctx),
  function()e$quick_evaluate_defaults('nordic-combined','men',evaluation_context=ctx),
  function()e$compare_to_default('nordic-combined','men',list(),evaluation_context=ctx),
  function()e$test_optimization('nordic-combined','men',evaluation_context=ctx),
  function()e$test_sd_ranges('nordic-combined','men',evaluation_context=ctx),
  function()e$test_parallel('nordic-combined','men',evaluation_context=ctx),
  function()e$run_full_optimization('nordic-combined','men',evaluation_contexts=setNames(list(ctx),'nordic-combined_men')),
  function()e$backtest_race(races,data.frame(),list(),sport='nordic-combined',gender='men',race_type='Sprint',retained_rosters=rows),
  function()e$backtest_races(races,data.frame(),list(),sport='nordic-combined',gender='men',race_type='Sprint',retained_rosters=rows),
  function()e$evaluate_params(list(),races,data.frame(),sport='nordic-combined',gender='men',race_type='Sprint',evaluation_context=ctx))
 results<-vapply(probes,function(fn)inherits(tryCatch(fn(),error=identity),'backtest_contract_error'),logical(1))
 if(!all(results))failures<-failures+1L
 public_cases<-public_cases+length(probes)
 cat(if(all(results))'PASS'else'FAIL',source,partial,if(is.null(can))'scoped'else'canonical','actual public/selector/direct dispatch before IO/inference\n')
}
if(length(a)>1L&&a[[2]]=='counterexamples')quit(status=if(failures)1L else 0L)
stopifnot(failures==0L)
# The independent completion oracle evaluates actual registry functions over
# bounded representatives of every comparison/equality partition they contain.
# It does not use the partial evaluator or its expression visitor.
domains<-list(
 Distance=c(NA,'__other__','0','Sprint','Rel','Ts','Team','Team Sprint','Individual','IndividualCompact','Mass Start','Downhill','Super G','Giant Slalom','Slalom','Combined','Alpine Combined','7.5','10','12.5','15','20'),
 RaceType=c(NA,'__other__','Sprint','Individual','Pursuit','Mass Start','Relay','Mixed Relay','Single Mixed Relay','Compact','Team','Team Sprint','Team Large','Team Normal','Mixed Team','Team Flying'),
 Technique=c(NA,'__other__','C','F','P'),Hill=c(NA,'__other__','Normal','Large','Flying'),HillSize=c(NA,-1,84,85,119,120,184,185,999),MS=c(NA,-1,0,1,2))
oracle<-function(row,info){
 cols<-setdiff(all.vars(body(info$filter)),names(formals(info$filter)));missing<-setdiff(cols,names(row))
 if(!length(missing))return(info$filter(row))
 stopifnot(all(missing%in%names(domains)))
 grid<-expand.grid(domains[missing],stringsAsFactors=FALSE,KEEP.OUT.ATTRS=FALSE)
 full<-row[rep(1,nrow(grid)),,drop=FALSE]
 for(col in missing)full[[col]]<-grid[[col]]
 values<-info$filter(full)
 if(all(!is.na(values)&values))TRUE else if(all(!is.na(values)&!values))FALSE else NA
}
# Reuse the committed manual alias catalogue covering every registered route.
case_start<-which(grepl('^cases<-list',text))[1];case_end<-which(grepl('^routes<-names',text))[1]-1L
eval(parse(text=text[case_start:case_end]),globalenv())
alias_start<-which(grepl('^aliases<-list',text))[1];alias_end<-which(grepl('^for\\(x in aliases\\)',text))[1]-1L
eval(parse(text=text[alias_start:alias_end]),globalenv())
primitive_cases<-0L;subset_cases<-0L;decisive_teams<-0L;insufficient<-0L
for(alias in aliases){
 for(mask in 0:(2^length(alias$meta)-1L)){
  rows<-field(mode=alias$mode,canonical=alias$route,n=20);rows$Distance<-NULL;rows$RaceType<-NULL
  for(i in seq_along(alias$meta))if(bitwAnd(mask,bitwShiftL(1L,i-1L)))rows[[names(alias$meta)[i]]]<-alias$meta[[i]]
  normalized<-e$normalize_evaluation_route_metadata(rows[1,,drop=FALSE]);types<-e$get_sport_race_types(alias$sport)
  expected<-lapply(types,function(info)oracle(normalized,info))
  for(key in names(types)){
   actual<-e$evaluation_source_route_match(normalized,types[[key]])
   stopifnot(identical(actual,expected[[key]]));primitive_cases<-primitive_cases+1L
  }
  team_keys<-names(Filter(function(info)isTRUE(info$is_team),types))
  has_team<-any(vapply(expected[team_keys],isTRUE,logical(1)))
  no_team<-all(vapply(expected[team_keys],function(v)identical(v,FALSE),logical(1)))
  safe<-isTRUE(expected[[alias$route]])&&(if(alias$mode=='team')has_team else no_team)
  result<-tryCatch(e$validate_evaluation_context(context(rows),alias$sport,alias$route),error=identity)
  selected<-tryCatch(e$get_calibration_races(alias$sport,data.frame(event_id='event'),2020,alias$route,min_field_size=2,retained_rosters=rows),error=identity)
  if(safe){stopifnot(isTRUE(result),!inherits(selected,'error'));if(nrow(selected))stopifnot(identical(as.character(selected$event_id),'event'))}else{
   stopifnot(inherits(result,'backtest_contract_error'),inherits(selected,'backtest_contract_error'));insufficient<-insufficient+1L
  }
  if(has_team){
   # Even with only decisive partial evidence and no membership digest, a
   # declared individual must never bypass full team rejection.
   bad<-rows;bad$race_type<-NULL;bad$event_mode<-'individual';bad$membership_source_sha256<-NULL
   individual<-names(Filter(function(info)!isTRUE(info$is_team),types))[1]
   reject(e$validate_evaluation_context(context(bad),alias$sport,individual))
   reject(e$get_calibration_races(alias$sport,data.frame(event_id='event'),2020,individual,min_field_size=2,retained_rosters=bad))
   decisive_teams<-decisive_teams+1L
  }
  subset_cases<-subset_cases+1L
 }
}
cat('PASS',primitive_cases,'predicate/subset comparisons to independent completion oracle;',subset_cases,'all alias field subsets including every single deletion;',decisive_teams,'decisive partial team anti-downgrade cases;',insufficient,'insufficient/contradictory cohorts rejected\n')
# Exact three-valued primitives including is.na and membership operators.
check<-function(expr,row,want){info<-list(filter=eval(parse(text=paste0('function(d) ',expr))));stopifnot(identical(e$evaluation_source_route_match(row,info),want))}
empty<-data.frame(known=TRUE)
check('d$x == "Team" | d$missing == "Team"',data.frame(x='Team'),TRUE)
check('d$x == "Team" & d$missing == "Team"',data.frame(x='Other'),FALSE)
check('d$x == "Team" & d$missing == "Team"',data.frame(x='Team'),NA)
check('is.na(d$missing)',empty,NA);check('!(d$missing %in% c("Rel","Ts"))',empty,NA)
check('is.na(d$missing)',data.frame(missing=NA),TRUE)
# Proper partial NC team source remains usable with the full team evidence gate.
for(source in c('Team','Team Sprint'))for(partial in c('Distance-only','RaceType-only')){
 route<-if(source=='Team')'Team'else'Team_Sprint'
 good<-field(mode='team',canonical=route,source=source,distance=source,n=20)
 if(partial=='Distance-only')good$RaceType<-NULL else good$Distance<-NULL
 stopifnot(isTRUE(e$validate_evaluation_context(context(good),'nordic-combined',route)))
 bad<-good;bad$membership_source_sha256<-NULL
 reject(e$validate_evaluation_context(context(bad),'nordic-combined',route))
}
# Missing sport cannot disable source checks on actual inference entry points.
ind<-field(mode='individual',canonical=NULL,source='Sprint',distance=7.5,n=20)
race<-data.frame(event_id='event',Date=as.Date('2020-01-01'),Sex='M')
reject(e$evaluate_params(list(),race,data.frame(),evaluation_context=context(ind)))
reject(e$backtest_races(race,data.frame(),list(),retained_rosters=ind))
reject(e$backtest_race(race,data.frame(),list(),retained_rosters=ind))
# Quick default wrapper forwards actual sport to the same source gate.
e$load_chrono_data<-function(...)data.frame(event_id='event')
e$evaluation_stage_races<-function(...)race
e$evaluate_params<-function(...,sport,gender){stopifnot(identical(sport,'biathlon'),identical(gender,'men'));list(composite_score=0)}
e$format_metrics<-function(...)'fixture'
invisible(e$quick_evaluate_defaults('biathlon','men',evaluation_context=context(ind)))
cat('SUMMARY partial-source policy PASS;',public_cases,'NC actual caller/selection/direct-dispatch assertions; no IO/inference/fits/search/forecasts\n')
