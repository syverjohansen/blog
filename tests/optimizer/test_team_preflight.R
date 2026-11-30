# Real route/roster/caller dispatch; IO/log/search/worker boundaries are sentinels.
suppressPackageStartupMessages(library(dplyr))
a<-commandArgs(trailingOnly=TRUE);tree<-normalizePath(a[[1]],mustWork=TRUE)
e<-new.env(parent=globalenv())
for(file in c('scoring-metrics.R','backtest-engine.R','param-optimizer.R'))for(x in parse(file.path(tree,'content/post/optimization',file))) {
 if(is.call(x)&&identical(x[[1]],as.name('<-'))&&is.symbol(x[[2]])&&is.call(x[[3]])&&identical(x[[3]][[1]],as.name('function')))eval(x,e)
}
source(file.path(tree,'content/post/optimization/param-grid.R'),local=e)
e$BACKTEST_N_SIMULATIONS<-2L
hash<-strrep('a',64)
race<-data.frame(event_id='fixture:selection',Date=as.Date('2020-01-01'),Sex='M',Season=2020,RaceType='Relay')
field<-data.frame(RaceType='Relay',Distance=7.5,event_id=race$event_id,athlete_id=c('team:A','team:B'),source_athlete_id=c('team:A','team:B'),source_namespace='fixture',source_event_id='selection',stage='final',target='unconditional_final',Date=race$Date,Sex='M',Season=2020,observed_at='2019-12-31T22:00:00Z',information_cutoff_at='2019-12-31T23:00:00Z',source_sha256=hash,event_scope_sha256=hash,roster_sha256=hash,retention_receipt_id='SYNTHETIC-ONLY',retention_verified=TRUE,MemberIDs=c('a,b','c,d'),membership_source_sha256=hash)
ctx<-list(train_end='2019-12-31',selection_start='2020-01-01',selection_end='2020-12-31',calibration_start='2021-01-01',calibration_end='2021-12-31',test_start='2022-01-01',test_end='2022-12-31',rosters=field,rating_state_provenance=list(status='supplied_historical_uncertified'))
variants<-list(
 missing_membership_digest=function(f){f$membership_source_sha256<-NULL;f},
 duplicate_member=function(f){f$MemberIDs[1]<-'a,a';f},
 future_rating_feature=function(f){f$Avg_Pelo<-100;f$feature_available_at<-'2020-01-01T01:00:00Z';f$feature_snapshot_sha256<-hash;f},
 invalid_membership_digest=function(f){f$membership_source_sha256<-'invalid';f},
 missing_members=function(f){f$MemberIDs<-NULL;f},
 malformed_members=function(f){f$MemberIDs[1]<-'a,,b';f},
 missing_feature_evidence=function(f){f$Avg_Pelo<-100;f},
 invalid_feature_digest=function(f){f$Avg_Pelo<-100;f$feature_available_at<-'2019-12-31T21:00:00Z';f$feature_snapshot_sha256<-'bad';f})
# Every real external side effect in the public paths is guarded. If the gate
# is late, the sentinel raises a plain error instead of a contract rejection.
for(name in c('init_optim_logging','optim_phase_start','load_chrono_data','load_individual_chrono_for_team',
              'log_info','log_appender','log_threshold','makeCluster','save_results')) {
 assign(name,local({n<-name;function(...)stop(paste('REACHED_SIDE_EFFECT',n))}),e)
}
reject<-function(expr){x<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(x,'backtest_contract_error'));invisible(x)}
callers<-list(
 optimize=function(c)e$optimize_params('biathlon','men','Relay',evaluation_context=c),
 evaluate=function(c)e$evaluate_params(list(),race,data.frame(),sport='biathlon',gender='men',race_type='Relay',evaluation_context=c),
 grid=function(c)e$run_grid_search('biathlon','men','Relay',evaluation_context=c),
 random=function(c)e$run_random_search('biathlon','men','Relay',evaluation_context=c),
 sport=function(c)e$optimize_sport('biathlon','men',evaluation_context=c),
 quick=function(c)e$quick_evaluate_defaults('biathlon','men',evaluation_context=c),
 compare=function(c)e$compare_to_default('biathlon','men',list(),evaluation_context=c),
 test=function(c)e$test_optimization('biathlon','men',evaluation_context=c),
 sd=function(c)e$test_sd_ranges('biathlon','men',evaluation_context=c),
 parallel=function(c)e$test_parallel('biathlon','men',evaluation_context=c),
 batch=function(c)e$run_full_optimization('biathlon','men',evaluation_contexts=list(biathlon_men=c)))
if (length(a)>1L && a[[2]] == 'counterexamples') {
 failures<-0L
 for(name in names(variants)[1:3]) {
   bad<-ctx;bad$rosters<-variants[[name]](field)
   errors<-lapply(callers[c('optimize','evaluate')],function(fn)tryCatch(fn(bad),error=identity))
   ok<-all(vapply(errors,function(x)inherits(x,'backtest_contract_error'),logical(1)))
   if(!ok)failures<-failures+1L
   cat(if(ok)'PASS'else'FAIL',name,paste(vapply(errors,conditionMessage,character(1)),collapse=' | '),'\n')
 }
 quit(status=if(failures)1L else 0L)
}
for(name in names(variants)) {
 bad<-ctx;bad$rosters<-variants[[name]](field)
 # Original reviewer three variants, through the actual team dispatch APIs.
 reject(e$validate_evaluation_context(bad,'biathlon','Relay'))
 for(declaration in c('event_mode','race_type')) {
   declared<-bad;declared$rosters[[declaration]]<-if(declaration=='event_mode')'team' else 'Relay'
   for(fn in callers)reject(fn(declared))
 }
 reject(callers$optimize(bad));reject(callers$evaluate(bad))
 reject(e$backtest_races(race,data.frame(),list(),sport='biathlon',gender='men',race_type='Relay',retained_rosters=bad$rosters))
 cat('PASS',name,'team route/default/convenience/batch/direct dispatch reject before IO\n')
}
# Default contexts must not infer individual from missing membership evidence.
no_mode<-ctx;no_mode$rosters$MemberIDs<-NULL;no_mode$rosters$membership_source_sha256<-NULL
for(fn in callers[c('sport','quick','compare','test','sd','parallel','batch')])reject(fn(no_mode))
# Explicit routes allow legacy scoped contexts without new per-event columns.
stopifnot(isTRUE(e$validate_evaluation_context(ctx,'biathlon','Relay')))
# Mixed/default context: teams and individuals have independent mode/route.
team<-field;team$race_type<-'Relay';team$event_mode<-'team'
ind<-field;ind$event_id<-'fixture:individual';ind$source_event_id<-'individual';ind$athlete_id<-c('athlete:A','athlete:B');ind$source_athlete_id<-ind$athlete_id
ind$race_type<-'Sprint';ind$event_mode<-'individual';ind$RaceType<-'Sprint';ind$Distance<-7.5;ind$MemberIDs<-NA_character_;ind$membership_source_sha256<-NA_character_
mixed<-ctx;mixed$rosters<-rbind(team,ind)
stopifnot(isTRUE(e$validate_evaluation_context(mixed,'biathlon',NULL)),
          isTRUE(e$validate_evaluation_context(mixed,'biathlon','Relay')))
for(name in names(variants)) {
 bad<-mixed;bad$rosters<-dplyr::bind_rows(variants[[name]](team),ind)
 for(fn in callers)reject(fn(bad))
}
# Full valid team feature evidence passes, and individually tagged rows are not
# required to carry lineups. Contradictory/unknown/row-inconsistent modes fail.
valid<-ctx;valid$rosters$event_mode<-'team';valid$rosters$Avg_Pelo<-100
valid$rosters$feature_available_at<-'2019-12-31T21:00:00Z';valid$rosters$feature_snapshot_sha256<-hash
stopifnot(isTRUE(e$validate_evaluation_context(valid,'biathlon','Relay')))
for(mode in c('individual','unknown',NA_character_)){bad<-valid;bad$rosters$event_mode<-mode;reject(e$validate_evaluation_context(bad,'biathlon','Relay'))}
bad<-mixed;bad$rosters$event_mode[1]<-'individual';reject(e$validate_evaluation_context(bad,'biathlon',NULL))
bad<-mixed;bad$rosters$race_type[1:2]<-'unknown';reject(e$validate_evaluation_context(bad,'biathlon',NULL))
# Valid explicit team route really reaches the same history boundary; no IO runs.
x<-tryCatch(callers$evaluate(ctx),error=identity)
stopifnot(identical(conditionMessage(x),'REACHED_SIDE_EFFECT load_individual_chrono_for_team'))
cat('PASS valid explicit/default/mixed modes and retained features; unknown/conflicting modes reject; real team dispatch reaches guarded IO only after validation\n')
cat('SUMMARY team-aware preflight PASS (reviewer3 variants plus8-variant/caller/mixed-context guards); no IO/fits/search/simulation\n')
