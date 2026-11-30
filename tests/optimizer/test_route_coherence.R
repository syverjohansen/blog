# Actual registry, preflight and production event selectors; synthetic only.
suppressPackageStartupMessages(library(dplyr))
a<-commandArgs(trailingOnly=TRUE);tree<-normalizePath(a[[1]],mustWork=TRUE)
e<-new.env(parent=globalenv())
for(file in c('scoring-metrics.R','backtest-engine.R','param-optimizer.R'))for(x in parse(file.path(tree,'content/post/optimization',file))) {
 if(is.call(x)&&identical(x[[1]],as.name('<-'))&&is.symbol(x[[2]])&&is.call(x[[3]])&&identical(x[[3]][[1]],as.name('function')))eval(x,e)
}
source(file.path(tree,'content/post/optimization/param-grid.R'),local=e)
e$BACKTEST_N_SIMULATIONS<-2L
hash<-strrep('a',64)
field<-function(event='event',mode='team',canonical='Relay',source='Relay',distance=7.5,n=6){
 x<-data.frame(event_id=event,athlete_id=paste0('id:',seq_len(n)),source_athlete_id=paste0('id:',seq_len(n)),source_namespace='fixture',source_event_id=event,
  stage='final',target='unconditional_final',Date=as.Date('2020-01-01'),Sex='M',Season=2020,
  observed_at='2019-12-31T22:00:00Z',information_cutoff_at='2019-12-31T23:00:00Z',source_sha256=hash,event_scope_sha256=hash,roster_sha256=hash,
  retention_receipt_id='SYNTHETIC-TEST-ONLY',retention_verified=TRUE,MemberIDs=paste0('member:',seq_len(n),',other:',seq_len(n)),membership_source_sha256=hash,
  RaceType=source,Distance=distance)
 if(!is.null(mode))x$event_mode<-mode
 if(!is.null(canonical))x$race_type<-canonical
 x
}
context<-function(rows)list(train_end='2019-12-31',selection_start='2020-01-01',selection_end='2020-12-31',calibration_start='2021-01-01',calibration_end='2021-12-31',test_start='2022-01-01',test_end='2022-12-31',rosters=rows,rating_state_provenance=list(status='supplied_historical_uncertified'))
reject<-function(expr){x<-tryCatch({force(expr);NULL},error=identity);stopifnot(inherits(x,'backtest_contract_error'));invisible(x)}
# Exact review reproducers, including the ACTUAL six-team selector.
variants<-list(missing_digest=function(x){x$membership_source_sha256<-NULL;x},duplicate=function(x){x$MemberIDs[1]<-'a,a';x},future_feature=function(x){x$Avg_Pelo<-100;x$feature_available_at<-'2020-01-01T01:00:00Z';x$feature_snapshot_sha256<-hash;x})
for(n in c('init_optim_logging','optim_phase_start','load_chrono_data','load_individual_chrono_for_team'))assign(n,local({name<-n;function(...)stop(paste('REACHED',name))}),e)
original_failures<-0L
for(n in names(variants)){
 rows<-variants[[n]](field(mode='individual',canonical='Sprint'))
 ctx<-context(rows)
 probes<-list(
   function()e$validate_evaluation_context(ctx,'biathlon','Relay'),
   function()e$optimize_params('biathlon','men','Relay',evaluation_context=ctx),
   function()e$run_grid_search('biathlon','men','Relay',evaluation_context=ctx),
   function()e$run_random_search('biathlon','men','Relay',evaluation_context=ctx),
   function()e$evaluation_stage_races('biathlon',data.frame(event_id='event'),'Relay',ctx,'selection'))
 results<-vapply(probes,function(fn)inherits(tryCatch(fn(),error=identity),'backtest_contract_error'),logical(1))
 if(!all(results))original_failures<-original_failures+1L
 cat(if(all(results))'PASS'else'FAIL',n,'preflight/public caller/actual production selection before IO\n')
}
if(length(a)>1L&&a[[2]]=='counterexamples')quit(status=if(original_failures)1L else 0L)
stopifnot(original_failures==0L)
# Independent expected table: registry source aliases may overlap within a
# family, but canonical selection is exact. Relay leg lengths never make an
# individual event. Each source row lists its supported canonical predicates.
cases<-list(
 list(source='Sprint',distance=7.5,mode='individual',allowed='Sprint'),
 list(source='Individual',distance=20,mode='individual',allowed='Individual'),
 list(source='Pursuit',distance=12.5,mode='individual',allowed=c('Pursuit','Mass_Start')),
 list(source='Mass Start',distance=15,mode='individual',allowed=c('Individual','Mass_Start')),
 list(source='Relay',distance=7.5,mode='team',allowed='Relay'),
 list(source='Mixed Relay',distance=6,mode='team',allowed='Mixed_Relay'),
 list(source='Single Mixed Relay',distance=6,mode='team',allowed='Single_Mixed_Relay'))
routes<-names(e$BIATHLON_RACE_TYPES);team_routes<-c('Relay','Mixed_Relay','Single_Mixed_Relay')
route_mode<-function(route)if(route%in%team_routes)'team'else'individual'
count<-0L
for(src in cases)for(can in c(NA_character_,routes))for(mode in c(NA_character_,'individual','team'))for(request in c(NA_character_,routes)){
 canonical<-if(is.na(can))NULL else can;declared<-if(is.na(mode))NULL else mode;explicit<-if(is.na(request))NULL else request
 resolved_mode<-if(!is.null(canonical))route_mode(canonical)else if(!is.null(declared))declared else if(!is.null(explicit))route_mode(explicit)else NULL
 valid<-!is.null(resolved_mode)&&identical(resolved_mode,src$mode)&&
   (is.null(declared)||identical(declared,resolved_mode))&&(is.null(canonical)||canonical%in%src$allowed)
 selected<-valid&&(if(is.null(explicit))resolved_mode=='individual'else if(!is.null(canonical))canonical==explicit else resolved_mode==route_mode(explicit)&&explicit%in%src$allowed)
 rows<-field(mode=declared,canonical=canonical,source=src$source,distance=src$distance)
 ctx<-context(rows)
 v<-tryCatch(e$validate_evaluation_context(ctx,'biathlon',explicit),error=identity)
 stopifnot(inherits(v,'backtest_contract_error')==(!valid||(!is.null(explicit)&&!selected)))
 selected_rows<-tryCatch(e$get_calibration_races('biathlon',data.frame(event_id='event'),2020,explicit,min_field_size=2,retained_rosters=rows),error=identity)
 if(valid && inherits(selected_rows,'error'))stop(paste(src$source,can,mode,request,conditionMessage(selected_rows)))
 if(!valid)stopifnot(inherits(selected_rows,'backtest_contract_error'))else stopifnot(!inherits(selected_rows,'error'),nrow(selected_rows)==as.integer(selected))
 count<-count+1L
}
cat('PASS',count,'table cross-product: source families x canonical routes/absent x modes/absent x explicit/default; actual selection equals preflight policy\n')
# Legitimate mixed canonical context: each explicit method sees precisely its
# event, while the default comparator includes individual events only.
rows<-bind_rows(lapply(seq_along(cases),function(i){x<-cases[[i]];field(paste0('event:',i),x$mode,routes[i],x$source,x$distance,n=20)}))
# Registry order is Sprint Individual Pursuit Mass_Start Relay Mixed Single.
ctx<-context(rows)
for(request in c(NA_character_,routes)){
 explicit<-if(is.na(request))NULL else request
 stopifnot(isTRUE(e$validate_evaluation_context(ctx,'biathlon',explicit)))
 selected<-e$evaluation_stage_races('biathlon',data.frame(event_id=unique(rows$event_id)),explicit,ctx,'selection')
 expected<-if(is.null(explicit))paste0('event:',1:4)else paste0('event:',match(explicit,routes))
 stopifnot(setequal(as.character(selected$event_id),expected))
}
cat('PASS mixed context production stage selection: exact canonical cohorts, default individual comparator\n')
# Existing supported source aliases across all sports stay registry-checked.
aliases<-list(
 list(sport='alpine',route='Combined',mode='individual',meta=list(Distance='Alpine Combined')),
 list(sport='alpine',route='Combined',mode='individual',meta=list(Distance='Combined')),
 list(sport='cross-country',route='Mixed_Relay',mode='team',meta=list(Distance='Rel')),
 list(sport='cross-country',route='Relay',mode='team',meta=list(Distance='Rel')),
 list(sport='cross-country',route='Team_Sprint',mode='team',meta=list(Distance='Ts')),
 list(sport='cross-country',route='Distance_Ms',mode='individual',meta=list(Distance='20',Technique='F',MS=1)),
 list(sport='nordic-combined',route='Team_Sprint',mode='team',meta=list(Distance='Team Sprint',RaceType='Team Sprint')),
 list(sport='nordic-combined',route='Individual_Compact',mode='individual',meta=list(Distance='IndividualCompact',RaceType='Compact')),
 list(sport='skijump',route='Team_Large',mode='team',meta=list(Hill='Large',HillSize=130,RaceType='Team')),
 list(sport='skijump',route='Team_Large',mode='team',meta=list(Hill='Large',HillSize=130,RaceType='Team Large')),
 list(sport='skijump',route='Mixed_Team',mode='team',meta=list(Hill='Normal',HillSize=100,RaceType='Team Normal')),
 list(sport='skijump',route='Large_Hill',mode='individual',meta=list(Hill='Large',HillSize=130,RaceType='Individual')))
# Complete registry coverage, including each additional source spelling below.
for(route in c('Downhill','Super_G','Giant_Slalom','Slalom')) {
 label<-c(Downhill='Downhill',Super_G='Super G',Giant_Slalom='Giant Slalom',Slalom='Slalom')[[route]]
 aliases[[length(aliases)+1L]]<-list(sport='alpine',route=route,mode='individual',meta=list(Distance=label))
}
for(tech in c('C','F')) {
 aliases[[length(aliases)+1L]]<-list(sport='cross-country',route=paste0('Sprint_',tech),mode='individual',meta=list(Distance='Sprint',Technique=tech))
 for(start in c('Ind','Ms'))aliases[[length(aliases)+1L]]<-list(sport='cross-country',route=paste0('Distance_',tech,'_',start),mode='individual',meta=list(Distance='20',Technique=tech,MS=if(start=='Ms')1 else 0))
}
for(x in list(c('Individual','Individual','Individual'),c('Individual_Compact','Compact','Compact'),c('Mass_Start','Mass Start','Mass Start'),c('Sprint','Sprint','Sprint'),c('Team','Team','Team'))) {
 aliases[[length(aliases)+1L]]<-list(sport='nordic-combined',route=x[1],mode=if(x[1]=='Team')'team'else'individual',meta=list(Distance=x[2],RaceType=x[3]))
}
for(x in list(c('Normal_Hill','Normal','100','Individual'),c('Flying_Hill','Flying','200','Individual'),c('Team_Normal','Normal','100','Team Normal'),c('Mixed_Team','Large','130','Mixed Team'),c('Mixed_Team','Large','130','Team Flying'),c('Mixed_Team','Large','130','Team Large'))) {
 aliases[[length(aliases)+1L]]<-list(sport='skijump',route=x[1],mode=if(x[1]%in%c('Normal_Hill','Flying_Hill'))'individual'else'team',meta=list(Hill=x[2],HillSize=as.numeric(x[3]),RaceType=x[4]))
}
for(x in cases)for(key in x$allowed)aliases[[length(aliases)+1L]]<-list(sport='biathlon',route=key,mode=x$mode,meta=list(RaceType=x$source,Distance=x$distance))
for(x in aliases){
 f<-field(mode=x$mode,canonical=x$route);f$RaceType<-NULL;f$Distance<-NULL
 for(col in names(x$meta))f[[col]]<-x$meta[[col]]
 stopifnot(isTRUE(e$validate_evaluation_context(context(f),x$sport,x$route)))
 selected<-e$get_calibration_races(x$sport,data.frame(event_id='event'),2020,x$route,min_field_size=2,retained_rosters=f)
 stopifnot(nrow(selected)==1L)
}
for(sport in c('cross-country','alpine','biathlon','nordic-combined','skijump'))stopifnot(setequal(names(e$get_sport_race_types(sport)),unique(vapply(Filter(function(x)x$sport==sport,aliases),function(x)x$route,character(1)))))
cat('PASS',length(aliases),'supported source aliases covering every registered route across five sports; canonical keys never silently aliased\n')
# Unknown canonical spellings and unknown explicit aliases fail, not fallback.
for(alias in c('Mixed Relay','relay','Sprint_F_typo')){
 f<-field(canonical=alias);reject(e$validate_evaluation_context(context(f),'biathlon','Relay'))
 reject(e$validate_evaluation_context(context(field()),'biathlon',alias))
}
cat('SUMMARY coherent route policy PASS; no IO/model fits/search/forecasts\n')
