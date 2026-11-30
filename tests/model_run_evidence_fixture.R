# A few synthetic athletes, no GAM/model fit. Exercise actual production functions.
a<-commandArgs(trailingOnly=TRUE); original<-a[1]; instrumented<-a[2]; root<-a[3]; helper<-a[4]
suppressPackageStartupMessages(library(dplyr))
make_env<-function(path,enabled){
 e<-new.env(parent=globalenv());sys.source(helper,e);e$NN_EVIDENCE_ENABLED<-enabled
 e$ENHANCED_LOGGING<-FALSE;e$log_info<-e$log_warn<-e$log_error<-function(...)invisible(NULL)
 e$SIMULATION_SEED<-24680L;e$N_SIMULATIONS<-53L;e$N_HISTORY_REQUIRED<-8;e$N_GAM_SAMPLES<-2
 e$GAM_FILL_WEIGHT_FACTOR<-.2;e$DECAY_LAMBDA<-.002;e$SD_SCALE_FACTOR<-.8;e$SD_MIN<-12;e$SD_MAX<-24
 e$POSITION_THRESHOLDS<-c(1L,3L,5L,10L,30L)
 e$wc_points<-c(100,95,90,85,80,75,72,69,66,63,60,58,56,54,52,50,48,46,44,42,40,38,36,34,32,30,28,26,24,22,20,19,18,17,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
 for(x in parse(path))if(is.call(x)&&identical(x[[1]],as.name('<-'))&&as.character(x[[2]])[1] %in% c('get_points','build_athlete_distribution','simulate_race_positions'))eval(x,e)
 e
}
h<-bind_rows(lapply(c(101L,102L,103L),function(id){n<-if(id==103L)2L else 8L
 data.frame(ID=id,Date=as.Date('2026-01-20')-seq_len(n)*10,Season=2026L,Race=seq_len(n),City='Synthetic',
 Distance='20',Technique='F',MS=1L,Place=if(id==101L)c(1L,1L,2L,3L,5L,7L,9L,10L) else seq_len(n)*2L,
 Period=c(rep(1L,min(n,3L)),rep(2L,max(0L,n-3L))),AltitudeCategory=0L,points=100-seq_len(n)*5,
 prev_points_weighted=60,Pelo_pct=.9)}))
h$AltitudeCategory[h$ID==101L & h$Period==1L]<-1L
fallback<-h[1,,drop=FALSE];fallback$ID<-105L;fallback$Date<-as.Date(NA);h<-bind_rows(h,fallback)
point_env<-make_env(original,FALSE);h$points<-sapply(h$Place,point_env$get_points)
roster<-data.frame(ID=c(101L,102L,103L,104L,105L,106L),Skier=c('Fixture A','Fixture B','Fixture sparse','Fixture newcomer','Fixture nonfinite','Fixture excluded'),Nation='Fixture',In_FIS_List=TRUE)
race<-data.frame(Startlist='https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=999999',Date='2026-01-21',Sex='M',City='Synthetic',Distance='20',Technique='F',MS=1L,Period=1L,Elevation=1500)
# Construct a known-coefficient object; never estimate a model in this fixture.
fake<-structure(list(coefficients=c('(Intercept)'=10.25,'s(prev_points_weighted).1'=2.125),
 family=list(family='gaussian',link='identity'),formula=points~s(prev_points_weighted),smooth=list(list(label='s(prev_points_weighted)',term='prev_points_weighted',bs.dim=2,first.para=2,last.para=2))),class=c('gam','glm','lm'))
run<-function(e,on,sprint=FALSE,reset=TRUE){
 if(reset)set.seed(e$SIMULATION_SEED)
 chrono<-h;today<-race;rtype<-'Distance_F_Ms'
 if(sprint){chrono$Distance<-'Sprint';chrono$MS<-0L;today$Distance<-'Sprint';today$MS<-0L;today$Startlist<-sub('999999','888888',today$Startlist);rtype<-'Sprint_F'}
 if(on){e$nn_evidence_fit('men',rtype,fake,'prev_points_weighted',chrono)
 e$nn_evidence_begin_event(today,'men',rtype,list(decay_lambda=.002,n_history_required=8,gam_fill_weight_factor=.2,sd_scale_factor=.8,sd_min=12,sd_max=24),roster)}
 d<-list()
 for(id in roster$ID){
  f<-chrono[chrono$ID==id,,drop=FALSE];f<-head(f,1)
  if(on)e$nn_evidence_input(id,f,55.75,11.25,'prev_points_weighted')
  d[[as.character(id)]]<-e$build_athlete_distribution(id,rtype,chrono,55.75,11.25,n_history=8,
   decay_lambda=.002,gam_fill_weight_factor=.2,reference_date=as.Date('2026-01-21'),today_race=today)
 }
 d[['106']]$athlete_id<-NA_integer_
 out<-e$simulate_race_positions(d,n_simulations=53L,position_thresholds=if(sprint)c(1L,3L,6L,12L,30L) else c(1L,3L,5L,10L,30L))
 seed<-.Random.seed
 if(on){e$nn_evidence_end_event();e$nn_evidence_finish();stopifnot(identical(seed,.Random.seed))}
 list(distributions=d,results=out,rng=seed)
}
oldenv<-make_env(original,FALSE);old<-list(run(oldenv,FALSE),run(oldenv,FALSE,TRUE,FALSE))
newenv<-make_env(instrumented,TRUE);new<-list(run(newenv,TRUE),run(newenv,TRUE,TRUE,FALSE))
stopifnot(identical(old,new))
saveRDS(list(original=old,instrumented=new),file.path(root,'parity.rds'))
writeLines('PASS identical distributions/results/RNG state across two sequential events, distance+sprint,53 draws each,6 roster athletes,partial field,sparse/newcomer,nonfinite fallback,positive period/altitude and nonzero GAM variance. No model fitting.',file.path(root,'parity.txt'))
