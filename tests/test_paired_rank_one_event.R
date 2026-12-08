# Explicit declaration-only synthetic tests. No GAM fitting or actual histories.
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==4L)
repo <- normalizePath(args[[1]]);production <- normalizePath(args[[2]])
parameters <- normalizePath(args[[3]]);out <- normalizePath(args[[4]],mustWork=TRUE)
suppressPackageStartupMessages(library(dplyr))
source(file.path(repo,'pipelines/paired_rank_one_event.R'),local=TRUE)
source(file.path(repo,'pipelines/paired_rank_geometry_r.R'),local=TRUE)
e <- new.env(parent=globalenv())
rank_smoke_load(production,c('get_points','filter_positive_coefficients','get_explanatory_vars',
 'train_points_gam','build_athlete_distribution','simulate_race_positions'),
 c('race_types','wc_points','N_GAM_SAMPLES','POSITION_THRESHOLDS'),e)
rank_smoke_load(parameters,'get_sport_params','SPORT_PARAMS',e)
for (name in c('log_info','log_warn','log_error'))assign(name,function(...)invisible(NULL),e)
e$NN_EVIDENCE_ENABLED<-FALSE;e$ENHANCED_LOGGING<-FALSE
original_body<-body(e$simulate_race_positions);learner_body<-body(e$train_points_gam)
fixture<-paste(readLines(file.path(repo,'tests/fixtures/base_rank_R_4_5_1.txt')),collapse='\n')
ids<-c('synthetic-a','synthetic-b','synthetic-c')
d<-lapply(seq_along(ids),function(i)list(athlete_id=ids[[i]],mean=c(99,95,1)[[i]],sd=c(4,7,3)[[i]],
 unadjusted_mean=c(99,95,1)[[i]],period_adj=0,altitude_adj=0,n_gam_fill=0,n_actual_races=18,adjustment=0))
normal_calls<-0L;normal_values<-0L;sim_draws<-NULL
e$rnorm<-function(n,mean=0,sd=1){normal_calls<<-normal_calls+1L;normal_values<<-normal_values+n;v<-stats::rnorm(n,mean,sd);sim_draws<<-v;v}
set.seed(17);initial<-.Random.seed
reference<-e$simulate_race_positions(d,4L,c(1,3,5,10,30),1,5,100,max_points=100)
reference_rng<-.Random.seed
stopifnot(normal_calls==1L,normal_values==12L)
normal_calls<-0L;normal_values<-0L;observation<-NULL
record<-function(x,field){stopifnot(identical(as.character(field),ids));observation<<-rank_geometry_observe(list(
 schema_id='nordicnumbers.rank-geometry-r-request/v1',athlete_ids=ids,latent_scores=x,
 expected_r_version='R version 4.5.1 (2025-06-13)',expected_base_rank_text=fixture));observation$A0_ranks}
port<-rank_smoke_port(e$simulate_race_positions,record,e)
.Random.seed<-initial
candidate_baseline<-port(d,4L,c(1,3,5,10,30),1,5,100,max_points=100)
stopifnot(identical(candidate_baseline,reference),identical(.Random.seed,reference_rng),
 normal_calls==1L,normal_values==12L,identical(body(e$simulate_race_positions),original_body),
 identical(body(e$train_points_gam),learner_body),observation$rank_calls==4L,observation$uniform_variates==12L)
jsonlite::write_json(list(raw_normal=sim_draws,source_a0=reference,latent=observation$latent_scores),file.path(out,'synthetic-normal-parity.json'),auto_unbox=TRUE,digits=17)
# Invalid port shape/declaration stops; do not reinterpret a new production method.
invalid<-e$simulate_race_positions;body(invalid)<-quote(data.frame())
stopifnot(inherits(try(rank_smoke_port(invalid,record,e),silent=TRUE),'try-error'))
# Real source distribution on SYNTHETIC in-memory prior rows; no fit/predict.
h<-data.frame(ID=c('synthetic-a','synthetic-a'),City=c('Synthetic','Synthetic'),Date=as.Date(c('2025-12-01','2025-12-03')),
 Distance=c('10','10'),Technique=c('F','F'),MS=c(0,0),Place=c(5,4),points=c(15,30),Period=c(1,1),AltitudeCategory=c(0,0))
args_dist<-list(athlete_id='synthetic-a',race_type_key='Distance_F_Ind',chrono_data=h,
 gam_prediction=40,gam_residual_sd=2,n_history=3,n_gam_samples=0,gam_fill_weight_factor=1,
 decay_lambda=.01,reference_date=as.Date('2025-12-07'),today_race=list(Elevation=186,Period=1))
rm('rnorm',envir=e)
set.seed(23);distribution_reference<-do.call(e$build_athlete_distribution,args_dist);distribution_rng<-.Random.seed
fill_calls<-0L;fill_values<-0L
e$rnorm<-function(n,mean=0,sd=1){fill_calls<<-fill_calls+1L;fill_values<<-fill_values+n;stats::rnorm(n,mean,sd)}
set.seed(23);distribution_observed<-do.call(e$build_athlete_distribution,args_dist)
stopifnot(identical(distribution_reference,distribution_observed),identical(.Random.seed,distribution_rng),
 fill_calls==1L,fill_values==distribution_observed$n_gam_fill)
# Save tiny synthetic proof, never model coefficients or a real field.
writeLines(c('PASS source simulator A0 dataframe exact; one12-normal call; postRNG exact',
 'PASS source distribution/fills/mean/SD exact; fill normal call and postRNG exact',
 'PASS learner declarations unchanged; no fit/predict; invalid port rejected'),file.path(out,'R-parity.txt'))
cat('PASS tiny source declarations:24toy simulation normals plus source fill toys;0fits/realforecasts\n')
