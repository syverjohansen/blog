# Supplied-input regression: execute the actual unchanged production simulation
# function, then transport its returned matrices without drawing again.
suppressPackageStartupMessages(library(dplyr))
source('pipelines/cross_country_weekend_race_export.R')
expressions <- parse('content/post/cross-country/drafts/weekly-picks-simulation.R')
fun <- Filter(function(x) is.call(x) && identical(x[[1]],as.name('<-')) && identical(x[[2]],as.name('simulate_race_positions')),as.list(expressions))
stopifnot(length(fun)==1);eval(fun[[1]])
log_error <- function(...) stop(...)
dists <- lapply(1:35,function(i) list(athlete_id=as.character(i),mean=100-i,sd=8,
 n_actual_races=8,n_gam_fill=6,adjustment=0))
set.seed(1729)
result <- simulate_race_positions(dists,n_simulations=1000,position_thresholds=c(1,3,5,10,30),sd_scale_factor=1,sd_min=5,sd_max=35)
result$Skier <- paste('Actor',result$athlete_id);result$Nation <- 'NOR';result$Race_Prob <- ifelse(result$athlete_id=='1',1,.2)
pool <- data.frame(ID=as.character(1:35),Race1_Prob=ifelse(1:35==1,1,.2))
schedule <- data.frame(Sex=c('M','L'),Distance='Sprint',Technique='F',MS=0,
 Race_Date='12/12/2026',Startlist=paste0('https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=',c(52103,52102)))
root <- tempfile();dir.create(root)
plan <- data.frame(sex=c('M','L'),race_index=1,race_date='2026-12-12',source_race_id=c(52103,52102),final_native_id=c(52105,52104),distance='Sprint',technique='F',ms=0,
 output_file=c('52105-men-position-probabilities.csv','52104-ladies-position-probabilities.csv'))
planfile <- file.path(root,'plan.csv');write.csv(plan,planfile,row.names=FALSE)
results <- list(M=list(race_results=list(result)),L=list(race_results=list(result)))
pools <- list(M=pool,L=pool)
original <- serialize(results,NULL);seed <- .Random.seed
# Existing products stand in for their byte-preserving writer outputs.
legacy <- file.path(root,'existing-weekly.bin');writeBin(original,legacy);oldbytes <- readBin(legacy,'raw',n=file.info(legacy)$size)
output <- file.path(root,'export')
nn_export_existing_weekend_races(results,pools,schedule,planfile,output,1000,1729)
stopifnot(identical(seed,.Random.seed),identical(original,serialize(results,NULL)),
 identical(oldbytes,readBin(legacy,'raw',n=file.info(legacy)$size)))
table <- read.csv(file.path(output,plan$output_file[1]),check.names=FALSE)
stopifnot(nrow(table)==35,isTRUE(all.equal(table$Win,100*result$prob_top_1,tolerance=1e-12)),
 isTRUE(all.equal(table$Participation,100*result$Race_Prob,tolerance=1e-12)),abs(sum(table$Win)-100)<1e-10,
 abs(sum(table$Podium)-300)<1e-10,abs(sum(table[['Top-30']])-3000)<1e-10)
# Unknown participation must not scale already-computed rank probabilities.
stopifnot(table$Participation[2]==20,abs(table$Win[2]-100*result$prob_top_1[2])<1e-12)
fails <- function(expr) inherits(tryCatch(force(expr),error=function(e)e),'error')
stopifnot(fails(nn_export_existing_weekend_races(results,pools,schedule,planfile,output,1000,1729)))
wrong <- schedule;wrong$Startlist[1] <- sub('52103','52102',wrong$Startlist[1])
stopifnot(fails(nn_export_existing_weekend_races(results,pools,wrong,planfile,file.path(root,'wrong'),1000,1729)),!dir.exists(file.path(root,'wrong')))
bad <- results;bad$M$race_results[[1]]$prob_top_1[1] <- .11111
stopifnot(fails(nn_export_existing_weekend_races(bad,pools,schedule,planfile,file.path(root,'bad'),1000,1729)),!dir.exists(file.path(root,'bad')))
# Offsetting a known q or dropping an actor fails rather than silently shrinking.
bad <- results;bad$M$race_results[[1]]$Race_Prob[1] <- .3
stopifnot(fails(nn_export_existing_weekend_races(bad,pools,schedule,planfile,file.path(root,'q'),1000,1729)))
stopifnot(identical(seed,.Random.seed))
unlink(root,recursive=TRUE)
cat('Actual production simulator + optional export: 14 supplied-input parity/guard assertions PASS\n')
