# Optional, post-simulation transport. No fit, draw, reranking, attendance draw,
# q scaling of place probabilities, or mutation of returned model results.
nn_export_existing_weekend_races <- function(results_by_sex, startlists_by_sex,
                                             source_schedule, plan_file, output_root,
                                             n_simulations, random_seed) {
  seed_before <- if (exists('.Random.seed', envir=.GlobalEnv, inherits=FALSE)) get('.Random.seed', envir=.GlobalEnv) else NULL
  plan_bytes <- readBin(plan_file, 'raw', n=file.info(plan_file)$size)
  plan <- read.csv(text=rawToChar(plan_bytes), stringsAsFactors=FALSE, check.names=FALSE, colClasses='character')
  required <- c('sex','race_index','race_date','source_race_id','final_native_id',
                'distance','technique','ms','output_file')
  if (!all(required %in% names(plan)) || !nrow(plan)) stop('Invalid qualified race export plan')
  if (dir.exists(output_root)) stop('Race export directory already exists')
  if (anyDuplicated(paste(plan$sex,plan$race_index)) || anyDuplicated(plan$output_file)) stop('Duplicate race export plan')
  phase_ids <- as.character(plan$final_native_id)
  if (any(!grepl('^[0-9]+$',phase_ids)) || any(!plan$sex %in% c('M','L'))) stop('Invalid race export native identity')
  prepared <- list()
  iso_date <- function(x) as.character(as.Date(as.character(x),tryFormats=c('%m/%d/%Y','%Y-%m-%d')))
  for (p in seq_len(nrow(plan))) {
    item <- plan[p,,drop=FALSE]; sex <- item$sex
    events <- source_schedule[source_schedule$Sex==sex & !source_schedule$Distance %in% c('Rel','Ts'),,drop=FALSE]
    index <- as.integer(item$race_index)
    if (is.na(index) || index<1 || index>nrow(events) || item$race_index!=index) stop('Invalid race index')
    event <- events[index,,drop=FALSE]
    native <- sub('.*[?&]raceid=([0-9]+).*','\\1',event$Startlist)
    if (native!=as.character(item$source_race_id) || iso_date(event$Race_Date)!=item$race_date ||
        as.character(event$Distance)!=as.character(item$distance) || as.character(event$Technique)!=as.character(item$technique) ||
        as.character(event$MS)!=as.character(item$ms)) stop('Race export metadata does not match consumed model schedule')
    expected_file <- paste0(item$final_native_id,'-',if(sex=='M')'men' else 'ladies','-position-probabilities.csv')
    if (item$output_file!=expected_file) stop('Unsafe race export output name')
    result <- results_by_sex[[sex]]$race_results[[index]]
    pool <- startlists_by_sex[[sex]]; q_col <- paste0('Race',index,'_Prob')
    if (!q_col %in% names(pool) || anyNA(pool[[q_col]]) || any(!is.finite(pool[[q_col]])) || any(pool[[q_col]]<0 | pool[[q_col]]>1)) stop('Invalid existing participation estimates')
    expected_ids <- as.character(pool$ID[pool[[q_col]]>0])
    columns <- paste0('prob_top_',c(1,3,5,10,30))
    if (is.null(result) || !nrow(result) || !all(c('athlete_id','Skier','Nation','Race_Prob',columns) %in% names(result)) ||
        anyDuplicated(result$athlete_id) || anyDuplicated(expected_ids) ||
        !setequal(as.character(result$athlete_id),expected_ids)) stop('Race export differs from existing positive-q field')
    probs <- as.matrix(result[,columns,drop=FALSE])
    counts <- probs*n_simulations
    if (anyNA(probs) || any(!is.finite(probs)) || any(probs<0 | probs>1) ||
        any(abs(counts-round(counts))>1e-7) || any(abs(colSums(counts)-pmin(c(1,3,5,10,30),nrow(result))*n_simulations)>1e-7) ||
        any(probs[,1]>probs[,2] | probs[,2]>probs[,3] | probs[,3]>probs[,4] | probs[,4]>probs[,5])) stop('Race export probability/count conservation failed')
    original_q <- pool[[q_col]][match(as.character(result$athlete_id),as.character(pool$ID))]
    if (!isTRUE(all.equal(as.numeric(result$Race_Prob),as.numeric(original_q),tolerance=0))) stop('Race export participation was changed')
    frame <- data.frame(Skier=result$Skier,ID=as.character(result$athlete_id),Nation=result$Nation,
                        Sex=sex,Participation=100*result$Race_Prob,Win=100*result$prob_top_1,
                        Podium=100*result$prob_top_3,check.names=FALSE,stringsAsFactors=FALSE)
    frame[['Top-5']] <- 100*result$prob_top_5;frame[['Top-10']] <- 100*result$prob_top_10;frame[['Top-30']] <- 100*result$prob_top_30
    prepared[[p]] <- frame
  }
  if (!identical(readBin(plan_file,'raw',n=file.info(plan_file)$size),plan_bytes)) stop('Race export plan changed')
  dir.create(output_root,recursive=TRUE,showWarnings=FALSE)
  for (p in seq_along(prepared)) write.csv(prepared[[p]],file.path(output_root,plan$output_file[p]),row.names=FALSE,na='',fileEncoding='UTF-8')
  seed_after <- if (exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)) get('.Random.seed',envir=.GlobalEnv) else NULL
  if (!identical(seed_before,seed_after)) stop('Metadata-only export changed RNG state')
  invisible(plan)
}
