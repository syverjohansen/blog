# Optional source-only transport of existing production location/q. No new draw,
# fit, rank or game-point conversion. Phase plan admission happens before R.
nn_export_existing_builder_means <- function(results_by_sex, startlists_by_sex, source_schedule, plan_file, output_file) {
  before <- if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) get('.Random.seed',.GlobalEnv) else NULL
  raw <- readBin(plan_file,'raw',n=file.info(plan_file)$size)
  plan <- read.csv(text=rawToChar(raw),colClasses='character',check.names=FALSE,stringsAsFactors=FALSE)
  required <- c('sex','race_index','source_race_id','final_native_id','race_date','distance','technique','ms')
  if(!nrow(plan)||!all(required %in% names(plan))||anyDuplicated(paste(plan$sex,plan$race_index)))stop('Invalid admitted builder event plan')
  if(file.exists(output_file))stop('First builder projection output already exists')
  frames <- list()
  for(k in seq_len(nrow(plan))) {
    p <- plan[k,,drop=FALSE];sex <- p$sex;i <- suppressWarnings(as.integer(p$race_index))
    if(!sex %in% c('M','L')||is.na(i)||i<1||as.character(i)!=p$race_index)stop('Invalid builder physical event/index')
    events <- source_schedule[source_schedule$Sex==sex & !source_schedule$Distance %in% c('Rel','Ts'),,drop=FALSE]
    if(i>nrow(events))stop('Builder event absent')
    event <- events[i,,drop=FALSE]
    native <- sub('.*[?&]raceid=([0-9]+).*','\\1',event$Startlist)
    date <- as.character(as.Date(as.character(event$Race_Date),tryFormats=c('%m/%d/%Y','%Y-%m-%d')))
    if(native!=p$source_race_id||date!=p$race_date||event$Distance!=p$distance||event$Technique!=p$technique||as.character(event$MS)!=p$ms)stop('Builder plan differs from consumed schedule')
    result <- results_by_sex[[sex]]$race_results[[i]];pool <- startlists_by_sex[[sex]];qcol <- paste0('Race',i,'_Prob')
    if(is.null(result)||!all(c('athlete_id','mean_points','Race_Prob') %in% names(result))||!qcol %in% names(pool)||anyDuplicated(pool$ID)||anyDuplicated(result$athlete_id))stop('Missing/duplicate normal producer fields')
    q <- pool[[qcol]]
    if(anyNA(q)||any(!is.finite(q))||any(q<0|q>1)||!setequal(as.character(result$athlete_id),as.character(pool$ID[q>0])))stop('Existing q/positive field mismatch')
    m <- match(as.character(pool$ID),as.character(result$athlete_id));location <- result$mean_points[m]
    if(any(!is.finite(location[q>0]))||any(location[q>0]<0)||!isTRUE(all.equal(as.numeric(result$Race_Prob),as.numeric(q[match(as.character(result$athlete_id),as.character(pool$ID))]),tolerance=0)))stop('Existing normal location/q mismatch')
    frames[[k]] <- data.frame(sex=sex,race_index=i,source_race_id=p$source_race_id,final_native_id=p$final_native_id,canonical_athlete_id=as.character(pool$ID),
      p_start=q,mean_points=location,units='legacy_surrogate',mean_basis='CONDITIONAL_ON_START',mean_definition='production_distribution_location_before_draw_clamp',stringsAsFactors=FALSE)
  }
  if(!identical(readBin(plan_file,'raw',n=file.info(plan_file)$size),raw))stop('Builder event plan changed')
  after <- if(exists('.Random.seed',.GlobalEnv,inherits=FALSE)) get('.Random.seed',.GlobalEnv) else NULL
  if(!identical(before,after))stop('Builder transport changed RNG')
  write.csv(do.call(rbind,frames),output_file,row.names=FALSE,na='',fileEncoding='UTF-8')
  invisible(NULL)
}
