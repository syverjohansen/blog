# Fixed LINEAR ADDITIVE Gaussian identity baseline, not nonlinear smooths.
args<-commandArgs(trailingOnly=TRUE)
features<-read.csv(args[[1]],colClasses="character",check.names=FALSE,na.strings=character())
labels<-read.csv(args[[2]],colClasses="character",check.names=FALSE,na.strings=character())
out<-args[[3]];src<-args[[4]];config<-read.csv(args[[5]],colClasses="character",na.strings=character())
dir.create(out,recursive=TRUE,showWarnings=FALSE)
library(mgcv);library(dplyr)
source(file.path(src,"history_complement.R"));source(file.path(src,"legacy_last5.R"));source(file.path(src,"diagnostic_sampler.R"));source(file.path(src,"tour_rank_counts.R"))
log_info<-function(...) cat(...,"\n");log_error<-function(...) stop(...)
N_SIMULATIONS<-as.integer(config$simulations[[1]]);RANDOM_SEED<-as.integer(config$seed[[1]]);POSITION_THRESHOLDS<-c(1,3,5,10,30)
if(!is.finite(N_SIMULATIONS)||N_SIMULATIONS<1||N_SIMULATIONS>10000||!is.finite(RANDOM_SEED)) stop("invalid diagnostic seed/count")
set.seed(RANDOM_SEED)
main_names<-c("Overall_Elo_AsOf_Pct","Distance_C_Elo_AsOf_Pct","Distance_F_Elo_AsOf_Pct","Sprint_C_Elo_AsOf_Pct","Sprint_F_Elo_AsOf_Pct","FC_Last_5_PreOpen")
main_formula<-Final_Overall_FIS50 ~ Overall_Elo_AsOf_Pct + Distance_C_Elo_AsOf_Pct + Distance_F_Elo_AsOf_Pct + Sprint_C_Elo_AsOf_Pct + Sprint_F_Elo_AsOf_Pct + FC_Last_5_PreOpen
fc_formula<-FC_WC_Points ~ Distance_F_Elo_AsOf_Pct + Distance_F_Last_5_PreOpen
numbers<-function(s){if(is.na(s)||!nzchar(s))return(numeric());v<-as.numeric(strsplit(s,"|",fixed=TRUE)[[1]]);if(any(!is.finite(v)))stop("nonfinite history feature");v}
metric<-function(actual,pred){if(length(actual)>3||length(pred)!=1||!is.finite(pred))stop("invalid FC metric input");values<-c(rev(actual),rep(pred,5-length(actual)));weighted.mean(values,c(5,4,3,2,1))}
if(abs(calc_weighted_last_5(c(10,20,30,40,50))-70/3)>1e-12)stop("legacy oldest-first helper order changed")
features$edition<-as.integer(features$edition)
for(n in setdiff(main_names,"FC_Last_5_PreOpen")){features[[n]]<-as.numeric(features[[n]]);if(any(!is.finite(features[[n]])))stop("missing required Elo feature")}
features$Distance_F_Last_5_PreOpen<-vapply(features$Distance_F_Last5_Points,function(s)calc_weighted_last_5(numbers(s)),numeric(1))
if(any(!is.finite(features$Distance_F_Last_5_PreOpen)))stop("required last5 support missing")
labels$edition<-as.integer(labels$edition)
frame<-merge(features,labels,by=c("sex","edition","ID"),all.x=TRUE,sort=FALSE)
for(n in c("Final_Overall_FIS50","FC_WC_Points"))frame[[n]]<-as.numeric(frame[[n]])
frame$FC_pred_PreOpen<-NA_real_;frame$FC_Last_5_PreOpen<-NA_real_;frame$FC_actual_n<-NA_integer_
frame<-frame[order(frame$sex,frame$edition,frame$ID),]
years<-sort(unique(frame$edition));warmup<-as.integer(config$warmup[[1]]);query<-as.integer(config$query_edition[[1]]);evalyears<-as.integer(strsplit(config$evaluation_editions[[1]],"|",fixed=TRUE)[[1]])
if(min(years)!=warmup || max(years)!=query || any(evalyears>=query))stop("fixed fold/context contract mismatch")
fits<-list();fitmeta<-list();coefficients<-list();fitmembers<-list();fit_count<-0L
fit_checked<-function(formula,data,sex,version,kind){
 required<-all.vars(formula)
 if(!all(required %in% names(data))||nrow(data)<max(10,length(required)+1)||any(!is.finite(as.matrix(data[,required,drop=FALSE]))))stop(paste("unavailable required fit support",sex,version,kind))
 matrix<-model.matrix(formula,data)
 if(qr(matrix)$rank!=ncol(matrix))stop(paste("rank-deficient mandatory feature design",sex,version,kind))
 model<-mgcv::gam(formula,data=data,method="REML",family=gaussian(link="identity"))
 if(any(!is.finite(coef(model)))||model$rank!=ncol(matrix)||!is.finite(model$sig2)||model$sig2<=0)stop("invalid required fit; no dropping or constant fallback")
 fit_count<<-fit_count+1L
 key<-paste(sex,version,kind,sep="-")
 fitmeta[[key]]<<-data.frame(sex=sex,version=version,kind=kind,rows=nobs(model),columns=ncol(matrix),rank=model$rank,residual_sd=sqrt(model$sig2),formula=paste(deparse(formula),collapse=" "),training_max_edition=max(data$edition),stringsAsFactors=FALSE)
 coefficients[[key]]<<-data.frame(sex=sex,version=version,kind=kind,term=names(coef(model)),estimate=unname(coef(model)))
 fitmembers[[key]]<<-data.frame(sex=sex,version=version,kind=kind,training_edition=data$edition,ID=data$ID)
 model
}
# Each historical main-row gets a genuinely earlier-edition FC fit, not an
# in-sample full-data FC prediction. Cache each version once in this process.
for(sex in c("M","L"))for(y in years[years>warmup]){
 idx<-which(frame$sex==sex & frame$edition==y);cutoff<-unique(frame$cutoff[idx])
 if(length(cutoff)!=1)stop("fold opener mismatch")
 train<-frame[frame$sex==sex & frame$edition<y & is.finite(frame$FC_WC_Points),]
 if(any(as.Date(train$FC_date)>=as.Date(cutoff)))stop("FC label not prior to fold opening")
 model<-fit_checked(fc_formula,train,sex,y,"FC_AUX")
 pred<-as.numeric(predict(model,newdata=frame[idx,],type="response"))
 if(length(pred)!=length(idx)||any(!is.finite(pred)))stop("FC prediction unavailable")
 frame$FC_pred_PreOpen[idx]<-pred
 frame$FC_actual_n[idx]<-vapply(frame$FC_Prior_Points[idx],function(s)length(numbers(s)),integer(1))
 frame$FC_Last_5_PreOpen[idx]<-vapply(seq_along(idx),function(j)metric(numbers(frame$FC_Prior_Points[idx[j]]),pred[j]),numeric(1))
 fits[[paste(sex,y,"FC",sep="-")]]<-model
}
# All main versions2022..query are genuine chronological OOF base predictions.
# Target editions use only earlier versions to estimate their history coefficient.
predictions<-list();diagnostics<-list();diagnostic_summary<-list();base_predictions<-list();blend_metadata<-list();calibration_rows<-list()
frame$History_N<-integer(nrow(frame));frame$History_H<-NA_real_;frame$History_EffectiveN<-0;frame$History_LatestAgeDays<-NA_real_;frame$History_WeightedAgeDays<-NA_real_;frame$History_WeightSum<-0;frame$History_Weights<-""
for(i in seq_len(nrow(frame))){
 h<-history_summary(frame$Overall_Prior_Points[i],frame$Overall_Prior_Dates[i],frame$cutoff[i]);frame$History_N[i]<-h$n;frame$History_H[i]<-h$H;frame$History_EffectiveN[i]<-h$effective_n;frame$History_LatestAgeDays[i]<-h$latest_age;frame$History_WeightedAgeDays[i]<-h$weighted_age;frame$History_WeightSum[i]<-h$sum_weight;frame$History_Weights[i]<-h$weights
}
for(y in years[years>=warmup+2])for(sex in c("M","L")){
 train<-frame[frame$sex==sex&frame$edition>warmup&frame$edition<y&is.finite(frame$Final_Overall_FIS50),]
 current<-frame[frame$sex==sex&frame$edition==y,]
 if(!nrow(current))stop("no supported OOF/query field")
 if(any(as.Date(train$overall_date)>=as.Date(unique(current$cutoff))))stop("base training response not before opening")
 model<-fit_checked(main_formula,train,sex,y,"MAIN_DIRECT_FIS50")
 if(!"FC_Last_5_PreOpen" %in% attr(terms(model),"term.labels"))stop("mandatory FC silently dropped")
 mu<-as.numeric(predict(model,newdata=current,type="response"));term<-predict(model,newdata=current,type="terms")
 if(length(mu)!=nrow(current)||any(!is.finite(mu))||any(abs(rowSums(term)+attr(term,"constant")-mu)>1e-7))stop("invalid base mean/terms")
 prior<-if(length(base_predictions))do.call(rbind,base_predictions) else NULL
 if(is.null(prior))prior<-data.frame(sex=character(),edition=integer(),ID=character(),actual_final_FIS50=numeric(),History_N=integer(),History_H=numeric(),base_mu_raw=numeric(),direct_expected_FIS50=numeric())
 prior<-prior[prior$sex==sex&prior$edition<y,,drop=FALSE]
 blend<-calibrate_history(prior,sex,y)
 meta<-data.frame(sex=sex,version=y,status=blend$status,beta_raw=blend$beta_raw,beta_bounded=blend$beta_bounded,beta_effective=blend$beta_effective,rows=blend$n,editions=blend$editions,numerator=blend$numerator,denominator=blend$denominator,training_max_edition=if(nrow(prior))max(prior$edition) else NA_integer_,stringsAsFactors=FALSE)
 key<-paste(sex,y,sep="-");blend_metadata[[key]]<-meta
 if(nrow(blend$rows)){
  cal<-blend$rows[,c("sex","edition","ID","actual_final_FIS50","History_N","History_H","base_mu_raw","equal_edition_weight","d","e")];cal$calibration_version<-y;calibration_rows[[key]]<-cal
 }
 has<-current$History_N>0;history_delta<-ifelse(has,current$History_H-mu,0);correction<-blend$beta_effective*history_delta
 combined<-mu+correction;bounded<-pmax(0,pmin(300,combined))
 if(any(combined[!has]!=mu[!has]))stop("newcomer history penalty")
 result<-current[,c("sex","edition","ID","name","cutoff","selected_Date","selected_Season","selected_Race",main_names,"Distance_F_Last_5_PreOpen","FC_pred_PreOpen","FC_actual_n","Prior_Overall_Record_Count","History_N","History_H","History_EffectiveN","History_LatestAgeDays","History_WeightedAgeDays","History_WeightSum","History_Weights","Overall_Prior_Points","Overall_Prior_Dates")]
 result$base_mu_raw<-mu;result$base_direct_expected_FIS50<-pmax(0,pmin(300,mu));result$history_delta<-history_delta;result$history_beta_raw<-blend$beta_raw;result$history_beta_bounded<-blend$beta_bounded;result$history_beta_effective<-blend$beta_effective;result$history_calibration_status<-blend$status;result$history_correction<-correction;result$combined_prebound<-combined;result$mu_raw<-combined;result$direct_expected_FIS50<-bounded;result$mean_clamped<-bounded!=combined;result$base_residual_sd<-sqrt(model$sig2)
 uncertainty<-lapply(has,function(h)conditional_residual(prior,h,sqrt(model$sig2)))
 result$residual_sd<-vapply(uncertainty,function(q)q$sd,numeric(1));result$uncertainty_status<-vapply(uncertainty,function(q)q$status,character(1));result$uncertainty_rows<-vapply(uncertainty,function(q)as.integer(q$n),integer(1));result$uncertainty_editions<-vapply(uncertainty,function(q)as.integer(q$editions),integer(1));result$uncertainty_prior_bias<-vapply(uncertainty,function(q)q$bias,numeric(1));result$actual_final_FIS50<-current$Final_Overall_FIS50
 for(n in colnames(term))result[[paste0("contribution_",n)]]<-term[,n]
 result$intercept<-as.numeric(attr(term,"constant"));base_predictions[[key]]<-result
 if(!y %in% c(evalyears,query))next
 predictions[[key]]<-result
 stream_seed<-RANDOM_SEED+2L*match(y,years)+if(sex=="L")1L else 0L
 set.seed(stream_seed);options(nordic.tour.rank_sink=tour_rank_sink(file.path(out,paste0("diagnostic-ranks-",y))))
 distributions<-lapply(seq_len(nrow(result)),function(i)list(athlete_id=result$ID[i],mean=bounded[i],sd=result$residual_sd[i],n_tds_races=result$History_N[i],source="HISTORY_COMPLEMENT_DIRECT_MEAN_RESIDUAL_DIAGNOSTIC_NOT_OBJECTIVE"))
 sim<-simulate_tds_standings(distributions,n_simulations=N_SIMULATIONS,selection_sex=sex);sim$sex<-sex;sim$edition<-y;sim$stream_seed<-stream_seed;diagnostics[[key]]<-sim
 diagnostic_summary[[key]]<-data.frame(sex=sex,edition=y,stream_seed=stream_seed,simulations=N_SIMULATIONS,sd_law="earlier same-path conditional residual SD if supported; otherwise base SD with extra uncertainty unquantified",use="uncalibrated diagnostic only, never optimizer")
}
if(fit_count>as.integer(config$fit_ceiling[[1]]))stop("fixed fit ceiling exceeded")
write.csv(do.call(rbind,predictions),file.path(out,"DIRECT-PREDICTIONS.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,base_predictions),file.path(out,"BASE-OOF.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,blend_metadata),file.path(out,"HISTORY-CALIBRATION.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,calibration_rows),file.path(out,"HISTORY-CALIBRATION-ROWS.csv"),row.names=FALSE,na="")
write.csv(frame,file.path(out,"FC-FOLD-FEATURES.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,fitmeta),file.path(out,"FIT-METADATA.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,coefficients),file.path(out,"COEFFICIENTS.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,fitmembers),file.path(out,"FIT-MEMBERS.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,diagnostics),file.path(out,"RANK-DIAGNOSTICS-NOT-OBJECTIVE.csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,diagnostic_summary),file.path(out,"DIAGNOSTIC-STREAMS.csv"),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(out,"R-SESSION.txt"));writeLines(as.character(fit_count),file.path(out,"FIT-COUNT.txt"))
