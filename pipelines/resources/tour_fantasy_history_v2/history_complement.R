# One fixed earlier-fold history complement. No counts-based dominance.
history_summary<-function(points,dates,cutoff,lambda=.002){
 p<-numbers(points);d<-if(is.na(dates)||!nzchar(dates))as.Date(character()) else as.Date(strsplit(dates,"|",fixed=TRUE)[[1]])
 if(length(p)!=length(d)||any(!is.finite(p))||any(p<0|p>300)||any(is.na(d))||any(d>=as.Date(cutoff)))stop("personal overall history/cutoff mismatch")
 if(!length(p))return(list(n=0L,H=NA_real_,effective_n=0,latest_age=NA_real_,weighted_age=NA_real_,sum_weight=0,weights="",dates="",points=""))
 age<-as.numeric(as.Date(cutoff)-d);w<-exp(-lambda*age)
 if(!is.finite(sum(w))||sum(w)<=0)stop("unavailable finite personal weight support")
 list(n=length(p),H=weighted.mean(p,w),effective_n=sum(w)^2/sum(w^2),latest_age=min(age),weighted_age=weighted.mean(age,w),sum_weight=sum(w),weights=paste(format(w,digits=17),collapse="|"),dates=paste(d,collapse="|"),points=paste(p,collapse="|"))
}
calibrate_history<-function(prior,sex,version){
 valid<-prior[is.finite(prior$actual_final_FIS50)&prior$History_N>0&is.finite(prior$History_H),,drop=FALSE]
 status<-"UNAVAILABLE_CALIBRATION_SUPPORT";raw<-NA_real_;bounded<-NA_real_;num<-0;den<-0
 if(nrow(valid)&&length(unique(valid$edition))>=2){
  counts<-table(valid$edition);valid$equal_edition_weight<-1/as.numeric(counts[as.character(valid$edition)])
  valid$d<-valid$History_H-valid$base_mu_raw;valid$e<-valid$actual_final_FIS50-valid$base_mu_raw
  num<-sum(valid$equal_edition_weight*valid$d*valid$e);den<-sum(valid$equal_edition_weight*valid$d^2)
  if(is.finite(num)&&is.finite(den)&&den>0){raw<-num/den;bounded<-max(0,min(1,raw));status<-if(bounded==1)"UNQUALIFIED_ENDPOINT1_BASE_RETAINED" else if(bounded==0)"QUALIFIED_ZERO_SUPPORTED_CORRECTION" else "QUALIFIED_INTERIOR"}
 }
 effective<-if(status %in% c("QUALIFIED_INTERIOR","QUALIFIED_ZERO_SUPPORTED_CORRECTION"))bounded else 0
 if(nrow(valid)){
  if(!"equal_edition_weight" %in% names(valid)){valid$equal_edition_weight<-NA_real_;valid$d<-valid$History_H-valid$base_mu_raw;valid$e<-valid$actual_final_FIS50-valid$base_mu_raw}
 }
 list(sex=sex,version=version,status=status,beta_raw=raw,beta_bounded=bounded,beta_effective=effective,n=nrow(valid),editions=length(unique(valid$edition)),numerator=num,denominator=den,rows=valid)
}
conditional_residual<-function(prior,has_history,base_sd){
 group<-prior[(prior$History_N>0)==has_history&is.finite(prior$actual_final_FIS50),,drop=FALSE]
 if(nrow(group)>=3&&length(unique(group$edition))>=2){
  e<-group$actual_final_FIS50-group$direct_expected_FIS50;v<-var(e)
  if(is.finite(v)&&v>0)return(list(sd=sqrt(v),status="EARLIER_OOF_CONDITIONAL_RESIDUAL_DIAGNOSTIC_UNCALIBRATED",n=length(e),editions=length(unique(group$edition)),bias=mean(e)))
 }
 list(sd=base_sd,status="EXTRA_CONDITIONAL_UNCERTAINTY_UNQUANTIFIED_BASE_DIAGNOSTIC_SD",n=nrow(group),editions=length(unique(group$edition)),bias=NA_real_)
}
