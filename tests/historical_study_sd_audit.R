# Tiny ACTUAL source component audit; zero fitting, zero random draws.
suppressPackageStartupMessages(library(dplyr))
source_path<-commandArgs(trailingOnly=TRUE)[1]
e<-new.env(parent=globalenv())
for(x in parse(source_path,keep.source=FALSE)){
 if(!is.call(x)||!identical(x[[1]],as.name('<-'))||!is.symbol(x[[2]]))next
 n<-as.character(x[[2]])
 if(n%in%c('get_points','build_athlete_distribution')){stopifnot(is.call(x[[3]]),identical(x[[3]][[1]],as.name('function')));eval(x,e)}
 if(n=='wc_points'){stopifnot(is.call(x[[3]]),identical(x[[3]][[1]],as.name('c')));eval(x,e)}
}
e$NN_EVIDENCE_ENABLED<-FALSE;e$log_warn<-function(...)invisible(NULL)
h<-data.frame(ID=rep('synthetic-a',2),Date=as.Date(rep('2020-01-01',2)),City='fixture',Distance='10',Technique='F',MS=0,Place=c(1,1))
set.seed(1);before<-.Random.seed
component<-function(history,H=2,gam_sd=10)e$build_athlete_distribution('synthetic-a','Distance_F_Ind',history,50,gam_sd,n_history=H,n_gam_samples=0,gam_fill_weight_factor=1,decay_lambda=0,reference_date=as.Date('2020-01-02'))
a<-component(h);stopifnot(a$sd==5) # Empirical constant-history SD0 is intrinsically FLOORED to5.
h$Place<-c(1,1000);b<-component(h);stopifnot(abs(b$sd-50)<1e-12) # Population weighted variance bound for valid bounded-points path.
c<-component(h[0,],H=0,gam_sd=90);stopifnot(c$sd==90) # Invalid-history fallback proves no UNIVERSAL upper50 guarantee.
stopifnot(identical(before,.Random.seed))
cat('PASS actual source: intrinsic floor5, bounded valid-path SD50, fallback SD90; no fits or draws\n')
