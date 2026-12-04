# Declaration-only bridge to the unchanged production quota algorithm.
suppressPackageStartupMessages(library(jsonlite))
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=3L)stop('request, immutable production source snapshot and output required')
request<-fromJSON(args[1],simplifyVector=FALSE)
if(!identical(request$operation,'existing_contract_quota/v1'))stop('unsupported operation')
found<-list();points<-NULL
for(expression in parse(args[2],keep.source=FALSE)) {
  if(is.call(expression)&&identical(expression[[1]],as.name('<-'))&&identical(expression[[2]],as.name('wc_points'))) {
    rhs<-expression[[3]]
    if(!is.call(rhs)||!identical(rhs[[1]],as.name('c'))||!all(vapply(as.list(rhs)[-1],is.numeric,logical(1))))stop('literal points vector required')
    points<-eval(rhs,baseenv())
  }
  if(is.call(expression)&&identical(expression[[1]],as.name('<-'))&&
     identical(expression[[2]],as.name('normalize_contract_quota_vector'))) {
    if(!is.call(expression[[3]])||!identical(expression[[3]][[1]],as.name('function')))stop('function declaration required')
    found[[length(found)+1L]]<-expression
  }
}
if(length(found)!=1L)stop('exactly one production quota declaration required')
e<-new.env(parent=baseenv());eval(found[[1]],e)
rnorm<-runif<-function(...)stop('RNG forbidden')
groups<-request$groups
if(!is.list(groups)||length(groups)>32L)stop('bounded quota groups required')
answers<-lapply(groups,function(group){
 q<-as.numeric(unlist(group$q));personal<-as.numeric(unlist(group$personal_quota))
 if(length(q)>128L||length(q)!=length(personal)||anyNA(q)||any(q<0|q>1))stop('invalid q group')
 unname(e$normalize_contract_quota_vector(q,group$shared_event_quota,personal,group$max_nation_starters))
})
if(length(points)!=50L)stop('50-place production point vector required')
write_json(list(operation=request$operation,groups=lapply(answers,as.list),points=as.list(points),top_level_executed=FALSE,draws=0,fits=0),args[3],auto_unbox=TRUE,digits=17,na='null')
