"""No-fit keyed classified Place -> actual-source Points equality check."""
import argparse,csv,hashlib,json,math,subprocess,tempfile
from pathlib import Path
from pipelines.alpine_hosted_inputs import InputError,require,source,snapshot,canonical,digest

R_PROOF=r'''
args<-commandArgs(TRUE)
suppressPackageStartupMessages(library(jsonlite))
for(n in c('gam','bam','lm','glm','predict','rnorm','runif','sample','sample.int'))
 assign(n,function(...)stop('FIT_PREDICT_DRAW_SENTINEL'),envir=.GlobalEnv)
extract<-function(path) {
 ast<-parse(path,keep.source=FALSE);env<-new.env(parent=baseenv())
 for(name in c('wc_points','get_points')) {
  selected<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name(name)),as.list(ast))
  stopifnot(length(selected)==1L);eval(selected[[1]],env)
 }
 env
}
a<-extract(args[1]);b<-extract(args[2]);r<-fromJSON(args[3])
stopifnot(identical(a$wc_points,b$wc_points),length(a$wc_points)==30L)
expected<-c(100,80,60,50,45,40,36,32,29,26,24,22,20,18,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1)
stopifnot(identical(a$wc_points,expected))
cases<-c(NA_integer_,-1L,0L,1:100,3L,3L,30L,31L)
stopifnot(identical(vapply(cases,a$get_points,numeric(1)),vapply(cases,b$get_points,numeric(1))))
x<-vapply(as.integer(r$original),b$get_points,numeric(1));y<-vapply(as.integer(r$candidate),a$get_points,numeric(1))
stopifnot(identical(x,y))
write_json(list(points=as.list(y),equal=TRUE,source_boundary_cases=length(cases)),args[4],auto_unbox=TRUE)
'''

def labels(path,expected,sex,season):
 h=hashlib.sha256();out={}
 with source(path) as stream:
  def lines():
   first=True
   for raw in stream:
    h.update(raw);text=raw.decode('utf-8-sig' if first else 'utf-8');first=False;yield text
  reader=csv.DictReader(lines());header=reader.fieldnames
  require(header and len(header)==len(set(header)) and {'Season','Race','Sex','ID','Place','Event'}<=set(header),'label schema missing/duplicate')
  require('Points' not in header,'unexpected persisted Points bypasses source derivation')
  for r in reader:
   require(None not in r,'malformed CSV row')
   try:s=int(r['Season'])
   except (ValueError,TypeError) as exc:raise InputError('invalid label season') from exc
   if s!=season or r['Event']=='Offseason':continue
   require(r['Sex']==sex and bool(r['ID']),'label sex/identity mismatch')
   try:place=float(r['Place']);race=int(r['Race'])
   except (ValueError,TypeError) as exc:raise InputError('nonclassified label') from exc
   require(math.isfinite(place) and place>=1 and place.is_integer() and race>0,'terminal/noninteger label')
   key=(sex,s,race,r['ID']);require(key not in out,'duplicate event/athlete label');out[key]=int(place)
 require(h.hexdigest()==digest(expected),'consumed label CSV digest mismatch')
 return out

def check(originals,candidates,expected_hashes,current,current_sha,baseline,baseline_sha,season,expected_rows):
 require(type(season) is int and type(expected_rows) is int and expected_rows>0,'invalid label scope/count')
 old={};new={}
 for sex in ('M','L'):
  old.update(labels(originals[sex],expected_hashes['original_'+sex],sex,season))
  new.update(labels(candidates[sex],expected_hashes['candidate_'+sex],sex,season))
 require(len(old)==len(new)==expected_rows and old==new,'classified key/Place projection changed')
 keys=sorted(old)
 # Snapshot approved source bytes once; R consumes those exact private snapshots.
 from pipelines.alpine_hosted_inputs import source as open_source,JSON_LIMIT,sha
 def code(path,pin):
  with open_source(path) as h:raw=h.read(JSON_LIMIT+1)
  require(len(raw)<=JSON_LIMIT and sha(raw)==digest(pin),'source consumed-byte binding mismatch');return raw
 with tempfile.TemporaryDirectory(prefix='alpine-points-only-') as text:
  root=Path(text);a=root/'current.R';b=root/'baseline.R';a.write_bytes(code(current,current_sha));b.write_bytes(code(baseline,baseline_sha))
  data=root/'places.json';data.write_bytes(canonical({'original':[old[k] for k in keys],'candidate':[new[k] for k in keys]}))
  script=root/'proof.R';script.write_text(R_PROOF);result=root/'result.json'
  proc=subprocess.run(['Rscript','--vanilla',str(script),str(a),str(b),str(data),str(result)],stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,timeout=30)
  require(proc.returncode==0,'isolated actual-source Points proof failed: '+proc.stdout[-300:])
  value,_=snapshot(result);require(value['equal'] is True and len(value['points'])==expected_rows,'Points proof output mismatch')
  vector_sha=sha(canonical(value['points']))
 return {'status':'PASS_NO_FIT_CLASSIFIED_LABEL_PROOF','season':season,'classified_rows':len(keys),
         'sex_counts':{sex:sum(k[0]==sex for k in keys) for sex in ('M','L')},'keyed_Place_projection_equal':True,
         'keyed_label_sha256':sha(canonical([[*k,old[k]] for k in keys])),
         'derived_Points_equal':True,'derived_Points_vector_sha256':vector_sha,'persisted_Points':False,
         'current_source_sha256':current_sha,'baseline_source_sha256':baseline_sha,'input_sha256':expected_hashes,
         'actual_classified_above30':sum(x>30 for x in old.values()),'source_boundary_cases':value['source_boundary_cases'],
         'full_script_execution':False,'fits_predictions_draws':0}

def main():
 p=argparse.ArgumentParser(description=__doc__)
 p.add_argument('--spec',required=True);p.add_argument('--spec-sha256',required=True);p.add_argument('--output',required=True);args=p.parse_args()
 s,_=snapshot(args.spec,args.spec_sha256)
 require(set(s)=={'originals','candidates','expected_hashes','current','current_sha','baseline','baseline_sha','season','expected_rows'},'invalid Points spec')
 r=check(**s);out=Path(args.output);require(not out.exists(),'Points receipt already exists');out.write_bytes(canonical(r));print(json.dumps(r))
if __name__=='__main__':main()
