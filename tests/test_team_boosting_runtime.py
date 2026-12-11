import csv
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest
from datetime import date

from pipelines.cross_country_team_publication import TeamEvent, TeamPublicationError, validate_team_model_families

ROOT=Path(__file__).resolve().parents[1]
HELPER=ROOT/'pipelines/cross_country_team_boosting.R'
SCRIPT=ROOT/'content/post/cross-country/drafts/race-picks-team-sprint.R'


class TeamBoostingTests(unittest.TestCase):
    def receipt(self, root):
        rows=[]
        for gender,size,method in [('men',600,'xgbTree'),('ladies',300,'glm')]:
            for leg in [1,2]:
                for target in ['win','podium','top5','top10']:
                    rows.append(dict(logical_date='2026-12-11',gender=gender,leg=str(leg),target=target,
                        training_rows=str(size),requested_method=method,actual_method=method,
                        xgb_booster=str(method=='xgbTree').upper(),fallback='FALSE',status='complete',
                        caret_version='7.1.0',xgboost_version='3.2.1.1',error=''))
        p=root/'models.csv';runtime=root/'runtime.json'
        runtime.write_text(json.dumps(dict(status='PASS',fixture_only=True,method='xgbTree',probabilities_finite=True,caret_version='7.1.0',xgboost_version='3.2.1.1')))
        return p,runtime,rows
    def write(self,path,rows):
        with path.open('w',newline='') as f:
            w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
    def validate(self,p,r):return validate_team_model_families(p,r,(TeamEvent('team_sprint','men'),TeamEvent('team_sprint','ladies')),date(2026,12,11))
    def test_complete_requested_families_and_intentional_small_data_glm(self):
        with tempfile.TemporaryDirectory() as d:
            p,r,rows=self.receipt(Path(d));self.write(p,rows);a=self.validate(p,r)
            self.assertEqual(a['fits'],16);self.assertEqual(a['requested_and_actual_family_counts'],{'xgbTree':8,'glm':8})
    def test_fallback_wrong_family_failed_fit_missing_duplicate_or_wrong_date_hold(self):
        mutations=[('actual_method','glm'),('xgb_booster','FALSE'),('fallback','TRUE'),('status','failed'),('logical_date','2026-12-10'),('training_rows','499'),('xgboost_version','1.7.11')]
        with tempfile.TemporaryDirectory() as d:
            for field,value in mutations:
                p,r,rows=self.receipt(Path(d));rows[0][field]=value;self.write(p,rows)
                with self.assertRaises(TeamPublicationError):self.validate(p,r)
            for change in ['missing','duplicate']:
                p,r,rows=self.receipt(Path(d));rows=rows[:-1] if change=='missing' else rows+[rows[0]];self.write(p,rows)
                with self.assertRaises(TeamPublicationError):self.validate(p,r)
    def test_smoke_failure_holds_publication(self):
        with tempfile.TemporaryDirectory() as d:
            p,r,rows=self.receipt(Path(d));self.write(p,rows);r.write_text('{"status":"FAIL"}')
            with self.assertRaises(TeamPublicationError):self.validate(p,r)
    def test_workflow_dependency_readiness_precedes_any_acquisition_and_receipt_gate(self):
        text=(ROOT/'.github/workflows/cross-country-team-predictions.yml').read_text()
        self.assertIn('any::xgboost',text);self.assertIn('any::jsonlite',text)
        self.assertIn('NORDIC_TEAM_REQUIRE_XGBOOST: "true"',text)
        self.assertLess(text.index('cross_country_team_boosting_smoke.R'),text.index('startlist_scrape_races_relay.py'))
        self.assertLess(text.index('--model-receipt'),text.index('git push origin HEAD:main'))
        self.assertIn('--boosting-runtime-receipt',text)
        source=SCRIPT.read_text();self.assertIn('nrow(leg_data[[leg]]) < 500',source)
        self.assertIn('if (team_requires_xgboost()) stop(paste("Required XGBoost training failed:',source)
    @unittest.skipUnless(shutil.which('Rscript'),'R not available')
    def test_supplied_runtime_guards_and_real_training_function_no_silent_fallback(self):
        program=r'''
source(HELPER)
stopifnot(inherits(try(assert_team_boosting_runtime(function(...) FALSE),silent=TRUE),'try-error'))
stopifnot(inherits(try(assert_team_boosting_runtime(function(...) TRUE,function(x) package_version('1.0')),silent=TRUE),'try-error'))
assert_team_boosting_runtime(function(...) TRUE,function(x) package_version(if(x=='caret') '7.1-0' else '3.0.0'))
# Load only the actual training function declaration, not its top-level data runner.
expr<-parse(SCRIPT)
for(e in expr) if(is.call(e)&&identical(e[[1]],as.name('<-'))&&as.character(e[[2]]) %in% c('train_leg_models','get_leg_predictions')) eval(e)
team_training_control<-function() list()
get_leg_predictors<-function(...) 'x'
log_info<-function(...) NULL;log_warn<-function(...) NULL;safe_importance<-function(...) NULL
train_team_xgboost<-function(...) stop('fictional XGBoost fit error')
calls<-0L
train<-function(...) {calls<<-calls+1L;structure(list(method='glm',finalModel=structure(list(),class='glm')),class='train')}
assert_team_boosting_runtime<-function(...) invisible(TRUE)
data<-data.frame(x=seq_len(600))
Sys.setenv(NORDIC_TEAM_REQUIRE_XGBOOST='true')
init_team_model_receipt(file.path(OUT,'strict.csv'),'2026-12-11')
stopifnot(inherits(try(train_leg_models(list(data,data),gender='men'),silent=TRUE),'try-error'),calls==0L)
r<-read.csv(file.path(OUT,'strict.csv'));stopifnot(nrow(r)==1,r$status=='failed',r$actual_method=='none')
Sys.setenv(NORDIC_TEAM_REQUIRE_XGBOOST='false')
init_team_model_receipt(file.path(OUT,'legacy.csv'),'2026-12-11')
invisible(train_leg_models(list(data,data),gender='men'));stopifnot(calls==8L)
r<-read.csv(file.path(OUT,'legacy.csv'));stopifnot(all(r$fallback),all(r$actual_method=='glm'))
Sys.setenv(NORDIC_TEAM_REQUIRE_XGBOOST='true');calls<-0L
init_team_model_receipt(file.path(OUT,'small.csv'),'2026-12-11')
invisible(train_leg_models(list(data[1:20,,drop=FALSE],data[1:20,,drop=FALSE]),gender='ladies'))
r<-read.csv(file.path(OUT,'small.csv'));stopifnot(calls==8L,all(r$requested_method=='glm'),all(!r$fallback))
# Grid exact values remain the original four candidates.
g<-team_boosting_grid();stopifnot(nrow(g)==4,identical(g$nrounds,c(50,100,50,100)),all(g$eta==.03),all(g$gamma==.1))
# Actual prediction wrapper cannot hide an API failure behind .25 in strict mode.
fake<-structure(list(method='xgbTree',finalModel=structure(list(),class='xgb.Booster')),class='train')
models<-list(list(win=fake,podium=fake,top5=fake,top10=fake,features='x'))
target<-data.frame(ID=1,Skier='Toy',Nation='Toy',x=.5)
predict<-function(...) stop('fictional prediction API error')
stopifnot(inherits(try(get_leg_predictions(1,target,models),silent=TRUE),'try-error'))
Sys.setenv(NORDIC_TEAM_REQUIRE_XGBOOST='false')
legacy<-get_leg_predictions(1,target,models);stopifnot(legacy$Win_Prob==.25)
Sys.setenv(NORDIC_TEAM_REQUIRE_XGBOOST='true')
predict<-function(...) data.frame(No=.75,Yes=.25)
valid<-get_leg_predictions(1,target,models);stopifnot(valid$Win_Prob==.25)
cat('R supplied controls PASS\n')
'''
        with tempfile.TemporaryDirectory() as d:
            program='HELPER<-'+json.dumps(str(HELPER))+'\nSCRIPT<-'+json.dumps(str(SCRIPT))+'\nOUT<-'+json.dumps(d)+'\n'+program
            p=Path(d)/'test.R';p.write_text(program);r=subprocess.run(['Rscript',str(p)],capture_output=True,text=True)
            self.assertEqual(r.returncode,0,r.stdout+r.stderr)

if __name__=='__main__':unittest.main()
