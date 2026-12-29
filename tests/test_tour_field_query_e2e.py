"""Actual Tour prepare/model/workbook/validator/offline publication vertical slice.

Run with RUNTIME_SKI_SOURCE set to an accepted SOURCE-ONLY Ski checkout.
All athlete/history/HTTP bodies below are fictional. R model/fit, FIS parser,
identity join, workbook writer/validator and publication builder are never stubbed.
CSV files are passive probes of the actual R outputs, not a new public writer.
"""
import csv
import hashlib
import json
import math
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from datetime import date
from pathlib import Path

from pipelines.cross_country_tour_publication import build_tour_candidate
from pipelines.cross_country_tour_shadow import validate_tour_shadow

ROOT=Path(__file__).resolve().parents[1]
MODEL=ROOT/'content/post/cross-country/drafts/tds-picks-simulation.R'
HELPER=ROOT/'content/post/shared/tour_field_query_feature.R'
CONTRACT=ROOT/'tests/fixtures/tour_field_query/baseline_reversal.json'
LOGICAL=date(2027,1,1)
R=os.environ.get('R_BIN') or shutil.which('Rscript')


def csv_write(path,rows,fields=None):
    path.parent.mkdir(parents=True,exist_ok=True)
    with path.open('w',newline='') as f:
        writer=csv.DictWriter(f,fieldnames=fields or list(rows[0]));writer.writeheader();writer.writerows(rows)


def csv_read(path):
    with path.open(newline='') as f:return list(csv.DictReader(f))


def signatures(root):
    return {str(p.relative_to(root)):hashlib.sha256(p.read_bytes()).hexdigest() for p in root.rglob('*') if p.is_file()}


def baseline_source():
    contract=json.loads(CONTRACT.read_text());source=MODEL.read_text()
    if source.count(contract['prefit'])!=1:raise AssertionError('prefit insertion drift')
    source=source.replace(contract['prefit'],'')
    for change in contract['changes']:
        if source.count(change['replacement'])!=1:raise AssertionError('numerical delta drift')
        source=source.replace(change['replacement'],change['anchor'])
    if hashlib.sha256(source.encode()).hexdigest()!=contract['baseline_sha256']:raise AssertionError('not exact accepted baseline reversal')
    return source


R_PROBE=r'''
args <- commandArgs(trailingOnly=TRUE)
library(mgcv)
trace("gam",where=as.environment("package:mgcv"),tracer=quote(cat("fit\n",file=Sys.getenv("TOUR_TEST_GAM_TRACE"),append=TRUE)),print=FALSE)
source(args[[1]])
dir.create(args[[2]],recursive=TRUE,showWarnings=FALSE)
writeLines(paste(.Random.seed,collapse=","),file.path(args[[2]],"RNG.txt"))
for (sex in c("M","L")) {
  prefix <- if (sex == "M") "men" else "ladies"
  fit <- get(paste0(prefix,"_fallback_gam"))
  stopifnot(!is.null(fit),inherits(fit$model,"gam"))
  write.csv(get(paste0(prefix,"_final_results")),file.path(args[[2]],paste0(sex,".csv")),row.names=FALSE)
  write.csv(model.frame(fit$model),file.path(args[[2]],paste0(sex,"-training.csv")),row.names=FALSE)
  write.csv(data.frame(coef=coef(fit$model)),file.path(args[[2]],paste0(sex,"-coefficients.csv")),row.names=FALSE)
  write.csv(data.frame(residual_sd=fit$residual_sd),file.path(args[[2]],paste0(sex,"-fit.csv")),row.names=FALSE)
}
'''


class TourFieldQuerySourceTests(unittest.TestCase):
    def test_exact_reviewed_helper_and_three_edit_baseline(self):
        contract=json.loads(CONTRACT.read_text())
        self.assertEqual(contract['helper_sha256'],hashlib.sha256(HELPER.read_bytes()).hexdigest())
        baseline_source()
        workflow=(ROOT/'.github/workflows/cross-country-tour-shadow.yml').read_text()
        self.assertIn('/content/post/shared/tour_field_query_feature.R',workflow)


@unittest.skipUnless(R and os.environ.get('RUNTIME_SKI_SOURCE'),'requires actual R and accepted source-only Ski fixture')
class TourFieldQueryProductionE2E(unittest.TestCase):
    def test_actual_prepare_model_validator_and_publication_consumer(self):
        ski=Path(os.environ['RUNTIME_SKI_SOURCE']).resolve()
        if (ski/'elo/python/ski/polars').is_dir():ski=ski/'elo/python/ski/polars'
        sys.path.insert(0,str(ski))
        from cross_country_tour_inputs import build_tour_inputs
        retained=os.environ.get('TOUR_E2E_WORKSPACE')
        context=tempfile.TemporaryDirectory(prefix='tour-field-query-') if not retained else None
        work=Path(retained or context.name)
        if retained:work.mkdir(exist_ok=False,parents=True)
        try:
            accepted=work/'accepted';accepted.mkdir()
            schedule=accepted/'weekends.csv'
            schedule.write_bytes((ski/'tests/fixtures/cross_country_tour_contract/2027-tour.csv').read_bytes())
            paths={};athletes={}
            for sex,offset,gender in [('M',0,'men'),('L',100,'ladies')]:
                rows=[]
                for season in range(2022,2026):
                    for race in range(1,13):
                        for actor in range(1,6):
                            tour=(actor in (1,2) and race<=4) or (actor==3 and season==2023 and race<=2)
                            rows.append({'Date':f'{season-1}-12-{race+1:02d}','Season':season,'Race':race,'ID':str(offset+actor),'Skier':f'TOY-{sex}-{actor}','Nation':'Norway','Distance':'10','Event':'Tour de Ski' if tour else 'World Cup','City':'Tour De Ski' if tour else 'Davos','Place':6-actor,'Pelo':300+actor*300+race*(actor+3)+season%9,'Distance_F_Pelo':1300+actor*41+race})
                template=rows[-1]
                for actor,rating in [(1,2000),(2,1800),(3,1500),(4,1000),(4,1100),(5,1200)]:rows.append({**template,'Date':'2026-12-20','Season':2027,'Race':50,'ID':str(offset+actor),'Skier':f'TOY-{sex}-{actor}','Pelo':rating,'Event':'World Cup','City':'Davos'})
                rows.append({**template,'Date':'2022-06-01','ID':str(offset+99),'Skier':f'OUTSIDE-{sex}','Season':2022,'Race':99,'Pelo':9000,'Event':'World Cup','City':'Davos'})
                # Known identity but no eligible general/Tour model history -> original default80.
                rows.append({**template,'Date':'2026-10-01','ID':str(offset+6),'Skier':f'TOY-{sex}-6','Distance':'Ts','Event':'World Cup','City':'Davos'})
                p=accepted/f'{gender}_chrono_elevation.csv';csv_write(p,rows);paths[sex]=p
                athletes[sex]=[(str(offset+i),f'TOY-{sex}-{i}') for i in range(1,7)]
            aliases=accepted/'aliases.csv';csv_write(aliases,[],['sex','fis_competitor_id','fis_code','fis_name','canonical_id','canonical_name'])
            def fetch(url):
                sex='M' if 'raceid=52111' in url else 'L' if 'raceid=52110' in url else None
                if sex is None:raise AssertionError('unexpected provider URL '+url)
                return ('<html><body>'+''.join('<a class="table-row" href="?competitorid='+aid+'"><span class="athlete-name">'+name+'</span><span class="country__name-short">NOR</span><span class="justify-right gray pr-1">'+str(3000000+int(aid))+'</span></a>' for aid,name in athletes[sex])+'</body></html>').encode()
            source_before=signatures(accepted)
            bundle=work/'bundle'
            def prepare(output,fetcher=fetch):return build_tour_inputs(schedule=schedule,men_chrono=paths['M'],ladies_chrono=paths['L'],aliases_path=aliases,logical_date=LOGICAL,output_dir=output,fetcher=fetcher)
            prepared=prepare(bundle);self.assertEqual('candidate',prepared['status']);self.assertEqual(12,prepared['startlist_rows'])
            bundle_before=signatures(bundle);self.assertEqual(prepared,prepare(bundle));self.assertEqual(bundle_before,signatures(bundle));self.assertEqual(source_before,signatures(accepted))
            baseline=work/'baseline.R';baseline.write_text(baseline_source())
            driver=work/'probe.R';driver.write_text(R_PROBE)
            def run(label,model=MODEL,inputs=accepted,runtime=bundle,ok=True):
                target=work/label;target.mkdir()
                env={**os.environ,'NORDIC_BLOG_ROOT':str(ROOT),'NORDIC_TOUR_RUNTIME_ROOT':str(runtime),'NORDIC_SKI_DATA_ROOT':str(inputs),'NORDIC_PREDICTION_OUTPUT_ROOT':str(target/'predictions'),'NORDIC_LOG_ROOT':str(target/'logs'),'NORDIC_LOGICAL_DATE':LOGICAL.isoformat(),'NORDIC_N_SIMULATIONS':'250','NORDIC_RANDOM_SEED':'20270101','TOUR_TEST_GAM_TRACE':str(target/'GAM-CALLS.txt')}
                result=subprocess.run([R,'--vanilla',str(driver),str(model),str(target/'csv-probe')],cwd=ROOT,env=env,text=True,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,timeout=20)
                (target/'R.log').write_text(result.stdout)
                if ok:
                    self.assertEqual(0,result.returncode,result.stdout[-6000:]);self.assertEqual(2,len((target/'GAM-CALLS.txt').read_text().splitlines()))
                else:
                    self.assertNotEqual(0,result.returncode);self.assertNotIn('GAM trained',result.stdout)
                    self.assertFalse((target/'predictions').exists());self.assertFalse((target/'GAM-CALLS.txt').exists())
                return target,result.stdout
            b,_=run('baseline',baseline);c,_=run('candidate');repeat,_=run('candidate-repeat')
            for sex in ['M','L']:
                br={r['ID']:r for r in csv_read(b/'csv-probe'/f'{sex}.csv')};cr={r['ID']:r for r in csv_read(c/'csv-probe'/f'{sex}.csv')}
                self.assertEqual(set(br),set(cr));self.assertEqual(6,len(cr))
                self.assertEqual({'tds_history','blended','gam_scaled','default'},{r['Source'] for r in cr.values()})
                for aid in br:
                    for key in ['SD','TdS_History','Source']:self.assertEqual(br[aid][key],cr[aid][key])
                    if br[aid]['Source']!='gam_scaled':self.assertEqual(br[aid]['Predicted_Points'],cr[aid]['Predicted_Points'])
                for suffix in ['.csv','-training.csv','-coefficients.csv','-fit.csv']:
                    actual=(c/'csv-probe'/f'{sex}{suffix}').read_bytes()
                    self.assertEqual(actual,(repeat/'csv-probe'/f'{sex}{suffix}').read_bytes())
                    if suffix!='.csv':self.assertEqual(actual,(b/'csv-probe'/f'{sex}{suffix}').read_bytes())
                features=csv_read(c/'logs/tds-query-features'/f'{sex}-features.csv')
                self.assertEqual({2000.0},{float(r['field_denominator']) for r in features})
                actor=next(r for r in features if r['ID']==('4' if sex=='M' else '104'))
                self.assertEqual('1000',actor['rating']);self.assertEqual(.5,float(actor['candidate_feature']))
                self.assertAlmostEqual(1000/9000,float(actor['baseline_feature']))
            self.assertEqual((b/'csv-probe/RNG.txt').read_bytes(),(c/'csv-probe/RNG.txt').read_bytes())
            self.assertEqual((c/'csv-probe/RNG.txt').read_bytes(),(repeat/'csv-probe/RNG.txt').read_bytes())
            from openpyxl import load_workbook
            validation=validate_tour_shadow(runtime_dir=bundle,prediction_root=c/'predictions',logical_date=LOGICAL,n_simulations=250,random_seed=20270101,report_path=work/'validation.json')
            self.assertEqual({'M':{'rows':6},'L':{'rows':6}},validation['sexes'])
            for sex,gender in [('M','men'),('L','ladies')]:
                wb=load_workbook(c/'predictions/20270101'/f'{gender}.xlsx',read_only=True,data_only=True)
                records=list(wb.active.values);wb.close();probe={r['ID']:r for r in csv_read(c/'csv-probe'/f'{sex}.csv')}
                for _,aid,_,points in records[1:]:self.assertAlmostEqual(float(probe[str(aid)]['Predicted_Points']),points,places=10)
            publication=work/'publication'
            built=build_tour_candidate(prediction_root=c/'predictions',validation_report_path=work/'validation.json',logical_date=LOGICAL,output_root=publication)
            before=signatures(publication);self.assertEqual(built,build_tour_candidate(prediction_root=c/'predictions',validation_report_path=work/'validation.json',logical_date=LOGICAL,output_root=publication));self.assertEqual(before,signatures(publication))
            for gender in ['men','ladies']:
                data=json.loads((publication/'data/cross-country/drafts/tds-picks/20270101'/f'{gender}.json').read_text());self.assertEqual(6,len(data['rows']));self.assertEqual(['Skier','ID','Nation','Points'],data['headers'])
            self.assertIn("Ladies' Position Probabilities",(publication/"content/post/tds-picks/20270101.md").read_text())
            # Full-field guards execute through actual candidate source, before either fit.
            for label,mutate in [('same-day',lambda rows:rows.append({**rows[-2],'Date':'2027-01-01'})),('future',lambda rows:rows.append({**rows[-2],'Date':'2027-01-02'})),('missing-rating',lambda rows:next(r for r in rows if r['ID']=='4' and r['Date']=='2026-12-20').update(Pelo=''))]:
                bad=work/(label+'-inputs');shutil.copytree(accepted,bad);p=bad/paths['M'].name;rows=csv_read(p);mutate(rows);csv_write(p,rows);_,log=run(label,inputs=bad,ok=False)
                self.assertIn('strict prior' if label!='missing-rating' else 'unusable zero-history',log)
            bad_runtime=work/'duplicate-bundle';shutil.copytree(bundle,bad_runtime);p=bad_runtime/'startlist_tds_men.csv';rows=csv_read(p);rows.append(rows[0]);csv_write(p,rows)
            _,log=run('duplicate',runtime=bad_runtime,ok=False);self.assertIn('invalid complete supplied field IDs',log)
            waiting=work/'waiting-bundle';prepare(waiting);wait=prepare(waiting,lambda url:b'<html>not published</html>');self.assertEqual('waiting_for_startlists',wait['status']);self.assertFalse((waiting/'startlist_tds_men.csv').exists())
            self.assertEqual(before,signatures(publication));self.assertEqual(source_before,signatures(accepted))
            (work/'RESULT.json').write_text(json.dumps({'status':'PASS','scenario':'actual source-only Ski Tour prepare/FIS parser/identity -> original baseline and integratedcandidate+repeat6GAMfits/allroutes/250drawseed20270101 -> originalXLSX+passiveCSV -> normalXLSXvalidator -> actualpublicationJSONpostbuilder/readback/repeat','actors':12,'training_frames_coefficients_residualSD_RNG_equal':True,'unaffected_means_SD_routes_history_equal':True,'complete_field_max_from_history_route':2000,'outside_historical_max':9000,'latest_stable_tie_rating':1000,'same_future_missing_duplicate_pre_fit_holds':True,'provider_HTTP_only_mocked':True,'Hugo_deployment_unexercised':True},indent=2))
        finally:
            if context:context.cleanup()


if __name__=='__main__':unittest.main()
