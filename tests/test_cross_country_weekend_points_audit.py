"""Tiny supplied-state diagnostics and parity controls; no fit or live history."""
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SOURCE = ROOT / 'content/post/cross-country/drafts/weekly-picks-simulation.R'

class WeekendPointsAudit(unittest.TestCase):
    def test_additive_outputs_keep_legacy_workbook_fields(self):
        source = SOURCE.read_text()
        for field in ('`Races Count` = Races_Count', '`Sprint Races Count` = Sprint_Races_Count',
                      '`Total Points` = round(Total_Points, 2)', 'Expected_Points = mean_points * Race_Prob'):
            self.assertIn(field, source)
        self.assertIn('"weekend_points_audit.csv"', source)
        self.assertIn('"weekend_participation_summary.csv"', source)
        self.assertNotIn('Race1_Prob_Before_Prob', source)

    @unittest.skipUnless(shutil.which('Rscript'), 'optional R supplied-state check requires Rscript')
    def test_production_declarations_with_supplied_tiny_states(self):
        code = r'''
        suppressPackageStartupMessages(library(dplyr))
        args<-commandArgs(TRUE); expressions<-as.list(parse(file=args[1]))
        declarations<-c('normalize_contract_quota_vector','quota_contract_enabled',
          'normalize_to_quota','explicit_participation_mask','process_gender_probabilities',
          'simulate_race_positions','build_weekend_points_audit','summarize_weekend_points_audit')
        for(n in declarations){hit<-Filter(function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name(n)),expressions);stopifnot(length(hit)==1);eval(hit[[1]])}
        log_info<-log_error<-function(...)invisible(NULL)
        get_race_probability<-function(...) .4
        gam<-predict<-function(...)stop('Model work forbidden')
        rows<-data.frame(ID=c('out','unknown','in'),FIS_Code=c('1','2','3'),
          Skier=c('Excluded','Unqualified','Confirmed'),Nation='Sweden',
          Quota_Contract_Version='fixture',Base_Nation_Quota=2,Shared_Event_Quota=2,
          Personal_Quota=0,Personal_Start_Right='',Is_Host_Nation=FALSE,
          Team_Event_Weekend_Exception=FALSE,Max_Nation_Starters=10,
          Race1_Prob=c(0,NA,1),Race1_Official=FALSE,Race1_Announced=c(TRUE,FALSE,TRUE))
        races<-data.frame(distance='Sprint',technique='F')
        # Strip only the diagnostic recording loop to compare original arithmetic.
        legacy_process<-process_gender_probabilities; b<-as.list(body(legacy_process))
        diagnostic<-vapply(b,function(e)is.call(e)&&identical(e[[1]],as.name('for'))&&grepl('_Q_Before_Quota',paste(deparse(e),collapse='')),logical(1))
        stopifnot(sum(diagnostic)==1);body(legacy_process)<-as.call(b[!diagnostic])
        set.seed(71);seed_before<-.Random.seed
        original<-legacy_process(rows,data.frame(),races)
        updated<-process_gender_probabilities(rows,data.frame(),races)
        stopifnot(identical(original,updated[,names(original)]),identical(.Random.seed,seed_before),
          identical(updated$Race1_Q_Before_Quota,c(0,.4,1)))
        # The actual simulation uses identical draws/ranking and all legacy results.
        old_simulate<-simulate_race_positions
        drop_column<-function(e){
          if(!is.call(e))return(e)
          if(identical(e[[1]],as.name('data.frame'))&&'n_gam_fill'%in%names(e))e<-e[names(e)!='n_gam_fill'|names(e)=='']
          for(j in seq_along(e))if(j>1)e[[j]]<-drop_column(e[[j]])
          e
        }
        body(old_simulate)<-drop_column(body(old_simulate))
        distributions<-list(list(athlete_id='unknown',mean=60,sd=10,n_actual_races=8,n_gam_fill=6,adjustment=2),
                            list(athlete_id='in',mean=80,sd=12,n_actual_races=14,n_gam_fill=0,adjustment=0))
        set.seed(89);a<-old_simulate(distributions,16,c(1,3),1,5,20);old_seed<-.Random.seed
        set.seed(89);b<-simulate_race_positions(distributions,16,c(1,3),1,5,20)
        stopifnot(identical(a,b[,names(a)]),identical(old_seed,.Random.seed),identical(b$n_gam_fill,c(0,6)))
        b$Race<-1;b$Expected_Points<-b$mean_points*updated$Race1_Prob[match(b$athlete_id,updated$ID)]
        seed_before<-.Random.seed
        audit<-build_weekend_points_audit(updated,list(all_results=b),races,'L','2026-12-04')
        stopifnot(identical(.Random.seed,seed_before),identical(audit$known_status,c('OUT','UNKNOWN','IN')),
          identical(audit$confirmed_entry,c(FALSE,FALSE,TRUE)),identical(audit$modelled_row,c(FALSE,TRUE,TRUE)),
          identical(audit$participation_adjusted_wc_finish_points_estimate,c(0,60,80)),
          identical(audit$conditional_wc_finish_points_score,c(NA_real_,60,80)),
          all(audit$scoring_target=='WC_finish_points_score'))
        summary<-summarize_weekend_points_audit(audit)
        stopifnot(summary$runtime_rows==3,summary$modelled_rows==2,summary$confirmed_entries==1,
          summary$unknown_status_rows==1,summary$known_excluded_rows==1,summary$expected_starts_sum_q==2)
        # An unknown normalised to q=1 is still not a confirmed entry. Missing
        # model output for positive-q rows remains unknown, never zero-filled.
        missing<-build_weekend_points_audit(updated,NULL,races,'L','2026-12-04')
        stopifnot(is.na(missing$participation_adjusted_wc_finish_points_estimate[2]),
          missing$participation_adjusted_wc_finish_points_estimate[1]==0)
        output<-tempfile(fileext='.csv');write.csv(audit,output,row.names=FALSE,na='')
        roundtrip<-read.csv(output,stringsAsFactors=FALSE);stopifnot(nrow(roundtrip)==3,
          identical(roundtrip$known_status,audit$known_status));unlink(output)
        cat('PASS probability/output parity; simulation/RNG parity; audit/count/CSV semantics\n')
        '''
        result = subprocess.run(['Rscript', '-e', code, str(SOURCE)], text=True,
                                capture_output=True, timeout=30)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn('PASS probability/output parity', result.stdout)
        print(result.stdout.strip())

if __name__ == '__main__':
    unittest.main()
