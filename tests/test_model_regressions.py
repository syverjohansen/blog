"""Execute isolated R model functions against production failure fixtures."""
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

@unittest.skipUnless(shutil.which('Rscript'), 'Rscript required')
class ModelRegressionTests(unittest.TestCase):
    def run_r(self, script):
        script = 'source("content/post/shared/recap_history.R"); source("content/post/shared/prediction_csv.R");\n' + script
        result = subprocess.run(['Rscript', '-e', script], cwd=ROOT, capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_freestyle_only_schedule_keeps_character_technique(self):
        self.run_r('''
          wanted <- c("determine_race_type_key", "validate_official_identities")
          source_file <- "content/post/cross-country/drafts/race-picks-simulation.R"
          for (e in parse(source_file)) {
            if (is.call(e) && identical(e[[1]], as.name("<-")) &&
                as.character(e[[2]]) %in% wanted) eval(e)
          }
          official <- data.frame(ID=NA,Skier="Unmatched Athlete",In_FIS_List=TRUE)
          stopifnot(inherits(try(validate_official_identities(official),silent=TRUE),"try-error"))
          official$ID <- 571
          validate_official_identities(official)
          # Execute the actual production schedule reader on the failing CSV shape.
          races_file <- tempfile()
          writeLines(c("Date,Distance,Technique,MS", "11/29/2026,20,F,1"), races_file)
          for (e in parse(source_file)) {
            if (is.call(e) && identical(e[[1]], as.name("<-")) &&
                identical(e[[2]], as.name("races"))) {
              races <- eval(e[[3]][[2]])
              break
            }
          }
          stopifnot(identical(races$Technique, "F"))
          stopifnot(determine_race_type_key(races$Distance[1], races$Technique[1], races$MS[1]) == "Distance_F_Ms")
        ''')

    def test_biathlon_missing_gam_prediction_uses_finite_history(self):
        self.run_r('''
          library(dplyr)
          for (e in parse("content/post/biathlon/drafts/race-recap2.R")) {
            if (is.call(e) && identical(e[[1]], as.name("<-")) &&
                identical(e[[2]], as.name("get_race_history"))) eval(e)
          }
          create_points_columns <- function(x) x
          men_chrono <- data.frame(Skier="Martin Uldal", City="Venue", RaceType="Individual",
                                  Season=2027, Date=as.Date("2026-11-29")-1:5,
                                  Points=I(as.list(c(15,30,45,60,75))))
          set.seed(123)
          values <- get_race_history("Martin Uldal", "Individual", list(), 10)
          stopifnot(length(values)==10, all(is.finite(values)), identical(values[1:5], c(15,30,45,60,75)))
          other <- get_race_history("Martin Uldal", "Mass_Start", list(), 10)
          stopifnot(length(other)==10, all(is.finite(other)))
          stopifnot(inherits(try(get_race_history("Unknown", "Individual", list(), 10), silent=TRUE), "try-error"))
        ''')

    def test_recap_point_converters_and_empty_training_frames(self):
        self.run_r("""
          library(dplyr); library(purrr)
          for (sport in c("biathlon", "skijump", "cross-country")) {
            wanted <- c("regular_points","mass_start_points","individual_points","wc_points","stage_points","tds_points","place_to_points","stage_to_points","tds_to_points","create_points_columns","select_gam_features")
            for (e in parse(paste0("content/post/",sport,"/drafts/race-recap2.R"))) {
              if (is.call(e) && identical(e[[1]],as.name("<-")) && is.symbol(e[[2]]) && as.character(e[[2]]) %in% wanted) eval(e)
            }
            input <- data.frame(Place=c(0,1,200,NA), RaceType="Individual")
            values <- create_points_columns(input)$Points
            stopifnot(is.numeric(values), length(values)==4, values[1]==0, values[2]>0, values[3]==0, values[4]==0)
            stopifnot(is.null(select_gam_features(data.frame())$gam_model))
          }
          stopifnot(identical(complete_recap_history(as.list(c(10,20)),numeric(),numeric(),2,100,"test"), c(10,20)))
        """)

    def test_open_season_prediction_cohort_uses_latest_actual_post_race_ratings(self):
        self.run_r("""
          library(dplyr)
          history <- data.frame(ID=c(1,1,1,2),Season=c(2026,2027,2027,2027),
                                City=c("Summer","Ruka","Ruka","Ruka"),Place=c(0,2,1,4),
                                Date=as.Date(c("2026-05-01","2026-11-27","2026-11-29","2026-11-27")),
                                Race=c(0,1,3,1),Elo=c(1500,1550,1600,1400),Pelo=c(1500,1500,1550,1300))
          cohort <- recap_prediction_cohort(history)
          stopifnot(nrow(cohort)==2, all(cohort$Season==2027), all(cohort$Race==0),
                    identical(cohort$Pelo,cohort$Elo), cohort$Elo[cohort$ID==1]==1600)
          stopifnot(history$Pelo[3]==1550)
        """)
