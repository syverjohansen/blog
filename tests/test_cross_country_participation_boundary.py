"""Actual consumer and actual R declarations, synthetic metadata only/no models."""

import csv, hashlib, io, json, shutil, subprocess, tempfile, unittest
from pathlib import Path
from pipelines.cross_country_weekend_consumer import _runtime_rows

ROOT = Path(__file__).resolve().parents[1]
R = shutil.which("Rscript")


class ParticipationBoundaryTests(unittest.TestCase):
    def rows(self):
        names = [
            "Valnes",
            "Nyenget",
            "Ree",
            "Klaebo",
            "Heggen",
            "Amundsen",
            "Hedda",
            "Slind",
            "Unknown",
        ]
        pattern = {
            "Valnes": (1, 1, 0),
            "Nyenget": (1, 0, 1),
            "Ree": (1, 0, 1),
            "Klaebo": (1, 1, 1),
            "Heggen": (1, 1, 1),
            "Amundsen": (1, 1, 1),
            "Hedda": (1, 1, 0),
            "Slind": (0, 0, 0),
            "Unknown": (1, None, None),
        }
        rows = []
        for name in names:
            for i, flag in enumerate(pattern[name], 1):
                if flag == 0 and (name != "Slind" or i == 1):
                    continue
                rows.append(
                    {
                        "race_id": str(i),
                        "canonical_athlete_id": name,
                        "canonical_name": name,
                        "canonical_nation": "Portugal",
                        "fis_code": name,
                        "source_mode": "official_fis_startlist"
                        if i == 1
                        else "announced_roster_evidence"
                        if flag == 1
                        else "latest_season_fallback",
                    }
                )
        order = {("M", str(i)): i for i in range(1, 4)}
        modes = {
            ("M", "1"): "official_fis_startlist",
            ("M", "2"): "announced_roster_overlay",
            ("M", "3"): "announced_roster_overlay",
        }
        return _runtime_rows(
            "M",
            rows,
            order,
            modes,
            announced_exclusions={("M", str(i), "Slind") for i in range(1, 4)},
        )

    def test_exact_source_subsets_and_unknown_provenance(self):
        fields, rows = self.rows()
        by = {r["Skier"]: r for r in rows}
        for name, count in [
            ("Valnes", 2),
            ("Nyenget", 2),
            ("Ree", 2),
            ("Klaebo", 3),
            ("Heggen", 3),
            ("Amundsen", 3),
            ("Hedda", 2),
            ("Slind", 0),
        ]:
            self.assertEqual(
                sum(by[name][f"Race{i}_Prob"] == "1" for i in range(1, 4)), count, name
            )
            self.assertEqual(by[name]["Race1_Official"], "true")
            self.assertEqual(by[name]["Race1_Announced"], "false")
            self.assertEqual(by[name]["Race3_Announced"], "true")
        self.assertEqual(by["Unknown"]["Race2_Prob"], "")
        self.assertEqual(by["Unknown"]["Race2_Announced"], "false")

    def test_retained_inspection_uses_real_consumer_masks_and_schedule_order(self):
        from pipelines.cross_country_participation_gate import (
            inspect_runtime,
            ParticipationGateError,
        )

        fields, rows = self.rows()
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            bundle = root / "bundle.json"
            bundle.write_text("{}")
            outputs = {}

            def save(name, payload, count):
                (root / name).write_bytes(payload)
                outputs[name] = {
                    "sha256": hashlib.sha256(payload).hexdigest(),
                    "rows": count,
                }

            def csv_payload(fields, rows):
                out = io.StringIO()
                writer = csv.DictWriter(out, fieldnames=fields)
                writer.writeheader()
                writer.writerows(rows)
                return out.getvalue().encode()

            save("startlist_weekend_men.csv", csv_payload(fields, rows), len(rows))
            save("startlist_weekend_ladies.csv", csv_payload(["ID", "Skier"], []), 0)
            schedule = [
                {"Sex": "M", "Startlist": "https://www.fis-ski.com/?raceid=" + key}
                for key in ["3", "1", "2"]
            ]
            save("weekends.csv", csv_payload(["Sex", "Startlist"], schedule), 3)
            report = {
                "source_report_sha256": hashlib.sha256(bundle.read_bytes()).hexdigest(),
                "participation_provenance": "official-event-column+per-athlete-announced-bit/v1",
                "event_modes": {
                    "M/" + k: "announced_roster_overlay" for k in ["1", "2", "3"]
                },
                "outputs": outputs,
            }
            (root / "runtime_report.json").write_text(json.dumps(report))
            receipt = inspect_runtime(root, bundle)
            by = {a["name"]: a for a in receipt["athletes"]}
            self.assertEqual(by["Valnes"]["known_races"], 2)
            self.assertEqual(by["Unknown"]["unknown_races"], 2)
            self.assertEqual(
                [e["race_id"] for e in by["Valnes"]["events"]], ["3", "1", "2"]
            )
            (root / "startlist_weekend_men.csv").write_text("changed")
            with self.assertRaisesRegex(ParticipationGateError, "CSV changed"):
                inspect_runtime(root, bundle)

    @unittest.skipUnless(
        R,
        "Optional R locally; dedicated XC evidence job requires this exact test with zero skips",
    )
    def test_actual_R_preserves_any_country_known_0_1_unknown_fallback_no_RNG(self):
        code = r"""
  suppressPackageStartupMessages(library(dplyr))
  expressions <- parse(commandArgs(TRUE)[1])
  wanted <- c("explicit_participation_mask","process_gender_probabilities","normalize_to_quota")
  found <- character()
  for(e in expressions) {
    if(is.call(e) && identical(e[[1]],as.name("<-")) && is.symbol(e[[2]]) && as.character(e[[2]]) %in% wanted) {
      eval(e,.GlobalEnv);found<-c(found,as.character(e[[2]]))
    }
  }
  stopifnot(setequal(found,wanted))
  log_info <- function(...) invisible(NULL)
  quota_contract_enabled <- function(...) FALSE
  get_additional_nation_skiers <- function(...) character()
  calls <- 0L
  get_race_probability <- function(...) {calls<<-calls+1L;0.4}
  gam <- predict <- rnorm <- runif <- sample <- function(...) stop("MODEL_OR_DRAW_SENTINEL")
  before_exists <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
  if(before_exists) before <- get(".Random.seed",envir=.GlobalEnv)
  input <- data.frame(ID=c("a","b","c"),Skier=c("Known Out","Known In","Unknown"),Nation="Portugal",Quota=4,
                      Race1_Prob=c(0,1,NA),Race1_Official=FALSE,Race1_Announced=c(TRUE,TRUE,FALSE))
  races <- data.frame(distance="10",technique="C")
  output <- process_gender_probabilities(input,data.frame(),races)
  stopifnot(output$Race1_Prob[1]==0,output$Race1_Prob[2]==1,output$Race1_Prob[3]>0,calls==1L)
  # Legacy config must not undo exact source decisions in either direction.
  input$Config_Nation <- TRUE;input$In_Config <- c(TRUE,FALSE,TRUE);calls<-0L
  output <- process_gender_probabilities(input,data.frame(),races)
  stopifnot(output$Race1_Prob[1]==0,output$Race1_Prob[2]==1)
  # Official field has precedence and cannot be relabelled announced.
  input$Race1_Official<-TRUE;input$Race1_Announced<-FALSE;input$Race1_Prob<-c(1,0,1);calls<-0L
  output<-process_gender_probabilities(input,data.frame(),races)
  stopifnot(identical(output$Race1_Prob,c(1,0,1)),calls==0L)
  bad<-input;bad$Race1_Announced<-TRUE
  stopifnot(inherits(try(explicit_participation_mask(bad,1),silent=TRUE),"try-error"))
  stopifnot(identical(before_exists,exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)))
  if(before_exists) stopifnot(identical(before,get(".Random.seed",envir=.GlobalEnv)))
  cat("PARTICIPATION_DECLARATIONS_PASS no fit/predict/draw/RNG\n")
  """
        with tempfile.TemporaryDirectory() as directory:
            p = Path(directory) / "check.R"
            p.write_text(code)
            r = subprocess.run(
                [
                    R,
                    str(p),
                    str(
                        ROOT
                        / "content/post/cross-country/drafts/weekly-picks-simulation.R"
                    ),
                ],
                capture_output=True,
                text=True,
                timeout=30,
            )
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("PARTICIPATION_DECLARATIONS_PASS", r.stdout)


if __name__ == "__main__":
    unittest.main()
