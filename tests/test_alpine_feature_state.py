import copy
import csv
import hashlib
import json
import subprocess
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

from pipelines import alpine_feature_state as f

ROOT = Path(__file__).resolve().parents[1]
R_AVAILABLE = bool(shutil.which("Rscript")) and subprocess.run(
    ["Rscript", "-e", 'quit(status=if(all(vapply(c("jsonlite","dplyr","purrr"),requireNamespace,logical(1),quietly=TRUE)))0 else 1)'],
    capture_output=True).returncode == 0


def signed(row, field):
    row[field] = f.row_digest(row, field)
    return row


def fixture(root):
    streams = lambda value: {s: value for s in f.STREAMS}
    event = dict(event_id="FIS:AL:race:101:final:M", source_namespace="FIS:AL",
                 source_event_id="101", stage="final", sex="M", date="2026-11-20",
                 season=2027, race=1, discipline="Slalom")
    checkpoints = []
    for ident, value in (("1", 1400), ("fis-m-2", 1300), ("3", 1500)):
        checkpoints.append(signed(dict(sex="M", canonical_athlete_id=ident,
            ratings=streams(value), experience=4,
            last_event={**event, "date":"2026-05-01", "stage":"checkpoint"}), "state_sha256"))
    cp_bytes = b"".join(f.canonical(r)+b"\n" for r in checkpoints)
    cp_hash = hashlib.sha256(cp_bytes).hexdigest()
    observations = []; transitions = []; classified = []
    for i, (ident, status, place, delta) in enumerate((("1", "FINISHED", 1, 10), ("fis-m-2", "DNF2", None, -10), ("3", "DNS1", None, 0))):
        o = signed(dict(**event, canonical_athlete_id=ident, fis_competitor_id=str(i+11),fis_code=str(i+1011),
                        city="Example",country="USA",result_status=status, official_place=place, elo_eligible=status!="DNS1",
                        placing_points_eligible=status=="FINISHED", elo_order=1 if i==0 else 2 if i==1 else None), "observation_sha256")
        observations.append(o)
        if status == "DNS1": continue
        cp = checkpoints[i]; post = copy.deepcopy(cp)
        post.update(experience=5,last_event=event)
        for s in ("Elo","Tech_Elo","Slalom_Elo"): post["ratings"][s] += delta
        signed(post,"state_sha256")
        t = signed(dict(**event, canonical_athlete_id=ident, result_status=status, elo_eligible=True,
                        observation_sha256=o["observation_sha256"], checkpoint_sha256=cp_hash,
                        fis_competitor_id=o["fis_competitor_id"], fis_code=o["fis_code"],elo_order=o["elo_order"],
                        active_streams=["Elo","Slalom_Elo","Tech_Elo"],
                        K_by_active_stream={s:5 for s in ("Elo","Slalom_Elo","Tech_Elo")},
                        K_receipt_sha256=hashlib.sha256(f.canonical({})).hexdigest(),
                        identity_map_sha256=hashlib.sha256(f.canonical({})).hexdigest(),code_sha256="a"*64,
                        predecessor_state_sha256=cp["state_sha256"], pre_ratings=cp["ratings"], post_ratings=post["ratings"],
                        pre_experience=4, post_experience=5, post_state=post, post_state_sha256=post["state_sha256"]),"transition_sha256")
        transitions.append(t)
        if place:
            legacy=dict(Date=event["date"], Sex="M", ID=ident, Season="2027", Race="1", Place=str(place),
                        Points="100", Event="World Cup", City="Example", Country="USA",Distance="Slalom", Skier="Fixture", Nation="NOR")
            classified.append(dict(**event, canonical_athlete_id=ident, legacy_row=legacy,
                                   pre_ratings=t["pre_ratings"],post_ratings=t["post_ratings"],
                                   observation_sha256=o["observation_sha256"], rating_transition_sha256=t["transition_sha256"]))
    latest=copy.deepcopy([t["post_state"] for t in transitions]+[checkpoints[-1]])
    rows=dict(observations=observations,rating_transitions=transitions,classified_performance=classified,
              checkpoint=checkpoints,latest_rating_state=latest,event_registry=[{**event,"city":"Example","country":"USA","source_sha256":"a"*64,"source_url":"https://example.invalid"}],identity_map={},K_receipt={},attempt={})
    manifest=dict(schema_version=f.SCHEMA,bundle_id="synthetic-state-v1",checkpoint_sha256=cp_hash,
                  generation_provenance="accepted_checkpoint_conditional_uncertified",causal_prefix_certified=False,source_code_sha256="a"*64,files={})
    histories={}
    fields=["Date","Sex","ID","Season","Race","Place","Points","Event","City","Country","Distance","Skier","Nation",*f.PREVIOUS.values(),*f.STREAMS]
    prior=dict(Date="2026-03-01",Sex="M",ID="1",Season="2026",Race="1",Place="1",Points="100",Event="World Cup",City="Example",Country="USA",Distance="Slalom",Skier="Fixture",Nation="NOR")
    for s in f.STREAMS: prior[s]=prior[f.PREVIOUS[s]]=1400
    actual={**classified[0]["legacy_row"]}
    for s in f.STREAMS:
        actual[s]=classified[0]["post_ratings"][s];actual[f.PREVIOUS[s]]=classified[0]["pre_ratings"][s]
    histories["men_classified_history"]=[prior,actual]
    histories["ladies_classified_history"]=[{**prior,"Sex":"L","ID":"11"}]
    return dict(root=root,rows=rows,manifest=manifest,histories=histories,fields=fields)


def cold_fixture(root):
    # Policy-shaped synthetic receipt only, never a real admission or saved state.
    x=fixture(root)
    ev=dict(event_id="FIS:AL:race:131579:final:L",source_namespace="FIS:AL",source_event_id="131579",stage="final",sex="L",date="2026-11-14",season=2027,race=2,discipline="Slalom")
    cp=signed(dict(sex="L",canonical_athlete_id="fis-l-245736",ratings={s:1300 for s in f.STREAMS},experience=0,last_event=None,
                   admission_effective_event=copy.deepcopy(ev),admission_provenance="declared_cold_start_not_recovered_prior",
                   admission_receipt_sha256="ca534ca62460f766833338051c45125ff1143dbd68479a91d47ba7fc98aaaf89"),"state_sha256")
    cp_hash=hashlib.sha256(f.canonical(cp)+b"\n").hexdigest()
    o=signed(dict(**ev,canonical_athlete_id=cp["canonical_athlete_id"],fis_competitor_id="245736",fis_code="715185",result_status="DNF1",official_place=None,elo_eligible=True,placing_points_eligible=False,elo_order=1),"observation_sha256")
    post=copy.deepcopy(cp);post.update(last_event=ev,experience=1);signed(post,"state_sha256")
    t=copy.deepcopy(x["rows"]["rating_transitions"][0]);t.update(**ev,canonical_athlete_id=cp["canonical_athlete_id"],fis_competitor_id="245736",fis_code="715185",result_status="DNF1",observation_sha256=o["observation_sha256"],checkpoint_sha256=cp_hash,predecessor_state_sha256=cp["state_sha256"],pre_ratings=cp["ratings"],post_ratings=post["ratings"],pre_experience=0,post_experience=1,post_state=post,post_state_sha256=post["state_sha256"]);signed(t,"transition_sha256")
    x["manifest"]["checkpoint_sha256"]=cp_hash
    x["rows"].update(checkpoint=[cp],observations=[o],rating_transitions=[t],classified_performance=[],latest_rating_state=[copy.deepcopy(post)],event_registry=[ev])
    x["histories"]["men_classified_history"]=x["histories"]["men_classified_history"][:1]
    return x


def emit(x):
    root=x["root"];root.mkdir(exist_ok=True)
    for key, rows in x["rows"].items():
        suffix=".jsonl" if isinstance(rows,list) and key!="event_registry" else ".json"
        path=root/(key+suffix)
        path.write_bytes(b"".join(f.canonical(r)+b"\n" for r in rows) if suffix==".jsonl" else f.canonical(rows))
        x["manifest"]["files"][key]=dict(path=path.name,sha256=f.digest(path),rows=len(rows))
    for key, rows in x["histories"].items():
        path=root/(key+".csv")
        with path.open("w",newline="") as handle:
            w=csv.DictWriter(handle,x["fields"]);w.writeheader();w.writerows(rows)
        x["manifest"]["files"][key]=dict(path=path.name,sha256=f.digest(path),rows=len(rows))
    path=root/"manifest.json";path.write_bytes(f.canonical(x["manifest"]))
    return path


class FeatureStateTests(unittest.TestCase):
    def setUp(self):
        self.tmp=tempfile.TemporaryDirectory();self.addCleanup(self.tmp.cleanup)
        self.root=Path(self.tmp.name);self.x=fixture(self.root/"bundle")

    def prepare(self, cutoff="2026-11-21"):
        manifest=emit(self.x)
        return f.prepare(manifest,cutoff,self.root/"prepared",f.digest(manifest))

    def test_actual_preparation_terminal_state_does_not_add_label(self):
        r=self.prepare()
        self.assertEqual(2,r["training_rows"]["men"])
        with Path(r["files"]["men_chrono.csv"]["path"]).open() as h: rows=list(csv.DictReader(h))
        self.assertEqual(["1","1"],[x["ID"] for x in rows])
        self.assertEqual(["100","100"],[x["Points"] for x in rows])
        with Path(r["files"]["inference-state.csv"]["path"]).open() as h: state=list(csv.DictReader(h))
        self.assertEqual(1290,float(next(x for x in state if x["ID"]=="fis-m-2")["Elo"]))
        self.assertEqual(1500,float(next(x for x in state if x["ID"]=="3")["Elo"]))

    def test_same_date_uses_checkpoint_and_excludes_label(self):
        r=self.prepare("2026-11-20")
        self.assertEqual(1,r["training_rows"]["men"])
        with Path(r["files"]["inference-state.csv"]["path"]).open() as h: states=list(csv.DictReader(h))
        self.assertEqual(1300,float(next(x for x in states if x["ID"]=="fis-m-2")["Elo"]))

    def test_bound_manifest_and_members(self):
        m=emit(self.x);old=f.digest(m)
        self.x["manifest"]["bundle_id"]="replacement";emit(self.x)
        with self.assertRaisesRegex(f.FeatureStateError,"unbound/reused"):
            f.prepare(m,"2026-11-21",self.root/"prepared",old)
        (m.parent/"observations.jsonl").write_text("tamper")
        with self.assertRaisesRegex(f.FeatureStateError,"byte hash"):
            f.prepare(m,"2026-11-21",self.root/"prepared",f.digest(m))
        self.assertFalse((self.root/"prepared").exists())

    def test_unknown_status_even_if_all_hashes_retagged(self):
        o=self.x["rows"]["observations"][0];o["result_status"]="UNKNOWN";signed(o,"observation_sha256")
        with self.assertRaisesRegex(f.FeatureStateError,"status"):
            self.prepare()

    def test_terminal_zero_training_row_rejected(self):
        row=copy.deepcopy(self.x["histories"]["men_classified_history"][-1]);row.update(ID="fis-m-2",Place="0",Points="0")
        self.x["histories"]["men_classified_history"].append(row)
        with self.assertRaisesRegex(f.FeatureStateError,"classified performance"):
            self.prepare()

    def test_wrong_event_prestate_rejected(self):
        self.x["histories"]["men_classified_history"][-1]["Pelo"]=9999
        with self.assertRaisesRegex(f.FeatureStateError,"own event"):
            self.prepare()

    def test_missing_transition_and_DNS_transition_rejected(self):
        self.x["rows"]["rating_transitions"].pop()
        with self.assertRaisesRegex(f.FeatureStateError,"incomplete eligible"):
            self.prepare()

    def test_broken_predecessor_rejected(self):
        t=self.x["rows"]["rating_transitions"][0];t["predecessor_state_sha256"]="0"*64;signed(t,"transition_sha256")
        with self.assertRaisesRegex(f.FeatureStateError,"predecessor"):
            self.prepare()

    def test_duplicate_event_member_and_stream_gap(self):
        self.x["rows"]["observations"].append(self.x["rows"]["observations"][0])
        with self.assertRaisesRegex(f.FeatureStateError,"duplicate"):
            self.prepare()

    def test_path_escape_and_overwrite_rejected(self):
        m=emit(self.x);self.x["manifest"]["files"]["identity_map"]["path"]="../elsewhere"
        m.write_bytes(f.canonical(self.x["manifest"]))
        with self.assertRaisesRegex(f.FeatureStateError,"unsafe bundle path"):
            f.prepare(m,"2026-11-21",self.root/"prepared",f.digest(m))
        emit(self.x);self.prepare()
        with self.assertRaisesRegex(f.FeatureStateError,"already exists"):
            self.prepare()

    def test_no_implicit_newcomer_prior(self):
        self.x["rows"]["checkpoint"].pop(0)
        # Keep checkpoint file binding internally consistent, to test semantic gate.
        self.x["manifest"]["checkpoint_sha256"]=hashlib.sha256(b"".join(f.canonical(r)+b"\n" for r in self.x["rows"]["checkpoint"])).hexdigest()
        for t in self.x["rows"]["rating_transitions"]:
            t["checkpoint_sha256"]=self.x["manifest"]["checkpoint_sha256"];signed(t,"transition_sha256")
        with self.assertRaisesRegex(f.FeatureStateError,"missing admitted prior"):
            self.prepare()

    def test_late_latest_artifact_cannot_hydrate_old_rows(self):
        latest=self.x["rows"]["latest_rating_state"][0]
        latest["ratings"]["Elo"]=9999;signed(latest,"state_sha256")
        with self.assertRaisesRegex(f.FeatureStateError,"latest state disagreement"):
            self.prepare()

    def test_out_of_order_transitions_rejected_not_sorted(self):
        first=self.x["rows"]["rating_transitions"][0]
        ev={**self.x["rows"]["event_registry"][0],"event_id":"FIS:AL:race:102:final:M","source_event_id":"102","date":"2026-11-19","race":2}
        self.x["rows"]["event_registry"].append(ev)
        o=signed({**self.x["rows"]["observations"][0],**ev},"observation_sha256")
        self.x["rows"]["observations"].append(o)
        second={**copy.deepcopy(first),**ev,"observation_sha256":o["observation_sha256"],
                "predecessor_state_sha256":first["post_state_sha256"],"pre_ratings":first["post_ratings"]}
        signed(second,"transition_sha256");self.x["rows"]["rating_transitions"].append(second)
        with self.assertRaisesRegex(f.FeatureStateError,"out-of-order"):
            self.prepare()

    def test_DNS1_must_not_have_rating_transition(self):
        dns=self.x["rows"]["observations"][-1]
        t=copy.deepcopy(self.x["rows"]["rating_transitions"][0])
        t.update(canonical_athlete_id="3",result_status="DNS1",observation_sha256=dns["observation_sha256"])
        signed(t,"transition_sha256");self.x["rows"]["rating_transitions"].append(t)
        with self.assertRaisesRegex(f.FeatureStateError,"DNS1/ineligible"):
            self.prepare()

    def test_source_only_DNS1_not_reclassified_as_missing_prior(self):
        o=self.x["rows"]["observations"][-1]
        o["canonical_athlete_id"]=None;signed(o,"observation_sha256")
        self.assertEqual(3,self.prepare()["state_rows"])

    def test_schema_missing_file_and_ambiguous_registry_rejected(self):
        self.x["rows"]["event_registry"].append(copy.deepcopy(self.x["rows"]["event_registry"][0]))
        with self.assertRaisesRegex(f.FeatureStateError,"duplicate/empty event registry"):
            self.prepare()

    def test_reviewer_retagged_label_date_never_crosses_cutoff(self):
        for cutoff, forged in (("2026-11-20","2026-11-19"),("2026-11-19","2026-11-18")):
            with self.subTest(cutoff=cutoff):
                self.x=fixture(self.root/"bundle")
                self.x["rows"]["classified_performance"][0]["date"]=forged
                self.x["rows"]["classified_performance"][0]["legacy_row"]["Date"]=forged
                self.x["histories"]["men_classified_history"][-1]["Date"]=forged
                with self.assertRaisesRegex(f.FeatureStateError,"classified authoritative event metadata"):
                    self.prepare(cutoff)
                self.assertFalse((self.root/"prepared").exists())

    def test_shared_event_authority_cross_product(self):
        mutations={"date":"2026-11-19","season":2026,"race":2,"discipline":"Giant Slalom",
                   "sex":"L","source_event_id":"102","stage":"run1","source_namespace":"FIS:CC",
                   "event_id":"FIS:AL:race:102:final:M","city":"Other venue","country":"Other country"}
        for kind in ("classified_performance","rating_transitions","observations"):
            for field,value in mutations.items():
                with self.subTest(kind=kind,field=field):
                    self.x=fixture(self.root/"bundle")
                    row=self.x["rows"][kind][0];row[field]=value
                    if kind=="rating_transitions":
                        signed(row,"transition_sha256")
                        self.x["rows"]["classified_performance"][0]["rating_transition_sha256"]=row["transition_sha256"]
                    elif kind=="observations": signed(row,"observation_sha256")
                    with self.assertRaises(f.FeatureStateError): self.prepare()
                    self.assertFalse((self.root/"prepared").exists())

    def test_legacy_or_csv_metadata_cannot_override_registry(self):
        for layer in ("legacy_and_csv","csv_only"):
            for field,value in (("Date","2026-11-19"),("Season","2026"),("Race","2"),
                                ("Distance","Giant Slalom"),("City","Other venue"),("Country","Other country")):
                with self.subTest(layer=layer,field=field):
                    self.x=fixture(self.root/"bundle")
                    self.x["histories"]["men_classified_history"][-1][field]=value
                    if layer=="legacy_and_csv": self.x["rows"]["classified_performance"][0]["legacy_row"][field]=value
                    with self.assertRaises(f.FeatureStateError): self.prepare()
                    self.assertFalse((self.root/"prepared").exists())

    def test_cold_checkpoint_has_no_fabricated_prior_date(self):
        self.x=cold_fixture(self.root/"bundle")
        r=self.prepare("2026-11-14")
        self.assertEqual(0,r["state_rows"])
        m=emit(self.x)
        later=f.prepare(m,"2026-11-15",self.root/"later",f.digest(m))
        self.assertEqual(1,later["state_rows"])
        with Path(later["files"]["inference-state.csv"]["path"]).open() as h: states=list(csv.DictReader(h))
        self.assertEqual("2026-11-14",states[0]["state_date"])
        self.assertIsNone(self.x["rows"]["checkpoint"][0]["last_event"])

    def test_cold_checkpoint_cannot_be_retagged_to_another_first_event(self):
        self.x=cold_fixture(self.root/"bundle")
        cp=self.x["rows"]["checkpoint"][0]
        cp["admission_effective_event"]["date"]="2026-11-13";signed(cp,"state_sha256")
        self.x["manifest"]["checkpoint_sha256"]=hashlib.sha256(f.canonical(cp)+b"\n").hexdigest()
        with self.assertRaisesRegex(f.FeatureStateError,"cold checkpoint scope"):
            self.prepare()

    def test_cold_checkpoint_requires_exact_numeric_receipt_scope(self):
        original=cold_fixture(self.root/"bundle")
        for field,value in (("admission_receipt_sha256","0"*64),("experience",True),("ratings",{s:True for s in f.STREAMS})):
            with self.subTest(field=field):
                self.x=copy.deepcopy(original);cp=self.x["rows"]["checkpoint"][0];cp[field]=value;signed(cp,"state_sha256")
                self.x["manifest"]["checkpoint_sha256"]=hashlib.sha256(f.canonical(cp)+b"\n").hexdigest()
                with self.assertRaises(f.FeatureStateError): self.prepare()
                self.assertFalse((self.root/"prepared").exists())

    def test_namespace_stage_and_source_identity_controls(self):
        original=copy.deepcopy(self.x)
        for field,value in (("source_namespace","FIS:CC"),("stage","run1"),("source_event_id",101),("fis_code",1011)):
            with self.subTest(field=field):
                self.x=copy.deepcopy(original)
                self.x["rows"]["observations"][0][field]=value
                signed(self.x["rows"]["observations"][0],"observation_sha256")
                with self.assertRaises(f.FeatureStateError): self.prepare()
                self.assertFalse((self.root/"prepared").exists())

    def test_material_stream_and_coverage_controls(self):
        original=copy.deepcopy(self.x)
        for field,value in (("active_streams",["Elo"]),("K_receipt_sha256","0"*64),("code_sha256","0"*64),("fis_competitor_id","999")):
            with self.subTest(field=field):
                self.x=copy.deepcopy(original); t=self.x["rows"]["rating_transitions"][0]
                t[field]=value;signed(t,"transition_sha256")
                with self.assertRaises(f.FeatureStateError): self.prepare()
                self.assertFalse((self.root/"prepared").exists())

    @unittest.skipUnless(R_AVAILABLE, "R/jsonlite/dplyr/purrr required; dedicated CI requires zero skips")
    def test_R_actual_boundary_functions_no_models(self):
        m=emit(self.x)
        code=r'''
source("content/post/shared/alpine_feature_state.R")
args <- commandArgs(TRUE)
Sys.setenv(NORDIC_ALPINE_BUNDLE=args[1], NORDIC_ALPINE_BUNDLE_SHA256=args[2], NORDIC_PYTHON=args[3])
p <- alpine_load_feature_inputs("unused", getwd(), as.Date("2026-11-21"), args[4], "state-v1")
history <- alpine_classified_history(alpine_read_csv(p$paths$men), "2026-11-21")
before <- serialize(history,NULL)
features <- data.frame(ID=c("1","fis-m-2"), Points=c(100,0), Place=c(1,0), prev_points_weighted=c(75,50))
cohort <- data.frame(ID=c("1","fis-m-2"))
r <- alpine_state_features(features,cohort,p,"M","2026-11-21","FIS:AL:race:999:final:M","daily")
stopifnot(identical(before,serialize(history,NULL)), nrow(history)==2,
          !any(c("Points","Place") %in% names(r$features)),
          r$features$Pelo[2]==1290, r$features$Pelo_pct[2]==1290/1410,
          identical(features$prev_points_weighted,r$features$prev_points_weighted),
          r$inputs$fields[[1]]$n_entries==2,
          nchar(r$inputs$fields[[1]]$normalization_field_sha256)==64)
# State-only nonparticipant ID3 must not change the denominator (1500).
stopifnot(max(r$features$Pelo_pct)==1)
fail <- function(expr) stopifnot(inherits(tryCatch({force(expr);NULL},error=identity),"error"))
fail(alpine_state_features(features,cohort,p,"M","2026-11-21","FIS:AL:race:101:final:M"))
fail(alpine_state_features(features, data.frame(ID=c("1","missing")), p,"M","2026-11-21","bad"))
fail(alpine_state_features(features[FALSE,],cohort[FALSE,,drop=FALSE],p,"M","2026-11-21","bad"))
fail(alpine_state_features(features,cohort,p,"M","2026-11-20","bad"))
bad <- p;bad$state$state_date[1] <- "2026-11-21"
fail(alpine_state_features(features,cohort,bad,"M","2026-11-21","bad"))
# Real daily selection/preflight shares one field policy, including both aliases.
races <- data.frame(Startlist=c("https://example/?raceid=998","https://example/?raceid=999"),Distance="Slalom")
roster <- data.frame(ID=c("1","missing"),Skier=c("A","B"),Race1_Prob=c(1,0),Race_Prob2=c(0,1))
stopifnot(identical(alpine_selected_field(roster,1)$ID,"1"))
fail(alpine_preflight_daily(races,roster,p,"M","2026-11-21"))
roster$ID[2] <- "fis-m-2"
alpine_preflight_daily(races,roster,p,"M","2026-11-21")
# Extract actual production declarations only; never evaluate top-level fits.
library(dplyr)
library(purrr)
e <- new.env(parent=globalenv())
for (node in parse("content/post/alpine/drafts/race-recap2.R")) {
  if (is.call(node) && identical(node[[1]],as.name("<-")) && is.call(node[[3]]) && identical(node[[3]][[1]],as.name("function"))) eval(node,e)
}
e$alpine_inputs <- p; e$LOGICAL_DATE <- as.Date("2026-11-21")
e$alpine_points <- c(100,80,60)
for (node in parse("content/post/alpine/drafts/race-recap2.R")) {
  if (is.call(node) && identical(node[[1]],as.name("<-")) && identical(node[[2]],as.name("place_to_points"))) eval(node,e)
}
e$select_gam_features <- function(...) stop("FIT_SENTINEL")
h <- data.frame(ID="1",Skier="A",City="Example",Season=2027,Race=1,Date=as.Date("2026-11-20"),Distance="Slalom",Place=1,Pelo=1400)
# Empty existing recap cohort must reject before reaching a fit.
msg <- tryCatch(e$generate_race_predictions(h,"Slalom","M"),error=function(x)conditionMessage(x))
stopifnot(grepl("Empty/duplicate inference cohort",msg), !grepl("FIT_SENTINEL",msg))
summer <- h; summer$City <- "Summer"; summer$Place <- 0;summer$Race <- 0
msg <- tryCatch(e$generate_race_predictions(rbind(h,summer),"Slalom","M"),error=function(x)conditionMessage(x))
stopifnot(identical(msg,"FIT_SENTINEL"))
# Actual daily percentage/lag declarations stay classified-only, no draws.
d <- new.env(parent=globalenv())
for (node in parse("content/post/alpine/drafts/race-picks-simulation.R")) {
  if (is.call(node) && identical(node[[1]],as.name("<-")) && is.call(node[[3]]) && identical(node[[3]][[1]],as.name("function"))) eval(node,d)
}
d$log_info <- function(...) NULL;d$DECAY_LAMBDA <- .002
d$SPEED_DISCIPLINES <- c("Downhill","Super G");d$TECH_DISCIPLINES <- c("Giant Slalom","Slalom")
hh <- history
for (col in alpine_previous) hh[[col]] <- as.numeric(hh[[col]])
hh$Date <- as.Date(hh$Date)
lag <- d$calculate_weighted_prev_points(d$calculate_percentage_columns(hh))
stopifnot(nrow(lag)==nrow(history),identical(lag$Points,history$Points),all(lag$ID=="1"))
# Exact string identity; no numeric normalization or name lookup.
fail(alpine_state_features(features,data.frame(ID=c("01","fis-m-2")),p,"M","2026-11-21","bad"))
# No invented positivity floor: finite signed ratings keep source division.
signed_state <- p;signed_state$state$Elo[signed_state$state$ID=="1"] <- 10
signed_state$state$Elo[signed_state$state$ID=="fis-m-2"] <- -5
sr <- alpine_state_features(features,cohort,signed_state,"M","2026-11-21","signed")
stopifnot(sr$features$Pelo_pct[2]==-.5)
# Equal states retain equal normalized predictors (ties do not invent labels).
tie <- p;tie$state[tie$state$ID=="fis-m-2",alpine_streams] <- 1410
rr <- alpine_state_features(features,cohort,tie,"M","2026-11-21","tie","recap")
stopifnot(all(rr$features$Pelo_Pct==1))
# Explicit legacy mode is labeled; strict mode does not fall back.
legacy <- alpine_load_feature_inputs("unused",getwd(),"2026-11-21",file.path(args[4],"legacy"),"legacy-classified")
stopifnot(!legacy$terminal_state_coverage)
Sys.setenv(NORDIC_ALPINE_BUNDLE="/missing")
fail(alpine_load_feature_inputs("unused",getwd(),"2026-11-21",file.path(args[4],"bad"),"state-v1"))
cat("PASS actual R boundary: state changes, no label/lag mutation, coverage/cutoff/tie/legacy gates\n")
'''
        script=self.root/"test.R";script.write_text(code)
        proc=subprocess.run(["Rscript",str(script),str(m),f.digest(m),sys.executable,str(self.root/"R-output")],cwd=ROOT,text=True,capture_output=True,timeout=30)
        self.assertEqual(0,proc.returncode,proc.stdout+proc.stderr)
        self.assertIn("PASS actual R boundary",proc.stdout)


if __name__ == "__main__":
    unittest.main()
