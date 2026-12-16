"""Daily field proof/publication only; no model or production input reads."""
import copy
import hashlib
import json
import os
import subprocess
import sys
import tempfile
import unittest
from datetime import date
from pathlib import Path
from unittest.mock import patch

from xc_daily_field_fixtures import field_fixture
from test_cross_country_individual_publication import _write_prediction
from pipelines.cross_country_daily_field import verify_field, DailyFieldEvidenceError
from pipelines.cross_country_individual_publication import (
    render_post, IndividualEvent, IndividualPublicationError, prepare_field_scope, main,
)
from pipelines.model_run_evidence import begin

DAY=date(2026,12,5)


class XCDailyFieldTests(unittest.TestCase):
    def setUp(self):
        temporary=tempfile.TemporaryDirectory();self.addCleanup(temporary.cleanup);self.root=Path(temporary.name)
        self.report=field_fixture(self.root/"proof",DAY)
        self.json=self.root/"json";self.json.mkdir()
        _write_prediction(self.json/"men_position_probabilities.json")
        self.events=(IndividualEvent("men","Sprint","C"),)
    def test_one_unknown_still_renders_visible_conditional_field_warning(self):
        proof=verify_field(self.report,DAY)
        self.assertEqual(proof["candidate_ids"],{"men":{"123"}})
        rendered=render_post(DAY,self.events,self.json,field_report=self.report)
        self.assertIn("1 of 2",rendered);self.assertIn("Unknown Athlete",rendered)
        self.assertIn("unknown predictions",rendered);self.assertIn("does not mean OUT or zero",rendered)
    def test_corrupt_source_missing_sidecar_and_forged_denominator_reject(self):
        original=self.report.read_bytes(); document=json.loads(original)
        cases=("source","sidecar","denominator","omitted_known","candidate_id")
        for mode in cases:
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as directory:
                report=field_fixture(Path(directory)/"proof",DAY); body=json.loads(report.read_text())
                if mode=="source":(report.parent/body["events"][0]["source"]["file"]).write_bytes(b"corrupt")
                elif mode=="sidecar":(report.parent/"unresolved_identities.csv").unlink()
                elif mode=="denominator":body["events"][0].update(official_rows=100,omitted_rows=99,coverage_ratio=.01)
                elif mode=="omitted_known":body["events"][0]["omitted_identities"][0].update(fis_competitor_id="1",fis_name="Example Skier")
                else:
                    descriptor=body["candidates"]["men"];path=report.parent/descriptor["file"]
                    data=path.read_bytes().replace(b"123,",b"999,");path.write_bytes(data)
                    descriptor.update(bytes=len(data),sha256=hashlib.sha256(data).hexdigest())
                report.write_text(json.dumps(body))
                with self.assertRaises((DailyFieldEvidenceError,ValueError,FileNotFoundError)):verify_field(report,DAY)
    def test_wrong_output_ids_empty_and_nonfinite_output_reject(self):
        path=self.json/"men_position_probabilities.json"; original=path.read_text()
        for mode in ("unknown","empty","nan","wrong_label"):
            with self.subTest(mode=mode):
                body=json.loads(original)
                if mode=="unknown":body["rows"][0][1]=999
                elif mode=="empty":body["rows"]=[]
                elif mode=="wrong_label":body["rows"][0][0]="A different person"
                else:body["rows"][0][3]=float("nan")
                path.write_text(json.dumps(body))
                with self.assertRaises(IndividualPublicationError):render_post(DAY,self.events,self.json,field_report=self.report)
        path.write_text(original)
    def test_pre_model_scope_preserves_original_plan(self):
        evidence=self.root/"evidence"; schedule=self.report.parent/"model-schedule.csv"
        begin(evidence,self.report.parent/"official-schedule.csv",DAY.isoformat(),"fixture")
        before={p.name:p.read_bytes() for p in evidence.iterdir() if p.is_file()}
        # The fixture proof candidate is also the actual synthetic model input here.
        data=self.report.parent/"candidates"
        selected=prepare_field_scope(field_report=self.report,schedule=schedule,data_root=data,logical_date=DAY,evidence_root=evidence,run_id="fixture")
        self.assertEqual(selected,evidence)
        self.assertTrue(all((evidence/name).read_bytes()==value for name,value in before.items()))
        self.assertEqual(json.loads((evidence/"field-scope.json").read_text())["omitted_event_ids"],[])
        with self.assertRaisesRegex(IndividualPublicationError,"already sealed"):
            prepare_field_scope(field_report=self.report,schedule=schedule,data_root=data,logical_date=DAY,evidence_root=evidence,run_id="fixture")
    def test_early_detect_remains_standalone_stdlib_only(self):
        source=Path(__file__).resolve().parents[1]/"pipelines/cross_country_individual_publication.py"
        result=subprocess.run([sys.executable,"-I","-S","-B",str(source),"detect","--schedule",str(self.report.parent/"official-schedule.csv"),"--logical-date",DAY.isoformat()],capture_output=True,text=True,env={"PATH":os.environ["PATH"]})
        self.assertEqual(result.returncode,0,result.stderr)
        self.assertTrue(json.loads(result.stdout)["has_individual_event"]=="true")
    def test_actual_build_cli_copies_the_consumed_valid_output_snapshot(self):
        data=self.json/"men_position_probabilities.json";original=data.read_bytes();read=Path.read_bytes;reads=[]
        def consume(path):
            value=read(path)
            if path.resolve()==data.resolve():reads.append(path);path.write_bytes(b"changed after consumed snapshot")
            return value
        public=self.root/"public";post=self.root/"post.md"
        args=["publication","build","--schedule",str(self.report.parent/"model-schedule.csv"),"--logical-date",DAY.isoformat(),
              "--data-root",str(self.json),"--public-data-root",str(public),"--model-data-root",str(self.report.parent/"candidates"),
              "--field-report",str(self.report),"--output",str(post)]
        with patch("sys.argv",args),patch.object(Path,"read_bytes",consume):self.assertEqual(main(),0)
        self.assertEqual(len(reads),1)
        self.assertEqual((public/data.name).read_bytes(),original)
        self.assertIn("Unknown Athlete",post.read_text())
        self.assertTrue((self.report.parent/"publication-report.json").is_file())
    def test_workflow_uses_daily_only_route_and_independent_notifier(self):
        source=(Path(__file__).resolve().parents[1]/".github/workflows/cross-country-individual-predictions.yml").read_text()
        self.assertIn("python3 cross_country_daily_startlists.py",source)
        self.assertNotIn("run: python3 startlist-scrape-races.py",source)
        hook=source.split("- name: Notify daily athlete identity reviews independently",1)[1].split("- name:",1)[0]
        self.assertIn("if: always()",hook);self.assertIn("continue-on-error: true",hook)
        self.assertIn("--sync-issues --send",hook);self.assertIn("--expected-evidence",hook)
        self.assertIn("--field-report",source);self.assertIn("--model-data-root",source)
        self.assertIn('evidence_root="$NORDIC_MODEL_EVIDENCE_ROOT"',source)

    def test_disjoint_events_require_exact_event_outputs_not_gender_union(self):
        import csv,io
        report=field_fixture(self.root/'two',DAY,unknown=False)
        d=json.loads(report.read_text());first=d['events'][0];second=copy.deepcopy(first)
        second.update(index=2,race_id='2',model_sheet='Men Race 2')
        second['schedule'].update(Race='2',Startlist=second['schedule']['Startlist'].replace('raceid=1','raceid=2'))
        def retain(name,data):
            path=report.parent/name;path.parent.mkdir(parents=True,exist_ok=True);path.write_bytes(data)
            return dict(file=name,bytes=len(data),sha256=hashlib.sha256(data).hexdigest())
        def table(rows,fields):
            out=io.StringIO(newline='');w=csv.DictWriter(out,fieldnames=fields);w.writeheader();w.writerows(rows);return out.getvalue().encode()
        second['source']=retain('sources/2-2.html',(report.parent/first['source']['file']).read_bytes().replace(b'competitorid=1',b'competitorid=3').replace(b'10001',b'10003').replace(b'Example Skier',b'Another Skier'))
        second['mapping']=retain('mappings/2-2.csv',(report.parent/first['mapping']['file']).read_bytes().replace(b'1,10001,Example Skier',b'3,10003,Another Skier').replace(b',123,Example Skier,',b',456,Another Skier,'))
        d['events']=[first,second]
        races=table([first['schedule'],second['schedule']],list(first['schedule']))
        d['official_schedule']=retain('official-schedule.csv',races);d['model_schedule']=retain('model-schedule.csv',races)
        d['candidates']['men']=retain('candidates/startlist_races_men.csv',table([
            dict(ID='123',Skier='Example Skier',Nation='Norway',In_FIS_List='True',Race1_Prob=1,Race2_Prob=0),
            dict(ID='456',Skier='Another Skier',Nation='Norway',In_FIS_List='True',Race1_Prob=0,Race2_Prob=1)],['ID','Skier','Nation','In_FIS_List','Race1_Prob','Race2_Prob']))
        report.write_text(json.dumps(d));proof=verify_field(report,DAY)
        self.assertEqual(proof['event_candidate_ids'],{'Men Race 1':{'123'},'Men Race 2':{'456'}})
        out=self.root/'two-json';out.mkdir()
        for i,(name,aid) in enumerate((('Example Skier',123),('Another Skier',456)),1):
            (out/f'men_position_probabilities_{i}.json').write_text(json.dumps(dict(sheet_name=f'Men Race {i}',headers=['Skier','ID','Nation','Win','Podium'],rows=[[name,aid,'Norway',50,100]])))
        render_post(DAY,self.events,out,field_report=report)
        path=out/'men_position_probabilities_1.json';body=json.loads(path.read_text());body['rows'].append(['Another Skier',456,'Norway',50,100]);path.write_text(json.dumps(body))
        with self.assertRaisesRegex(IndividualPublicationError,'exact event candidate pool'):render_post(DAY,self.events,out,field_report=report)

    def test_same_ID_race_metadata_change_cannot_replace_original_intent(self):
        evidence=self.root/'original-evidence';begin(evidence,self.report.parent/'official-schedule.csv',DAY.isoformat(),'fixture')
        before={p.name:p.read_bytes() for p in evidence.iterdir()}
        d=json.loads(self.report.read_text());d['events'][0]['schedule']['Distance']='10'
        for spec in (d['official_schedule'],d['model_schedule']):
            path=self.report.parent/spec['file'];data=path.read_bytes().replace(b',Sprint,',b',10,');path.write_bytes(data);spec.update(bytes=len(data),sha256=hashlib.sha256(data).hexdigest())
        self.report.write_text(json.dumps(d))
        with self.assertRaisesRegex(IndividualPublicationError,'original intent plan differs'):
            prepare_field_scope(field_report=self.report,schedule=self.report.parent/'model-schedule.csv',data_root=self.report.parent/'candidates',logical_date=DAY,evidence_root=evidence,run_id='fixture')
        self.assertFalse((evidence/'usable-pool').exists());self.assertTrue(all((evidence/k).read_bytes()==v for k,v in before.items()))

    def test_actual_R_declaration_filters_event_members_before_evidence(self):
        import shutil
        executable=shutil.which('Rscript')
        if executable is None:self.skipTest('Rscript unavailable; separate owned base-R receipt required')
        source=Path(__file__).resolve().parents[1]/'content/post/cross-country/drafts/race-picks-simulation.R'
        control=self.root/'actual-declaration.R'
        control.write_text('''args<-commandArgs(TRUE); expr<-parse(args[[1]]); definitions<-Filter(function(e)is.call(e)&&identical(e[[1]],as.name("<-"))&&identical(e[[2]],as.name("nn_daily_event_field")),as.list(expr));stopifnot(length(definitions)==1L);eval(definitions[[1]])
Sys.setenv(NORDIC_DAILY_STRICT_FIELD="true")
pool<-data.frame(ID=c(1,2),Race1_Prob=c(1,0),Race2_Prob=c(0,1))
sex<-c("L","M","L","M")
for(i in seq_along(sex)){n<-sum(sex[seq_len(i)]==sex[[i]]);stopifnot(identical(nn_daily_event_field(pool,n)$ID,as.numeric(n)))}
for(v in c(.5,NA,Inf,2)){bad<-pool;bad$Race1_Prob[[1]]<-v;stopifnot(inherits(try(nn_daily_event_field(bad,1),silent=TRUE),"try-error"))}
bad<-pool;bad$Race1_Prob<-0;stopifnot(inherits(try(nn_daily_event_field(bad,1),silent=TRUE),"try-error"))
Sys.unsetenv("NORDIC_DAILY_STRICT_FIELD");stopifnot(identical(nn_daily_event_field(pool,999),pool))
''')
        result=subprocess.run([executable,'--vanilla',str(control),str(source)],capture_output=True,text=True)
        self.assertEqual(result.returncode,0,result.stdout+result.stderr)
        text=source.read_text();at=text.index('startlist <- nn_daily_event_field(startlist, daily_event_number)')
        self.assertGreater(text.index('nn_evidence_begin_event(',at),at)
