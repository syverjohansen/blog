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
