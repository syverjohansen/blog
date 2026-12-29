import hashlib
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

try:
    from .alpine_identity_fixture import write_fixture
    from . import test_alpine_publication_candidate as publication_fixture
except ImportError:  # unittest discovery also loads top-level modules.
    from alpine_identity_fixture import write_fixture
    import test_alpine_publication_candidate as publication_fixture
from pipelines.alpine_prediction_quality import (
    validate_identity_report,
    IdentityQualityError,
)
from pipelines.alpine_publication_markdown import publication_markdown
from pipelines.alpine_publication_candidate import prepare_candidate
from pipelines.test_pipeline import PipelineCheckError


class IdentityQualityTests(unittest.TestCase):
    def test_v2_below_eighty_percent_keeps_original_field_and_prepares_publication(self):
        with tempfile.TemporaryDirectory() as t:
            root=Path(t);evidence=publication_fixture.AlpinePublicationCandidateTests().build_evidence(root)
            path=write_fixture(evidence['replay'].parent.parent,known_count=60,official_count=100,policy='omit-unresolved-v2')
            quality=validate_identity_report(path,'2026-11-21')
            event=quality['events'][0]
            self.assertEqual((event['official_athletes'],event['modeled_athletes'],event['unknown_omissions']),(100,60,40))
            self.assertIsNone(quality['minimum_history_match_rate'])
            self.assertEqual(quality['probability_scope'],'conditional_on_identified_pool')
            manifest=json.loads(evidence['manifest'].read_text());manifest['quality_results']['prediction_identity']=quality
            output=evidence['site_data']/'alpine/drafts/race-picks/20261121/ladies_position_probabilities.json'
            document=json.loads(output.read_text());document['rows']=[[f'Athlete {i}',str(i),'NOR','L',100,100/60,300/60,500/60,1000/60,3000/60] for i in range(1,61)]
            output.write_text(json.dumps(document));manifest['outputs'][0].update(rows=60,sha256=hashlib.sha256(output.read_bytes()).hexdigest());evidence['manifest'].write_text(json.dumps(manifest))
            prepare_candidate(manifest_path=evidence['manifest'],replay_report_path=evidence['replay'],actual_results_path=evidence['actual'],site_data_root=evidence['site_data'],repository_root=root/'repository',report_path=root/'prepared.json',evaluation_date=__import__('datetime').date(2026,11,17),prediction_identity_report_path=path)
            rendered=(root/'repository/race-picks/fragments/20261121/alpine.md').read_text()
            self.assertIn('60 of 100 official-source athletes',rendered);self.assertIn('conditional on the identified pool',rendered);self.assertIn('unknown probabilities',rendered)

    def test_v2_empty_or_corrupt_source_counts_and_queue_still_block(self):
        for mode in ('empty','source','missing-source','counts','queue'):
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as t:
                root=Path(t);path=write_fixture(root,known_count=0 if mode=='empty' else 60,official_count=100,policy='omit-unresolved-v2')
                if mode=='source':(root/'reports/sources/L-999.html').write_text('corrupt')
                if mode=='missing-source':(root/'reports/sources/L-999.html').unlink()
                if mode=='queue':(root/'reports/unresolved_identities.csv').write_text('sex\n')
                if mode=='counts':
                    report=json.loads(path.read_text());report['events'][0]['athletes']=60;path.write_text(json.dumps(report))
                    replay=json.loads((root/'reports/replay.json').read_text());replay['prediction_identity_report_sha256']=hashlib.sha256(path.read_bytes()).hexdigest();(root/'reports/replay.json').write_text(json.dumps(replay))
                with self.assertRaises(IdentityQualityError):validate_identity_report(path,'2026-11-21')

    def test_saved_v1_metadata_and_coverage_contract_not_retagged(self):
        with tempfile.TemporaryDirectory() as t:
            path=write_fixture(Path(t));quality=validate_identity_report(path,'2026-11-21')
            self.assertEqual(quality['minimum_history_match_rate'],0.8)
        with tempfile.TemporaryDirectory() as t:
            path=write_fixture(Path(t),known_count=60,official_count=100)
            with self.assertRaisesRegex(IdentityQualityError,'legacy v1 coverage'):validate_identity_report(path,'2026-11-21')

    def test_partial_pool_explicit_and_no_out_zero(self):
        with tempfile.TemporaryDirectory() as t:
            path = write_fixture(Path(t))
            quality = validate_identity_report(path, "2026-11-21")
            self.assertEqual(0.8, 4 / quality["events"][0]["official_athletes"])
            text = publication_markdown(
                __import__("datetime").date(2026, 11, 21), ["ladies"], quality
            ).decode()
            self.assertIn("4 of 5 official-source athletes", text)
            self.assertIn("conditional on the identified pool", text)
            self.assertIn("unknown probabilities", text)

    def test_record_source_schedule_pool_and_omission_tampering_block(self):
        for mutation in (
            "source",
            "missing-source",
            "missing-report",
            "date",
            "code",
            "omission",
            "denominator",
            "pool",
            "csv-native",
            "context",
            "collision",
            "queue",
        ):
            with self.subTest(mutation=mutation), tempfile.TemporaryDirectory() as t:
                root = Path(t)
                path = write_fixture(root)
                report = json.loads(path.read_text())
                event = report["events"][0]
                if mutation == "source":
                    (root / "reports/sources/L-999.html").write_text("corrupt")
                elif mutation == "missing-source":
                    (root / "reports/sources/L-999.html").unlink()
                elif mutation == "missing-report":
                    path.unlink()
                elif mutation == "date":
                    report["logical_date"] = "2026-11-22"
                elif mutation == "code":
                    event["source_participants"][0]["FisCode"] = "9999"
                elif mutation == "omission":
                    event["omitted_identities"][0]["fis_competitor_id"] = "999"
                elif mutation == "denominator":
                    event["athletes"] = 4
                elif mutation == "pool":
                    event["modeled_ids"] = ["1", "2", "3", "5"]
                elif mutation == "csv-native":
                    p = root / "startlist_races_ladies.csv"
                    p.write_text(p.read_text().replace("101", "999"))
                elif mutation == "context":
                    event["schedule_context"]["City"] = "Other"
                elif mutation == "queue":
                    queue = root / "reports/unresolved_identities.csv"
                    queue.write_text(queue.read_text().splitlines()[0] + "\n")
                elif mutation == "collision":
                    event["source_participants"][1]["canonical_id"] = "1"
                if mutation != "missing-report":
                    path.write_text(json.dumps(report))
                    rp = root / "reports/replay.json"
                    r = json.loads(rp.read_text())
                    r["prediction_identity_report_sha256"] = hashlib.sha256(
                        path.read_bytes()
                    ).hexdigest()
                    rp.write_text(json.dumps(r))
                with self.assertRaises((IdentityQualityError, KeyError)):
                    validate_identity_report(path, "2026-11-21")

    def test_publication_bound_to_receipt_and_forecast_membership(self):
        for bad in (None, "output", "manifest", "missing"):
            with self.subTest(bad=bad), tempfile.TemporaryDirectory() as t:
                root = Path(t)
                evidence = publication_fixture.AlpinePublicationCandidateTests().build_evidence(
                    root
                )
                args = dict(
                    manifest_path=evidence["manifest"],
                    replay_report_path=evidence["replay"],
                    actual_results_path=evidence["actual"],
                    site_data_root=evidence["site_data"],
                    repository_root=root / "repository",
                    report_path=root / "report.json",
                    evaluation_date=__import__("datetime").date(2026, 11, 17),
                )
                path = write_fixture(args["replay_report_path"].parent.parent)
                quality = validate_identity_report(path, "2026-11-21")
                manifest = json.loads(args["manifest_path"].read_text())
                manifest["quality_results"]["prediction_identity"] = quality
                output = (
                    args["site_data_root"]
                    / "alpine/drafts/race-picks/20261121/ladies_position_probabilities.json"
                )
                doc = json.loads(output.read_text())
                doc["rows"] = [
                    ["Skier", str(i), "NOR", "L", 100, 25, 75, 100, 100, 100]
                    for i in (1, 2, 3, 4)
                ]
                if bad == "output":
                    doc["rows"][3][1] = "5"
                output.write_text(json.dumps(doc))
                manifest["outputs"][0].update(
                    rows=4, sha256=hashlib.sha256(output.read_bytes()).hexdigest()
                )
                if bad == "manifest":
                    manifest["quality_results"]["prediction_identity"][
                        "report_sha256"
                    ] = "0" * 64
                args["manifest_path"].write_text(json.dumps(manifest))
                args["prediction_identity_report_path"] = path
                if bad == "missing":
                    args["prediction_identity_report_path"] = None
                if bad:
                    with self.assertRaises((PipelineCheckError, IdentityQualityError)):
                        prepare_candidate(**args)
                    self.assertFalse((args["repository_root"] / "race-picks").exists())
                else:
                    prepare_candidate(**args)
                    self.assertIn(
                        "4 of 5",
                        (
                            args["repository_root"]
                            / "race-picks/fragments/20261121/alpine.md"
                        ).read_text(),
                    )

    def test_notification_collection_survives_prediction_failure_without_send(self):
        spec = importlib.util.spec_from_file_location(
            "daily_results_digest", Path(".github/scripts/daily_results_digest.py")
        )
        module = importlib.util.module_from_spec(spec)
        import sys

        sys.path.insert(0, str(Path(".github/scripts").resolve()))
        try:
            spec.loader.exec_module(module)
            with tempfile.TemporaryDirectory() as t:
                root = Path(t)
                write_fixture(root)
                result = module.collect([root])
                self.assertIn("Athlete 5", str(result))
        finally:
            sys.path.pop(0)

    def test_failed_prediction_still_builds_queue_and_calls_mock_notification(self):
        spec = importlib.util.spec_from_file_location("daily_results_digest", Path(".github/scripts/daily_results_digest.py"))
        module = importlib.util.module_from_spec(spec)
        import sys
        with tempfile.TemporaryDirectory() as t:
            root = Path(t); write_fixture(root / "acquisition")
            with patch.object(sys, "path", [str(Path(".github/scripts").resolve()), *sys.path]):
                spec.loader.exec_module(module)
            with patch.object(sys, "argv", ["digest", "--sport", "alpine", "--as-of", "2026-11-21",
                                            "--status", "failure", "--phase", "predictions",
                                            "--expected-evidence", str(root / "acquisition/reports/prediction-identity-report.json"),
                                            "--root", str(root / "acquisition"),
                                            "--output", str(root / "digest"), "--sync-issues", "--send"]), \
                 patch.dict("os.environ", {"GITHUB_REPOSITORY": "fixture/repo", "GITHUB_RUN_ID": "1",
                                           "FANTASYXC_EMAIL_ADDRESS": "fixture@example.invalid",
                                           "FANTASYXC_SMTP_PASSWORD": "synthetic"}), \
                 patch.object(module, "sync_issues", return_value=[]) as queue, \
                 patch.object(module, "send_digest") as email:
                module.main()
                queue.assert_called_once(); email.assert_called_once()
            text = (root / "digest/digest.txt").read_text()
            self.assertIn("failure", text); self.assertIn("Athlete 5", text)
            self.assertTrue((root / "digest/identity-review.json").is_file())

    def test_workflow_always_notifies_and_production_requires_report(self):
        text = Path(".github/workflows/alpine-production-shadow.yml").read_text()
        block = text.split(
            "- name: Retain identity review queue and notify independently"
        )[1].split("- name: Enforce")[0]
        self.assertIn("if: always()", block)
        self.assertIn("--sync-issues --send", block)
        self.assertIn("--phase predictions", block)
        self.assertIn("/acquisition/reports/prediction-identity-report.json", block)
        self.assertIn("--prediction-identity-report", text)
