import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from daily_results_digest import (
    collect,
    render,
    sync_issues,
    accepted_provisionals,
    exclude_automatic_aliases,
)


class DailyResultsDigestTests(unittest.TestCase):
    def test_collects_every_unresolved_and_provisional_identity(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "report.json").write_text(
                json.dumps(
                    {
                        "status": "blocked",
                        "review_required": [
                            {
                                "sex": "M",
                                "fis_code": "3270010",
                                "fis_name": "Thomas",
                                "status": "provisional_newcomer",
                            }
                        ],
                    }
                )
            )
            with (root / "unresolved_identities.csv").open("w") as handle:
                handle.write(
                    "event_sex,fis_code,fis_name,reason\nMixed,1234567,Unmatched,ambiguous\n"
                )
            with (root / "identity_map.csv").open("w") as handle:
                handle.write(
                    "sex,fis_code,fis_name,identity_match_method\nM,3270010,Thomas,newcomer_fis_identity\n"
                )
            reviews, reports, _ = collect([root])
            self.assertEqual(len(reviews), 2)
            self.assertEqual({r["fis_code"] for r in reviews}, {"3270010", "1234567"})
            self.assertEqual(reports[0]["status"], "blocked")

    def test_missing_evidence_is_not_reported_as_clean_match(self):
        _, reports, _ = collect([Path("/nonexistent/daily-results-evidence")])
        self.assertEqual(reports[0]["status"], "evidence_not_produced")
        text = render("biathlon", "2026-11-27", "failure", "run", [], reports, [])
        self.assertIn("failure", text)
        self.assertIn("evidence_not_produced", text)

    @patch("daily_results_digest.api")
    def test_closed_reviews_are_not_reopened_and_open_reviews_survive_noop(self, api):
        closed = {
            "number": 1,
            "state": "closed",
            "title": "Reviewed debut",
            "html_url": "closed",
            "body": "<!-- athlete-identity:cross-country/M/3270010 -->",
        }
        opened = {
            "number": 2,
            "state": "open",
            "title": "Still unmatched",
            "html_url": "open",
            "body": "<!-- athlete-identity:cross-country/L/3426626 -->",
        }
        api.side_effect = [[[{"name": "athlete-identity"}]], [[closed, opened]]]
        issues = sync_issues(
            "owner/repo",
            "cross-country",
            [{"sex": "M", "fis_code": "3270010"}],
            set(),
            "run",
        )
        self.assertEqual([r["number"] for r in issues], [2])
        self.assertEqual(api.call_count, 2)

    @patch("daily_results_digest.api")
    def test_reviewed_alias_closes_existing_issue(self, api):
        issue = {
            "number": 1,
            "state": "open",
            "body": "<!-- athlete-identity:cross-country/M/3270010 -->",
        }
        api.side_effect = [[[{"name": "athlete-identity"}]], [[issue]], {}]
        issues = sync_issues(
            "owner/repo", "cross-country", [], {("M", "3270010")}, "run"
        )
        self.assertEqual(issues, [])
        self.assertEqual(api.call_args.kwargs["payload"]["state"], "closed")

    def test_automatic_ibu_alias_does_not_silently_close_review(self):
        with tempfile.TemporaryDirectory() as directory:
            aliases = Path(directory) / "aliases.csv"
            aliases.write_text(
                "IBUId,ID,reason\nBTNEW,5551,automatic official IBU debut identity\nBTREVIEWED,42,verified name change\n"
            )
            matched = exclude_automatic_aliases(
                {("L", "BTNEW"), ("M", "BTREVIEWED")}, aliases
            )
            self.assertEqual(matched, {("M", "BTREVIEWED")})

    def test_existing_provisional_ids_remain_visible_after_noop(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "men_chrono.csv").write_text(
                "ID,Skier\n5553,Historical\n3270010,Thomas\n3999999,Debut\n"
            )
            alias = root / "aliases.csv"
            alias.write_text("sex,fis_code\nM,3270010\n")
            reviews, reviewed = accepted_provisionals(root, alias)
            self.assertEqual([r["fis_code"] for r in reviews], ["3999999"])
            self.assertIn(("M", "3270010"), reviewed)




class IdentityNotificationFailureTests(unittest.TestCase):
    @patch("daily_results_digest.api")
    def test_recurring_closed_unresolved_reopens_once(self, api):
        old = {"number": 9, "state": "closed", "html_url": "issue", "title": "old",
               "body": "<!-- athlete-identity:nordic-combined/L/101356 -->"}
        api.side_effect = [[[{"name": "athlete-identity"}]], [[old]], {}]
        issues = sync_issues("owner/repo", "nordic-combined", [{"sex": "L", "fis_code": "101356",
                             "status": "unresolved", "reason": "missing"}], set(), "new-run")
        self.assertEqual(issues[0]["state"], "open")
        self.assertIn("new-run", api.call_args.kwargs["payload"]["body"])

    def test_native_only_rows_do_not_collapse(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "unresolved_identities.csv").write_text(
                "event_sex,fis_competitor_id,fis_name\nL,1,One\nL,2,Two\n")
            self.assertEqual(len(collect([root])[0]), 2)

    def run_main(self, root, *, missing=False, broken=False):
        import daily_results_digest as digest
        import os
        from unittest.mock import patch
        report = root / "report.json"
        report.write_text("{" if broken else json.dumps({
            "schema_version": "nordicnumbers.nordic-combined-startlist-normalization/v2",
            "status": "ready_with_warnings", "unresolved_identities": 1,
            "omissions": [{"type": "unresolved_identity", "sex": "L", "event_kind": "individual", "race": "1",
                           "fis_competitor_id": "230226", "fis_code": "101356", "fis_name": "Unresolved"}]}))
        (root / "unresolved_identities.csv").write_text(
            "event_sex,fis_competitor_id,fis_code,fis_name,reason\nL,230226,101356,Unresolved,missing\n")
        out = root / "notification"
        argv = ["digest", "--sport", "nordic-combined", "--phase", "predictions", "--as-of", "2026-12-05",
                "--status", "failure", "--root", str(root), "--output", str(out), "--sync-issues", "--send",
                "--expected-evidence", str(root / "absent.json" if missing else report)]
        env = {"GITHUB_REPOSITORY": "owner/repo", "GITHUB_RUN_ID": "123", "FANTASYXC_EMAIL_ADDRESS": "fake",
               "FANTASYXC_SMTP_PASSWORD": "not-a-secret"}
        with patch("sys.argv", argv), patch.dict(os.environ, env), patch.object(digest, "sync_issues", return_value=[]) as queue, patch.object(digest, "send_digest", side_effect=RuntimeError("fake delivery failure")) as send:
            with self.assertRaises(RuntimeError): digest.main()
        status = json.loads((out / "notification-status.json").read_text())
        self.assertEqual(status["delivery"], "failed")
        self.assertFalse(status["complete"])
        self.assertEqual(send.call_count, 1)
        return status, queue.call_count, (out / "digest.txt").read_text()

    def test_upstream_failure_still_attempts_notification_and_records_delivery_failure(self):
        with tempfile.TemporaryDirectory() as directory:
            status, queues, text = self.run_main(Path(directory))
            self.assertEqual(status["collection"], "complete")
            self.assertEqual(queues, 1)
            self.assertIn("Unresolved", text)

    def test_missing_and_malformed_evidence_are_explicit_not_zero_match_success(self):
        for case in ("missing", "malformed"):
            with self.subTest(case=case), tempfile.TemporaryDirectory() as directory:
                status, queues, text = self.run_main(Path(directory), missing=case=="missing", broken=case=="malformed")
                self.assertEqual(status["collection"], "failed")
                self.assertEqual(queues, 0)
                self.assertIn("EVIDENCE INCOMPLETE", text)




class ExpectedIdentityEvidenceMainTests(unittest.TestCase):
    def test_main_reconciles_sidecar_and_event_identity_facts(self):
        import daily_results_digest as digest
        import os
        cases = ("valid", "missing_csv", "changed_native", "changed_name", "duplicates", "bool_count", "unknown_schema", "two_events", "duplicate_event", "zero_missing_csv", "zero_bad_header", "native_only")
        for case in cases:
            with self.subTest(case=case), tempfile.TemporaryDirectory() as directory:
                root = Path(directory); report = root / "report.json"; out = root / "notification"
                omission = dict(type="unresolved_identity", sex="L", event_kind="individual", race="1",
                                fis_competitor_id="230226", fis_code="101356", fis_name="Unresolved")
                document = dict(schema_version="nordicnumbers.nordic-combined-startlist-normalization/v2",
                                unresolved_identities=1, omissions=[omission])
                if case == "native_only": omission["fis_code"] = ""
                if case.startswith("zero_"): document.update(unresolved_identities=0, omissions=[])
                if case == "bool_count": document["unresolved_identities"] = True
                if case == "unknown_schema": document.pop("schema_version")
                if case in {"two_events", "duplicate_event"}:
                    document["omissions"].append(dict(omission, race="2" if case=="two_events" else "1"))
                report.write_text(json.dumps(document))
                native = "999" if case=="changed_native" else "230226"
                name = "Changed" if case=="changed_name" else "Unresolved"
                if case not in {"missing_csv", "zero_missing_csv"}:
                    code = "" if case == "native_only" else "101356"
                    rows = f"L,{native},{code},{name},missing\n"
                    if case == "duplicates": rows *= 2
                    (root / "unresolved_identities.csv").write_text("garbage\n" if case=="zero_bad_header" else "event_sex,fis_competitor_id,fis_code,fis_name,reason\n"+rows)
                argv = ["digest", "--sport", "nordic-combined", "--phase", "predictions", "--as-of", "2026-12-05",
                        "--status", "failure", "--root", str(root), "--expected-evidence", str(report), "--output", str(out), "--sync-issues", "--send"]
                env = {"GITHUB_REPOSITORY": "owner/repo", "GITHUB_RUN_ID": "123", "FANTASYXC_EMAIL_ADDRESS": "fake", "FANTASYXC_SMTP_PASSWORD": "fake"}
                positive = case in {"valid", "two_events", "native_only"}
                with patch("sys.argv", argv), patch.dict(os.environ, env), patch.object(digest, "sync_issues", return_value=[]) as queue, patch.object(digest, "send_digest") as send:
                    if positive: digest.main()
                    else:
                        with self.assertRaises(RuntimeError): digest.main()
                receipt = json.loads((out / "notification-status.json").read_text())
                self.assertEqual(receipt["collection"], "complete" if positive else "failed")
                self.assertEqual(receipt["complete"], positive)
                self.assertEqual(queue.call_count, int(positive))
                self.assertEqual(send.call_count, 1)




class XCDailyNotificationTests(unittest.TestCase):
    def test_actual_main_valid_sidecar_and_missing_or_changed_sidecar(self):
        import csv,io,os
        import daily_results_digest as digest
        for mode in ("valid","missing","changed","duplicate","wrong_schema"):
            with self.subTest(mode=mode),tempfile.TemporaryDirectory() as directory:
                root=Path(directory);report=root/"report.json";out=root/"notification"
                row=dict(sex="M",fis_competitor_id="2",fis_code="10002",fis_name="Unknown Athlete",fis_nation="NOR",
                         reason="No accepted identity",race_id="1",source_url="https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=1",
                         source_sha256="a"*64,candidate_identities=[],prediction_status="unknown",omitted_from_prediction=True)
                event=dict(sex="M",race_id="1",schedule={"Startlist":row["source_url"]},source={"sha256":"a"*64},omitted_identities=[row])
                body=dict(schema_version="nordicnumbers.cross-country-daily-field/v1",events=[event],review_rows=1)
                if mode=="wrong_schema":body["schema_version"]="unrelated"
                if mode=="duplicate":event["omitted_identities"].append(dict(row));body["review_rows"]=2
                report.write_text(json.dumps(body))
                fields=("sex","fis_competitor_id","fis_code","fis_name","fis_nation","reason","race_id","source_url","source_sha256","candidate_identities")
                if mode!="missing":
                    observed={k:json.dumps(v) if isinstance(v,list) else v for k,v in row.items() if k in fields}
                    if mode=="changed":observed["fis_competitor_id"]="999"
                    output=io.StringIO(newline="");writer=csv.DictWriter(output,fieldnames=fields);writer.writeheader();writer.writerow(observed)
                    if mode=="duplicate":writer.writerow(observed)
                    (root/"unresolved_identities.csv").write_text(output.getvalue())
                argv=["digest","--sport","cross-country","--phase","predictions","--as-of","2026-12-05","--status","failure",
                      "--root",str(root),"--expected-evidence",str(report),"--output",str(out),"--sync-issues","--send"]
                env={"GITHUB_REPOSITORY":"owner/repo","GITHUB_RUN_ID":"123","FANTASYXC_EMAIL_ADDRESS":"fake","FANTASYXC_SMTP_PASSWORD":"fake"}
                with patch("sys.argv",argv),patch.dict(os.environ,env),patch.object(digest,"sync_issues",return_value=[]) as queue,patch.object(digest,"send_digest") as send:
                    if mode=="valid":digest.main()
                    else:
                        with self.assertRaises(RuntimeError):digest.main()
                receipt=json.loads((out/"notification-status.json").read_text())
                self.assertEqual(receipt["collection"],"complete" if mode=="valid" else "failed")
                self.assertEqual(queue.call_count,int(mode=="valid"));self.assertEqual(send.call_count,1)


if __name__ == "__main__":
    unittest.main()
