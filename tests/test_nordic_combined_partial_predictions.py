"""Partial official-field publication without models, history or external services."""
import copy
import csv
import hashlib
import json
from datetime import date
from pathlib import Path

import unittest
import tempfile
from openpyxl import Workbook

from pipelines.nordic_combined_prediction_shadow import (
    CATEGORY_CONTRACTS, INDIVIDUAL_COLUMNS, PredictionShadowError,
    normalization_coverage, usable_category_counts, validate_normalized_startlists,
    validate_workbook,
)
from pipelines.nordic_combined_prediction_publication import prepare_publication

DAY = date(2026, 12, 5)


def partial_report():
    return {
        "schema_version": "nordicnumbers.nordic-combined-startlist-normalization/v2",
        "logical_date": DAY.isoformat(), "status": "ready_with_warnings",
        "prediction_eligible": True, "accepted_startlists_modified": False,
        "entrant_rows": 81, "mapped_rows": 80, "usable_rows": 80, "unresolved_identities": 1,
        "coverage": [{"sex": "M", "event_kind": "individual", "race": "1", "category": "men",
                      "official_rows": 81, "modeled_rows": 80, "omitted_rows": 1, "coverage_ratio": 80 / 81}],
        "omissions": [{"type": "unresolved_identity", "sex": "M", "event_kind": "individual", "race": "1",
                       "fis_competitor_id": "999", "fis_code": "999999", "fis_name": "UNKNOWN Athlete",
                       "prediction_status": "unknown", "omitted_from_prediction": True}],
    }


class NordicCombinedPartialPredictionTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)

    def test_eighty_of_eighty_one_passes_actual_saved_output_and_publication_boundaries(self):
        tmp_path = self.root
        root = tmp_path / "shadow"
        candidates = root / "normalized/candidates"
        candidates.mkdir(parents=True)
        candidate = candidates / "startlist_races_men.csv"
        with candidate.open("w", newline="") as handle:
            writer = csv.writer(handle)
            writer.writerow(["ID", "Skier", "Nation", "Race_Date", "Race1_Prob"])
            writer.writerows((i, f"Athlete {i}", "NOR", DAY.isoformat(), 1) for i in range(1, 81))
        report = partial_report()
        report["outputs"] = {"men": {"file": "candidates/" + candidate.name, "rows": 80,
                                      "sha256": hashlib.sha256(candidate.read_bytes()).hexdigest()}}
        from nc_source_evidence_fixtures import official_row, attach_sources, save_sources
        pairs = [official_row("men", 1, i, i, name=f"Athlete {i}") for i in range(1, 81)]
        pairs.append(official_row("men", 1, 999, None, name="UNKNOWN Athlete"))
        attach_sources(root / "normalized", report, pairs)
        norm = root / "normalized/report.json"
        norm.write_text(json.dumps(report))
        counts = {k: int(k == "men") for k in CATEGORY_CONTRACTS}
        inputs, identities = validate_normalized_startlists(report_path=norm, candidate_root=candidates,
                                                           logical_date=DAY, category_counts=counts)
        assert inputs[0]["rows"] == 80
        assert identities["men"] == [{str(i) for i in range(1, 81)}]
        run = root / "runs/fake-model"
        reports = run / "reports"
        reports.mkdir(parents=True)
        workbooks = run / "workbooks/20261205"
        workbooks.mkdir(parents=True)
        workbook = workbooks / "men_position_probabilities.xlsx"
        book = Workbook()
        sheet = book.active
        sheet.title = "Men Race 1"
        sheet.append(INDIVIDUAL_COLUMNS)
        for i in range(1, 81):
            sheet.append((f"Athlete {i}", i, "NOR", "M", 100, 1.25, 3.75, 6.25, 12.5, 37.5))
        book.save(workbook)
        verified = validate_workbook(workbook, category="men", count=1, expected_identities=identities["men"])
        (reports / "plan.json").write_text(json.dumps({"status": "ready_for_shadow_implementation",
                                                       "logical_date": DAY.isoformat(), "categories": counts, "events": [{"category": "men", "sex": "M",
                "race_type": "Individual", "city": "Predazzo", "country": "Italy", "distance": "10",
                "race": 1, "startlist": "https://www.fis-ski.com/DB/general/results.html?sectorcode=NK&raceid=1"}]}))
        shadow = {"startlist_source_evidence": save_sources(report, norm.parent, run), "schema_version": "nordicnumbers.nordic-combined-prediction-shadow/v1",
                  "logical_date": DAY.isoformat(), "status": "passed", "run_id": "fake-model",
                  "publication": {"status": "disabled"}, "startlist_source": "normalized_official_fis",
                  "startlist_normalization_report": {"sha256": hashlib.sha256(norm.read_bytes()).hexdigest()},
                  "field_coverage": report["coverage"], "identity_omissions": report["omissions"],
                  "plan": "reports/plan.json", "outputs": {"workbooks": [verified]}}
        source = reports / "shadow-report.json"
        source.write_text(json.dumps(shadow))
        published = prepare_publication(shadow_report_path=source, normalization_report_path=norm,
                                        workbook_root=workbooks, repository_root=tmp_path / "site",
                                        report_path=tmp_path / "publication.json", evaluation_date=DAY)
        assert published["publication"]["status"] == "ready"
        assert published["quality"]["official_startlists"] == "partial_with_omissions"
        assert published["artifacts"][0]["rows"] == 80
        text = (tmp_path / "site/race-picks/fragments/20261205/nordic-combined.md").read_text()
        assert "80 of 81" in text and "UNKNOWN Athlete" in text
        assert "conditional" in text and "does not mean OUT or zero" in text
        candidate.write_text(candidate.read_text() + "corruption\n")
        with self.assertRaisesRegex(PredictionShadowError, "checksum"):
            validate_normalized_startlists(report_path=norm, candidate_root=candidates, logical_date=DAY, category_counts=counts)


    def test_invalid_partial_evidence_is_not_a_readiness_pass(self):
        for mutation in ("empty", "bool", "denominator", "false_out", "no_omission", "status"):
            with self.subTest(mutation=mutation):
                report = partial_report()
                if mutation == "empty": report["usable_rows"] = 0
                elif mutation == "bool": report["coverage"][0]["official_rows"] = True
                elif mutation == "denominator": report["coverage"][0]["coverage_ratio"] = .8
                elif mutation == "false_out": report["omissions"][0]["prediction_status"] = "OUT"
                elif mutation == "no_omission": report["omissions"] = []
                elif mutation == "status": report["status"] = "ready"
                with self.assertRaises(PredictionShadowError): normalization_coverage(report)


    def test_all_omitted_event_does_not_blanket_block_other_usable_event(self):
        report = partial_report()
        event = copy.deepcopy(report["coverage"][0])
        event.update(category="ladies", sex="L", race="2", official_rows=1, modeled_rows=0, omitted_rows=1, coverage_ratio=0)
        report["coverage"].append(event)
        report["entrant_rows"] += 1
        omission = copy.deepcopy(report["omissions"][0]); omission.update(sex="L", race="2", fis_competitor_id="1000")
        report["omissions"].append(omission)
        scheduled = {k: int(k in {"men", "ladies"}) for k in CATEGORY_CONTRACTS}
        effective = usable_category_counts(report, scheduled)
        assert effective["men"] == 1 and effective["ladies"] == 0


    def test_shadow_omits_empty_category_but_runs_remaining_usable_events(self):
        tmp_path = self.root
        from test_nordic_combined_prediction_shadow import build_runtime, build_normalized_startlists, runner, CATEGORIES, DATE
        from pipelines.nordic_combined_prediction_shadow import run_shadow
        blog, ski = build_runtime(tmp_path)
        candidates, norm = build_normalized_startlists(tmp_path, ski)
        document = json.loads(norm.read_text())
        document["outputs"].pop("ladies")
        from nc_source_evidence_fixtures import attach_sources
        with (norm.parent / document["source_evidence"]["acquired"]["file"]).open() as handle:
            official = list(csv.DictReader(handle))
        with (norm.parent / document["source_evidence"]["mapped"]["file"]).open() as handle:
            mapped = list(csv.DictReader(handle))
        def key(row): return row["sex"], row["event_kind"], row["race"], row["fis_competitor_id"]
        by_key = {key(row): row for row in mapped}
        pairs = [(row, None if row["sex"] == "L" and row["event_kind"] == "individual" else by_key[key(row)]) for row in official]
        attach_sources(norm.parent, document, pairs)
        norm.write_text(json.dumps(document))
        accepted_schedule = ski / "elo/python/nordic-combined/polars/excel365/races.csv"
        before = accepted_schedule.read_bytes()
        report_path = run_shadow(blog_root=blog, ski_root=ski, output_root=tmp_path / "output",
                                 logical_date=DATE, run_id="partial-categories", n_simulations=1, random_seed=1,
                                 blog_commit="a" * 40, ski_commit="b" * 40, startlist_root=candidates,
                                 startlist_report=norm, command_runner=runner())
        saved = json.loads(report_path.read_text())
        assert saved["status"] == "passed"
        assert "ladies" not in saved["startlist_rows"]
        assert len(saved["outputs"]["workbooks"]) == 7
        assert accepted_schedule.read_bytes() == before


    def test_notification_hook_is_independent_of_normalization_and_model_success(self):
        workflow = (Path(__file__).resolve().parents[1] / ".github/workflows/nordic-combined-prediction-shadow.yml").read_text()
        hook = workflow.split("- name: Notify identity reviews independently of model success", 1)[1].split("- name:", 1)[0]
        assert "if: always() && steps.plan.outputs.has_work == 'true'" in hook
        assert "continue-on-error: true" in hook
        assert "--sync-issues --send" in hook and "--expected-evidence" in hook
        assert "steps.normalize_startlists.outcome" not in hook
        assert "issues: write" in workflow
        assert "--fail-on-unusable" in workflow
