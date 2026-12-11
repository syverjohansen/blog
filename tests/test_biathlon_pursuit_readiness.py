import csv
from datetime import date
from pathlib import Path
import tempfile
import unittest
from pipelines.biathlon_pursuit_readiness import classify_target, select_and_classify
from pipelines.biathlon_prediction_shadow import build_plan, BiathlonShadowError


class PursuitReadinessTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.schedule = self.root / "races.csv"
        self.rows = [dict(Date="12/11/2026", RaceType="Sprint", Sex="M"),
                     dict(Date="12/12/2026", RaceType="Pursuit", Sex="L"),
                     dict(Date="12/12/2026", RaceType="Pursuit", Sex="M")]
        with self.schedule.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=["Date", "RaceType", "Sex"])
            w.writeheader(); w.writerows(self.rows)

    def plan(self, requested="", today=date(2026, 12, 11)):
        return select_and_classify(self.schedule, requested=requested,
                                   today=today, repository_root=self.root)

    def test_manual_actual_schedule_pursuit_names_hold_both_sexes(self):
        r = self.plan("2026-12-12")
        self.assertEqual(r["status"], "unsupported_pursuit_starting_gaps")
        self.assertFalse(r["has_work"])
        self.assertEqual(len(r["unsupported_events"]), 2)
        self.assertEqual(r["publication"], {"status": "disabled"})

    def test_schedule_keeps_existing_first_unpublished_date_scope(self):
        first = self.plan(); self.assertEqual(first["logical_date"], "2026-12-11")
        q = self.root / "race-picks/fragments/20261211/biathlon.md"
        q.parent.mkdir(parents=True); q.write_text("accepted sprint")
        self.assertEqual(self.plan()["status"], "unsupported_pursuit_starting_gaps")

    def test_normalized_pursuit_labels_and_mixed_date_scope_do_not_escape(self):
        for label in ["Pursuit", " pursuit ", "PURSUIT", "\tPursuit\n"]:
            rows = [dict(self.rows[1], RaceType=label), dict(self.rows[2], RaceType="Sprint")]
            r = classify_target(rows, target=date(2026, 12, 12))
            self.assertFalse(r["has_work"])
            self.assertEqual(len(r["selected_events"]), 2)

    def test_non_pursuit_and_no_work_preserve_existing_behavior(self):
        self.assertTrue(self.plan("2026-12-11")["has_work"])
        self.assertEqual(self.plan(today=date(2027, 1, 1))["status"], "no_work")
        with self.assertRaises(ValueError): self.plan("2026-12-25")

    def test_shadow_entry_also_rejects_pursuit_before_model(self):
        with self.assertRaisesRegex(BiathlonShadowError, "unsupported_pursuit_starting_gaps"):
            build_plan(self.schedule, date(2026, 12, 12))
        self.assertEqual(build_plan(self.schedule, date(2026, 12, 11))["status"], "ready")

    def test_actual_workflow_guard_precedes_dependencies_and_acquisition(self):
        s = (Path(__file__).parents[1] / ".github/workflows/biathlon-predictions.yml").read_text()
        guard = s.index("Select one exact upcoming race date and certify model support")
        self.assertLess(guard, s.index("- name: Install validation dependencies"))
        self.assertLess(guard, s.index("- name: Acquire complete official IBU startlists"))
        self.assertIn("if: steps.target.outputs.has_work == 'true'", s)
        self.assertIn("if: needs.shadow.outputs.ready == 'true'", s)
        self.assertIn("steps.target.outcome == 'success'", s)
        self.assertNotIn("publish_predictions", s[s.index("- name: Select one exact"):s.index("- name: Set up Python")])

if __name__ == "__main__": unittest.main()
