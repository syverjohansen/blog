from __future__ import annotations

import unittest
import json
import tempfile
import textwrap
import os
from unittest.mock import patch
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = ROOT / ".github/workflows/nordic-combined-site-data-update.yml"


class NordicCombinedSiteDataWorkflowTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.text = WORKFLOW.read_text(encoding="utf-8")

    def test_is_explicitly_dispatched_and_has_manual_recovery(self) -> None:
        self.assertIn("workflow_dispatch:", self.text)
        self.assertNotIn("workflow_run:", self.text)

    def test_checkout_is_pinned_and_bounded_to_required_histories(self) -> None:
        self.assertIn("repos/syverjohansen/ski/commits/$SKI_REF", self.text)
        self.assertIn("ref: ${{ steps.ski.outputs.sha }}", self.text)
        for path in (
            "/elo/python/nordic-combined/polars/relay/excel365/men_chrono.csv",
            "/elo/python/nordic-combined/polars/relay/excel365/ladies_chrono.csv",
            "/ranks/nordic-combined/excel365/men_scrape_update.csv",
            "/ranks/nordic-combined/excel365/ladies_scrape_update.csv",
        ):
            self.assertIn(path, self.text)
        self.assertNotIn("/elo/python/alpine/", self.text)
        self.assertNotIn("/elo/python/ski/polars/", self.text)

    def test_generation_is_isolated_then_validated(self) -> None:
        generation = self.text.index("python3 -m pipelines.nordic_combined_site_data")
        contract = self.text.index("name: Validate candidate contract")
        materialization = self.text.index(
            "name: Materialize candidate into owned site root"
        )
        tests = self.text.index("python3 -m unittest discover")
        render = self.text.index("python3 -m pipelines.sport_site_smoke")
        publication = self.text.index("git push origin HEAD:main")
        self.assertLess(generation, contract)
        self.assertLess(contract, materialization)
        self.assertLess(materialization, tests)
        self.assertLess(tests, render)
        self.assertLess(render, publication)
        self.assertIn("$RUNNER_TEMP/nordic-combined-site-candidate", self.text)
        self.assertIn("--sport nordic-combined", self.text)

    def test_current_season_is_regenerated_without_deleting_history(self) -> None:
        self.assertIn('rm -rf "$artifact_root/M/$SEASON"', self.text)
        self.assertIn('"$artifact_root/L/$SEASON"', self.text)
        self.assertNotIn("rsync --delete", self.text)
        self.assertIn('rsync -a "$CANDIDATE_ROOT/" "$artifact_root/"', self.text)

    def test_publication_is_strictly_bounded_to_owned_root(self) -> None:
        root = "static/python/nordic-combined/excel365"
        self.assertIn(f'artifact_root="{root}"', self.text)
        self.assertIn('git add -- "$artifact_root"', self.text)
        self.assertIn("git diff --cached --name-only", self.text)
        self.assertIn("Refusing to publish staged files outside", self.text)
        self.assertNotIn("git add .", self.text)
        self.assertNotIn("--force", self.text)

    def test_candidate_contract_allows_an_unstarted_sex_but_requires_active_race_zero(
        self,
    ):
        block = self.text.split("- name: Validate candidate contract", 1)[1].split(
            "- name: Materialize candidate", 1
        )[0]
        code = textwrap.dedent(
            block.split("python3 - <<'PY'\n", 1)[1].rsplit("\n          PY", 1)[0]
        )
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for sex in ("M", "L"):
                names = [
                    f"{sex}_{suffix}.json"
                    for suffix in (
                        "chrono_current",
                        "chrono_all_time",
                        "all_ids",
                        "skiers_lookup",
                        "athlete_history_updates",
                    )
                ]
                names += [
                    f"{sex}/{suffix}.json"
                    for suffix in ("seasons", "skier_info", "ranks", "skiers_0")
                ]
                names += [
                    f"{sex}/2027/summary.json",
                    f"head2head/{sex}_head2head_data.json",
                    f"head2head/{sex}_race_lookup.json",
                ]
                for name in names:
                    path = root / name
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_text("[]")
            (root / "M/2027/summary.json").write_text('[{"race_number": 0}]')
            (root / "M_chrono_current.json").write_text('[{"id": 1}]')
            (root / "M/2027/race_0.json").write_text("[]")
            with patch.dict(os.environ, CANDIDATE_ROOT=str(root), SEASON="2027"):
                exec(compile(code, str(WORKFLOW), "exec"), {})
                (root / "M/2027/race_0.json").unlink()
                with self.assertRaisesRegex(
                    SystemExit, "active M season is missing Race 0"
                ):
                    exec(compile(code, str(WORKFLOW), "exec"), {})
                (root / "M/2027/race_0.json").write_text("[]")
                (root / "L/2027/race_0.json").write_text("[]")
                with self.assertRaisesRegex(SystemExit, "inactive L season"):
                    exec(compile(code, str(WORKFLOW), "exec"), {})

    def test_publication_rebases_and_retains_evidence(self) -> None:
        self.assertIn("git pull --rebase origin main", self.text)
        self.assertIn("if: always()", self.text)
        self.assertIn("actions/upload-artifact@v4", self.text)
        self.assertIn("retention-days: 30", self.text)

    def test_generation_receives_rankings_and_deterministic_as_of(self) -> None:
        self.assertIn("--men-ranking-history", self.text)
        self.assertIn("--ladies-ranking-history", self.text)
        self.assertIn("--as-of", self.text)
        self.assertIn("date -u +%F", self.text)


if __name__ == "__main__":
    unittest.main()
