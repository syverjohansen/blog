import json
import tempfile
import unittest
from datetime import UTC, date, datetime
from pathlib import Path

from pipelines.race_picks_aggregation import (
    RacePicksAggregationError,
    build_combined_post,
    fragment_path,
    scheduled_sports,
)


LOGICAL_DATE = date(2026, 11, 27)


def schedules(root: Path, active: set[str]) -> Path:
    ski_root = root / "ski"
    paths = {
        "alpine": "elo/python/alpine/polars/excel365/races.csv",
        "cross-country": "elo/python/ski/polars/excel365/races.csv",
        "skijump": "elo/python/skijump/polars/excel365/races.csv",
        "nordic-combined": "elo/python/nordic-combined/polars/excel365/races.csv",
        "biathlon": "elo/python/biathlon/polars/excel365/races.csv",
    }
    for sport, relative_path in paths.items():
        path = ski_root / relative_path
        path.parent.mkdir(parents=True, exist_ok=True)
        event_date = "11/27/2026" if sport in active else "11/28/2026"
        path.write_text(f"Date,City\n{event_date},Test City\n", encoding="utf-8")
    return ski_root


def fragment(
    root: Path,
    name: str,
    heading: str,
    sport: str,
    reference: str,
    *,
    rows: list[list[object]] | None = None,
) -> None:
    path = fragment_path(root, LOGICAL_DATE, name)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        "---\ntitle: Fragment\ndraft: false\n---\n\n"
        "*See [Race Picks Methodology](/post/methods/race-picks/) for details.*\n\n"
        f"## {heading}\n\n### Event\n\n"
        f'{{{{< {sport}/datatable "{reference}" >}}}}\n'
    )
    data = root / "data" / f"{reference}.json"
    data.parent.mkdir(parents=True, exist_ok=True)
    data.write_text(
        json.dumps(
            {
                "headers": ["Skier", "ID", "Nation", "Win", "Podium"],
                "rows": rows
                or [
                    ["Runner Up", 2, "NOR", 20.0, 60.0],
                    ["Predicted Winner", 1, "SWE", 42.5, 75.0],
                ],
            }
        )
    )


class RacePicksAggregationTest(unittest.TestCase):
    def test_scheduled_sports_are_derived_from_all_sport_schedules(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            ski_root = schedules(root, {"alpine", "cross-country", "biathlon"})

            expected = scheduled_sports(ski_root, LOGICAL_DATE)

            self.assertEqual(expected, ["alpine", "cross-country", "biathlon"])

    def test_publishes_available_sport_and_discloses_pending_sport(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            post = root / "content/post/race-picks/20261127.md"
            post.parent.mkdir(parents=True)
            post.write_text("existing post", encoding="utf-8")

            report = build_combined_post(
                root,
                LOGICAL_DATE,
                expected_sports=["cross-country", "biathlon"],
            )

            self.assertEqual(report["status"], "prepared")
            self.assertEqual(report["missing_sports"], ["cross-country"])
            self.assertEqual(report["coverage_status"], "partial")
            self.assertIn("Pending: Cross-country", post.read_text())
            self.assertIn("biathlon/picks", post.read_text())

            fragment(root, "cross-country-team", "Cross-Country", "cross-country", "cross-country/picks")
            updated = build_combined_post(root, LOGICAL_DATE, expected_sports=["cross-country", "biathlon"])
            self.assertEqual(updated["missing_sports"], [])
            self.assertEqual(updated["coverage_status"], "complete")
            self.assertNotIn("Pending:", post.read_text())
            self.assertIn("biathlon/picks", post.read_text())

    def test_no_ready_forecasts_preserves_existing_post(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            post = root / "content/post/race-picks/20261127.md"
            post.parent.mkdir(parents=True)
            post.write_text("existing post")
            report = build_combined_post(root, LOGICAL_DATE, expected_sports=["skijump"])
            self.assertEqual(report["status"], "waiting")
            self.assertEqual(post.read_text(), "existing post")

    def test_partial_publication_still_rejects_invalid_ready_data(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            (root / "data/biathlon/picks.json").write_text("{}")
            with self.assertRaises(RacePicksAggregationError):
                build_combined_post(root, LOGICAL_DATE, expected_sports=["biathlon", "skijump"])
            self.assertFalse((root / "content/post/race-picks/20261127.md").exists())

    def test_builds_once_every_scheduled_sport_has_a_fragment(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            fragment(
                root,
                "cross-country-individual",
                "Cross-Country",
                "cross-country",
                "cross-country/picks",
            )

            report = build_combined_post(
                root,
                LOGICAL_DATE,
                expected_sports=["cross-country", "biathlon"],
            )

            self.assertEqual(report["status"], "prepared")
            self.assertEqual(report["missing_sports"], [])

    def test_fragments_are_kept_outside_hugo_data_directory(self) -> None:
        root = Path("/repository")

        path = fragment_path(root, LOGICAL_DATE, "biathlon")

        self.assertEqual(
            path.relative_to(root),
            Path("race-picks/fragments/20261127/biathlon.md"),
        )

    def test_builds_one_ordered_post_and_removes_legacy_pages(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            fragment(root, "alpine", "Alpine", "alpine", "alpine/picks")
            fragment(
                root, "cross-country-individual", "Cross-Country",
                "cross-country", "cross-country/individual",
            )
            fragment(
                root, "cross-country-team", "Cross-Country",
                "cross-country", "cross-country/team",
            )
            legacy = root / "content/post/race-picks/biathlon-20261127.md"
            legacy.parent.mkdir(parents=True)
            legacy.write_text("legacy")

            report = build_combined_post(root, LOGICAL_DATE)
            post = root / report["post"]
            rendered = post.read_text()

            self.assertEqual(report["status"], "prepared")
            self.assertLess(rendered.index("## Alpine"), rendered.index("## Cross-Country"))
            self.assertLess(rendered.index("## Cross-Country"), rendered.index("## Biathlon"))
            self.assertEqual(rendered.count("## Cross-Country"), 1)
            self.assertEqual(rendered.count("Race Picks Methodology"), 1)
            self.assertIn("predicted_winners:", rendered)
            self.assertIn('winner: "Predicted Winner"', rendered)
            self.assertIn('description: "Predicted winners:', rendered)
            self.assertFalse(legacy.exists())

    def test_preview_winner_uses_highest_win_probability_not_row_order(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(
                root,
                "biathlon",
                "Biathlon",
                "biathlon",
                "biathlon/picks",
                rows=[
                    ["First Row", 1, "FRA", 11.0, 30.0],
                    ["Actual Favorite", 2, "NOR", 51.5, 80.0],
                ],
            )

            build_combined_post(root, LOGICAL_DATE)

            rendered = (root / "content/post/race-picks/20261127.md").read_text()
            self.assertIn('sport: "Biathlon"', rendered)
            self.assertIn('event: "Event"', rendered)
            self.assertIn('winner: "Actual Favorite"', rendered)
            self.assertIn('nation: "NOR"', rendered)
            self.assertIn("win_probability: 51.5", rendered)

    def test_preview_supports_team_tables_and_normalizes_probability(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/relay")
            data = root / "data/biathlon/relay.json"
            data.write_text(
                json.dumps(
                    {
                        "headers": ["Nation", "Participation", "Win", "Podium"],
                        "rows": [["FRA", 1, 0.612, 0.82], ["NOR", 1, 0.388, 0.74]],
                    }
                )
            )

            build_combined_post(root, LOGICAL_DATE)

            rendered = (root / "content/post/race-picks/20261127.md").read_text()
            self.assertIn('winner: "FRA"', rendered)
            self.assertIn('nation: ""', rendered)
            self.assertIn("win_probability: 61.2", rendered)

    def test_uses_generation_time_instead_of_future_race_time(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            generated = datetime(2026, 11, 26, 22, 15, 0, tzinfo=UTC)

            build_combined_post(root, LOGICAL_DATE, publication_time=generated)

            post = root / "content/post/race-picks/20261127.md"
            self.assertIn("date: 2026-11-26T22:15:00+00:00", post.read_text())

    def test_rerun_preserves_an_existing_visible_publication_time(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            fragment(root, "biathlon", "Biathlon", "biathlon", "biathlon/picks")
            initial = datetime(2026, 11, 26, 21, 0, 0, tzinfo=UTC)
            later = datetime(2026, 11, 26, 23, 0, 0, tzinfo=UTC)
            build_combined_post(root, LOGICAL_DATE, publication_time=initial)

            build_combined_post(root, LOGICAL_DATE, publication_time=later)

            post = root / "content/post/race-picks/20261127.md"
            self.assertIn("date: 2026-11-26T21:00:00+00:00", post.read_text())

    def test_fails_closed_for_missing_referenced_data(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            path = fragment_path(root, LOGICAL_DATE, "alpine")
            path.parent.mkdir(parents=True)
            path.write_text(
                "---\ntitle: Fragment\n---\n\n## Alpine\n\n"
                '{{< alpine/datatable "alpine/missing" >}}\n'
            )
            with self.assertRaisesRegex(RacePicksAggregationError, "missing"):
                build_combined_post(root, LOGICAL_DATE)

    def test_fails_closed_without_fragments(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            with self.assertRaisesRegex(RacePicksAggregationError, "no prediction"):
                build_combined_post(Path(directory), LOGICAL_DATE)


if __name__ == "__main__":
    unittest.main()
