"""Exact full-name/IOC comparisons on both synthetic and captured accepted schemas."""

from __future__ import annotations

import copy
import json
import unittest
from pathlib import Path

from pipelines.skijump_projected_teams import (
    ELO_FIELDS,
    _finite,
    nation_comparison,
    select_team_members,
)

FIXTURE = Path(__file__).parent / "fixtures/skijump_projected_teams/captured_pool.json"


class ProjectedNationTests(unittest.TestCase):
    def test_explicit_france_and_norway_representations_preserve_raw_values(self):
        for full, code in (("France", "FRA"), ("Norway", "NOR")):
            with self.subTest(nation=code):
                member = {
                    "canonical_athlete_id": "1",
                    "nation": code,
                    "canonical_nation": full,
                }
                rating = {"Nation": full}
                before = copy.deepcopy((member, rating))
                proof = nation_comparison(member, rating)
                self.assertEqual((member, rating), before)
                self.assertEqual(proof["source"]["raw"], code)
                self.assertEqual(proof["identity"]["raw"], full)
                self.assertEqual(proof["rating"]["raw"], full)
                self.assertEqual(
                    {
                        p["canonical_code"]
                        for p in (proof["source"], proof["identity"], proof["rating"])
                    },
                    {code},
                )
                self.assertEqual(
                    proof["resource"], "pipelines.site_athletes.normalize_nation"
                )

    def test_unknown_or_different_countries_still_block(self):
        member = {
            "canonical_athlete_id": "1",
            "nation": "FRA",
            "canonical_nation": "France",
        }
        for change, rating in (
            ({"nation": "ZZZ"}, {"Nation": "France"}),
            ({"canonical_nation": "Unknown"}, {"Nation": "France"}),
            ({"canonical_nation": "Germany"}, {"Nation": "France"}),
            ({}, {"Nation": "Germany"}),
            ({}, {"Nation": "ZZZ"}),
            ({"nation": "unknown", "canonical_nation": "Biathlon Refugee Team"}, {}),
        ):
            with (
                self.subTest(change=change, rating=rating),
                self.assertRaises(ValueError),
            ):
                nation_comparison({**member, **change}, rating)

    def test_complete_captured_pool_compares_without_new_identity_or_rating_values(
        self,
    ):
        fixture = json.loads(FIXTURE.read_text())
        pool, ratings = fixture["pool"], fixture["ratings"]
        self.assertEqual(fixture["provenance"]["roster_count"], 65)
        self.assertEqual(len(pool), 65)
        self.assertEqual(len({m["nation"] for m in pool}), 18)
        self.assertEqual(len({m["canonical_athlete_id"] for m in pool}), 65)
        before = copy.deepcopy(fixture)
        for member in pool:
            ident = str(member["canonical_athlete_id"])
            comparison = nation_comparison(member, ratings[ident])
            self.assertEqual(comparison["source"]["canonical_code"], member["nation"])
        self.assertEqual(fixture, before)
        self.assertEqual(sum(bool(r) for r in ratings.values()), 61)
        self.assertEqual(sum(_finite(r.get("Large_Elo")) for r in ratings.values()), 61)
        self.assertEqual(
            sum(all(_finite(r.get(f)) for f in ELO_FIELDS) for r in ratings.values()), 0
        )
        selected, omitted = select_team_members(pool, ratings, 4, "Large_Elo")
        self.assertEqual(len(selected), 36)
        self.assertEqual(len({m["team_nation"] for m in selected}), 9)
        self.assertEqual(len(omitted), 9)
        self.assertTrue(
            all(not str(m["canonical_athlete_id"]).startswith("-") for m in selected)
        )
        self.assertTrue(
            all(
                _finite(ratings[str(m["canonical_athlete_id"])].get(f))
                for m in selected
                for f in ("Elo", "Large_Elo")
            )
        )

    def test_missing_ancillary_dimensions_do_not_exclude_actual_selection_scores(self):
        fixture = json.loads(FIXTURE.read_text())
        selected, _ = select_team_members(
            fixture["pool"], fixture["ratings"], 4, "Large_Elo"
        )
        self.assertEqual(len(selected), 36)
        self.assertTrue(
            all(
                not _finite(
                    fixture["ratings"][str(m["canonical_athlete_id"])].get("Small_Elo")
                )
                for m in selected
            )
        )
        self.assertTrue(
            all(
                not _finite(
                    fixture["ratings"][str(m["canonical_athlete_id"])].get("Medium_Elo")
                )
                for m in selected
            )
        )
        for field in ("Elo", "Large_Elo"):
            ratings = copy.deepcopy(fixture["ratings"])
            ident = str(
                next(m for m in selected if m["team_nation"] == "AUT")[
                    "canonical_athlete_id"
                ]
            )
            ratings[ident][field] = ""
            changed, _ = select_team_members(fixture["pool"], ratings, 4, "Large_Elo")
            self.assertNotIn(ident, {str(m["canonical_athlete_id"]) for m in changed})

    def test_actual_captured_candidate_contract_and_covariate_provenance(self):
        fixture = json.loads(FIXTURE.read_text())
        selected, _ = select_team_members(
            fixture["pool"], fixture["ratings"], 4, "Large_Elo"
        )
        nations = {m["team_nation"] for m in selected}
        self.assertEqual(len(fixture["candidate_rows"]), 9)
        self.assertEqual({r["Nation"] for r in fixture["candidate_rows"]}, nations)
        for team in fixture["candidate_rows"]:
            members = [m for m in selected if m["team_nation"] == team["Nation"]]
            for field in ELO_FIELDS:
                total = 0.0
                for position, member in enumerate(members, 1):
                    ident = str(member["canonical_athlete_id"])
                    item = fixture["member_covariates"][ident][field]
                    self.assertEqual(team[f"Member_{position}_ID"], ident)
                    self.assertEqual(
                        float(team[f"Member_{position}_{field}"]), item["value"]
                    )
                    if field in ("Elo", "Large_Elo"):
                        self.assertEqual(item["basis"], "accepted_rating")
                        self.assertEqual(
                            item["value"], float(fixture["ratings"][ident][field])
                        )
                    elif item["basis"] == "accepted_normalizer_quartile":
                        self.assertEqual(
                            item["value"],
                            fixture["normalizer_fallback"]["quartiles"][field],
                        )
                    total += item["value"]
                self.assertEqual(float(team["Total_" + field]), total)
                self.assertEqual(float(team["Avg_" + field]), total / 4)

    def test_captured_genuine_country_change_is_not_normalized_away(self):
        fixture = json.loads(FIXTURE.read_text())
        member = next(
            m
            for m in fixture["pool"]
            if m["nation"] == "FRA"
            and not str(m["canonical_athlete_id"]).startswith("-")
        )
        rating = fixture["ratings"][str(member["canonical_athlete_id"])]
        with self.assertRaisesRegex(ValueError, "nation conflict"):
            nation_comparison({**member, "canonical_nation": "Norway"}, rating)
