from __future__ import annotations

import ast
import copy
from dataclasses import FrozenInstanceError
import itertools
import json
import math
from pathlib import Path
import unittest

from pipelines import paired_rank_geometry as g

FIXTURE = Path(__file__).parent / "fixtures/paired_rank_geometry_cases.json"


def oracle_ranks(values, priorities):
    """Independent pairwise counting oracle; no sorting or kernel helpers."""
    result = []
    for i, value in enumerate(values):
        ahead = 0
        for j, other in enumerate(values):
            if other > value:
                ahead += 1
            elif other == value:
                if priorities[j] < priorities[i]:
                    ahead += 1
                elif priorities[j] == priorities[i] and j < i:
                    ahead += 1
        result.append(1 + ahead)
    return result


def request(x=None, u=None):
    return {
        "schema_id": g.REQUEST_SCHEMA,
        "athlete_ids": ["z", "a", "m"],
        "latent_scores": x if x is not None else [[120.0], [105.0], [80.0]],
        "tie_priorities": u if u is not None else [[0.9], [0.1], [0.5]],
        "clip_lower": 0,
        "clip_upper": 100,
        "position_thresholds": [1, 3, 5, 10, 30],
    }


class PairedRankTests(unittest.TestCase):
    def assert_invariants(self, result):
        n, simulations = len(result.athlete_ids), result.n_simulations
        for arm in [result.clipped, result.latent]:
            for column in range(simulations):
                self.assertEqual(sorted(row[column] for row in arm.ranks), list(range(1, n + 1)))
            for row in arm.counts:
                self.assertEqual(list(row), sorted(row))
                self.assertTrue(all(type(c) is int and 0 <= c <= simulations for c in row))
            for j, threshold in enumerate(result.position_thresholds):
                self.assertEqual(sum(row[j] for row in arm.counts), simulations * min(n, threshold))
            for counts, probabilities in zip(arm.counts, arm.probabilities):
                self.assertEqual(probabilities, tuple(c / simulations for c in counts))

    def test_all_ten_spec_golden_cases(self):
        cases = json.loads(FIXTURE.read_text())["cases"]
        self.assertEqual(len(cases), 10)
        for case in cases:
            with self.subTest(case["name"]):
                n = len(case["fixed_latent_X"])
                result = g.paired_rank_geometry(
                    athlete_ids=[str(i) for i in range(n)],
                    latent_scores=[[v] for v in case["fixed_latent_X"]],
                    tie_priorities=[[u] for u in case["fixed_priority_U"]],
                    clip_lower=0, clip_upper=100, position_thresholds=[1, 3, 5, 10, 30],
                )
                self.assertEqual([r[0] for r in result.clipped.ranks], case["A0_ranks"])
                self.assertEqual([r[0] for r in result.latent.ranks], case["B1_ranks"])
                self.assert_invariants(result)

    def test_exhaustive_1296_cases_against_pairwise_oracle(self):
        checked = 0
        for values in itertools.product([-1, 0, 1, 99, 100, 101], repeat=3):
            for priorities in itertools.permutations([0.1, 0.4, 0.7]):
                r = g.evaluate_request(request([[v] for v in values], [[u] for u in priorities]))
                bounded = [0 if x < 0 else 100 if x > 100 else x for x in values]
                self.assertEqual([x[0] for x in r.clipped.ranks], oracle_ranks(bounded, priorities))
                self.assertEqual([x[0] for x in r.latent.ranks], oracle_ranks(values, priorities))
                for i, j in itertools.combinations(range(3), 2):
                    if bounded[i] != bounded[j] or values[i] == values[j]:
                        self.assertEqual(r.clipped.ranks[i][0] < r.clipped.ranks[j][0],
                                         r.latent.ranks[i][0] < r.latent.ranks[j][0])
                self.assert_invariants(r)
                checked += 1
        self.assertEqual(checked, 1296)

    def test_multi_column_orientation_and_exact_unrounded_probabilities(self):
        p = request([[1, 101, -1], [101, -1, 1], [-1, 1, 101]],
                    [[0.1] * 3, [0.4] * 3, [0.7] * 3])
        result = g.evaluate_request(p)
        self.assertEqual(result.latent.ranks, ((2, 1, 3), (1, 3, 2), (3, 2, 1)))
        self.assertEqual(result.latent.counts, ((1, 3, 3, 3, 3),) * 3)
        self.assertEqual(result.latent.probabilities[0][0], 1 / 3)
        self.assertNotEqual(result.latent.probabilities[0][0], 0.333)
        self.assert_invariants(result)

    def test_enumerated_upper_tie_mass_not_random_draws(self):
        wins_a = wins_b = 0
        for priorities in itertools.permutations([0.1, 0.4, 0.7]):
            r = g.evaluate_request(request(u=[[v] for v in priorities]))
            wins_a += r.clipped.ranks[0][0] == 1
            wins_b += r.latent.ranks[0][0] == 1
        self.assertEqual((wins_a, wins_b), (3, 6))

    def test_original_index_resolves_equal_keys_not_athlete_id(self):
        p = request([[1], [1], [1]], [[0.5], [0.5], [0.5]])
        r = g.evaluate_request(p)
        self.assertEqual(r.latent.ranks, ((1,), (2,), (3,)))
        p["athlete_ids"] = ["001", "1", "a"]
        self.assertEqual(g.evaluate_request(p).athlete_ids, ("001", "1", "a"))

    def test_source_strict_bounds_preserve_signed_zero(self):
        r = g.evaluate_request(request([[-0.0], [0.0], [100.0]]))
        self.assertEqual(math.copysign(1, r.bounded_scores[0][0]), -1)
        self.assertEqual(math.copysign(1, r.bounded_scores[1][0]), 1)
        self.assert_invariants(r)

    def test_inputs_unchanged_and_owned_immutable_outputs(self):
        p = request()
        before = copy.deepcopy(p)
        r = g.evaluate_request(p)
        self.assertEqual(p, before)
        p["latent_scores"][0][0] = 0
        self.assertEqual(r.bounded_scores[0][0], 100)
        with self.assertRaises(FrozenInstanceError):
            r.n_simulations = 2
        with self.assertRaises(TypeError):
            r.clipped.ranks[0][0] = 9
        projection = r.to_mapping()
        self.assertEqual(projection["schema_id"], g.RESULT_SCHEMA)
        self.assertEqual(set(projection["arms"]), {g.A0, g.B1})
        self.assertEqual(json.loads(json.dumps(projection)), projection)
        projection["arms"][g.A0]["counts"][0][0] = 999
        self.assertNotEqual(r.clipped.counts[0][0], 999)

    def test_boundary_and_kernel_have_distinct_explicit_scope(self):
        p = request()
        p["clip_upper"] = 200
        with self.assertRaises(g.GeometryInputError):
            g.evaluate_request(p)
        r = g.paired_rank_geometry(
            athlete_ids=["a"], latent_scores=[[201]], tie_priorities=[[0.5]],
            clip_lower=0, clip_upper=200, position_thresholds=[1, 2],
        )
        self.assertEqual(r.bounded_scores, ((200.0,),))
        self.assert_invariants(r)

    def test_invalid_inputs_and_closed_schema(self):
        def cell(key, value):
            return lambda p: p[key][0].__setitem__(0, value)

        invalid = [
            ("schema", lambda p: p.__setitem__("schema_id", "other/v1")),
            ("unknown", lambda p: p.__setitem__("seed", 1)),
            ("missing", lambda p: p.pop("tie_priorities")),
            ("empty_ids", lambda p: p.__setitem__("athlete_ids", [])),
            ("duplicate_id", lambda p: p["athlete_ids"].__setitem__(1, "z")),
            ("numeric_id", lambda p: p["athlete_ids"].__setitem__(0, 1)),
            ("blank_id", lambda p: p["athlete_ids"].__setitem__(0, " ")),
            ("row_count", lambda p: p["latent_scores"].pop()),
            ("empty_row", lambda p: p["latent_scores"].__setitem__(0, [])),
            ("ragged", lambda p: p["latent_scores"][0].append(1)),
            ("u_dimension", lambda p: [row.append(0.5) for row in p["tie_priorities"]]),
            ("string_matrix", lambda p: p.__setitem__("latent_scores", "123")),
            ("row_scalar", lambda p: p["latent_scores"].__setitem__(0, 1)),
            ("nan", cell("latent_scores", float("nan"))),
            ("inf", cell("latent_scores", float("inf"))),
            ("minus_inf", cell("latent_scores", -float("inf"))),
            ("bool_score", cell("latent_scores", True)),
            ("string_score", cell("latent_scores", "120")),
            ("null_score", cell("latent_scores", None)),
            ("precision_loss_int", cell("latent_scores", 2**53 + 1)),
            ("overflow_int", cell("latent_scores", 10**400)),
            ("u_negative", cell("tie_priorities", -0.1)),
            ("u_one", cell("tie_priorities", 1)),
            ("u_nan", cell("tie_priorities", float("nan"))),
            ("u_bool", cell("tie_priorities", False)),
            ("lower_vector", lambda p: p.__setitem__("clip_lower", [0] * 3)),
            ("upper_vector", lambda p: p.__setitem__("clip_upper", [100] * 3)),
            ("equal_bounds", lambda p: p.__setitem__("clip_upper", 0)),
            ("reverse_bounds", lambda p: p.__setitem__("clip_lower", 101)),
            ("bool_bound", lambda p: p.__setitem__("clip_lower", False)),
            ("nonfinite_bound", lambda p: p.__setitem__("clip_upper", float("inf"))),
            ("threshold_zero", lambda p: p.__setitem__("position_thresholds", [0, 3])),
            ("threshold_float", lambda p: p.__setitem__("position_thresholds", [1.0, 3])),
            ("threshold_bool", lambda p: p.__setitem__("position_thresholds", [True, 3])),
            ("threshold_duplicate", lambda p: p.__setitem__("position_thresholds", [1, 1])),
            ("threshold_unsorted", lambda p: p.__setitem__("position_thresholds", [3, 1])),
            ("threshold_empty", lambda p: p.__setitem__("position_thresholds", [])),
            ("other_protocol_thresholds", lambda p: p.__setitem__("position_thresholds", [1, 2])),
        ]
        for label, mutate in invalid:
            with self.subTest(label):
                p = request()
                mutate(p)
                with self.assertRaises(g.GeometryInputError):
                    g.evaluate_request(p)
        with self.assertRaises(g.GeometryInputError):
            g.evaluate_request(None)

    def test_library_has_only_small_standard_library_imports(self):
        tree = ast.parse(Path(g.__file__).read_text())
        imports = {node.module for node in ast.walk(tree) if isinstance(node, ast.ImportFrom)}
        imports |= {name.name for node in ast.walk(tree) if isinstance(node, ast.Import) for name in node.names}
        self.assertEqual(imports, {"__future__", "dataclasses", "math", "typing"})


if __name__ == "__main__":
    unittest.main()
