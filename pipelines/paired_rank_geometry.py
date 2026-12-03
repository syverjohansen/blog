"""Pure paired ranking of supplied latent scores and tie priorities.

This library generates no randomness and loads no model or data. Matrix rows
are ordered athletes and columns are simulations. It does not implement the
historical runner, authenticate inputs, or establish R source/RNG parity.
"""

from __future__ import annotations

from dataclasses import dataclass
import math
from typing import Mapping

REQUEST_SCHEMA = "nordicnumbers.rank-geometry-kernel-request/v1"
RESULT_SCHEMA = "nordicnumbers.rank-geometry-kernel-result/v1"
A0 = "A0_clip_then_random_rank"
B1 = "B1_latent_then_random_rank"
DISTANCE_THRESHOLDS = (1, 3, 5, 10, 30)
Matrix = tuple[tuple[float, ...], ...]
IntegerMatrix = tuple[tuple[int, ...], ...]


class GeometryInputError(ValueError):
    """A supplied matrix or versioned request violates the kernel contract."""


def _require(condition: bool, message: str) -> None:
    if not condition:
        raise GeometryInputError(message)


def _number(value: object, label: str) -> float:
    _require(type(value) in (int, float), f"{label} must be a number, not bool")
    try:
        converted = float(value)
    except (OverflowError, ValueError) as error:
        raise GeometryInputError(f"{label} is outside finite binary64") from error
    _require(math.isfinite(converted), f"{label} must be finite")
    _require(converted == value, f"{label} must be exactly representable in binary64")
    return converted


def _sequence(value: object, label: str) -> list | tuple:
    _require(type(value) in (list, tuple), f"{label} must be a list or tuple")
    return value


@dataclass(frozen=True)
class RankGeometryRequest:
    athlete_ids: tuple[str, ...]
    latent_scores: Matrix
    tie_priorities: Matrix
    clip_lower: float
    clip_upper: float
    position_thresholds: tuple[int, ...]

    @classmethod
    def from_mapping(cls, payload: Mapping[str, object]) -> RankGeometryRequest:
        """Validate the closed v1 distance-study boundary, without loading inputs.

        Bounds and thresholds are explicit and fixed by this protocol. New
        geometry/settings need a new reviewed boundary, not an extra flag.
        """
        _require(isinstance(payload, Mapping), "request must be a mapping")
        fields = {
            "schema_id", "athlete_ids", "latent_scores", "tie_priorities",
            "clip_lower", "clip_upper", "position_thresholds",
        }
        _require(set(payload) == fields, "request has missing or unknown fields")
        _require(payload["schema_id"] == REQUEST_SCHEMA, "unsupported request schema")
        request = _validated_request(
            athlete_ids=payload["athlete_ids"],
            latent_scores=payload["latent_scores"],
            tie_priorities=payload["tie_priorities"],
            clip_lower=payload["clip_lower"],
            clip_upper=payload["clip_upper"],
            position_thresholds=payload["position_thresholds"],
        )
        _require((request.clip_lower, request.clip_upper) == (0.0, 100.0),
                 "v1 requires the common [0,100] distance bounds")
        _require(request.position_thresholds == DISTANCE_THRESHOLDS,
                 "v1 requires distance thresholds 1,3,5,10,30")
        return request


@dataclass(frozen=True)
class ArmResult:
    ranks: IntegerMatrix
    counts: IntegerMatrix
    probabilities: Matrix


@dataclass(frozen=True)
class RankGeometryResult:
    athlete_ids: tuple[str, ...]
    n_simulations: int
    clip_lower: float
    clip_upper: float
    position_thresholds: tuple[int, ...]
    bounded_scores: Matrix
    clipped: ArmResult
    latent: ArmResult

    def to_mapping(self) -> dict[str, object]:
        """Return a JSON-compatible projection with unrounded count/N values."""
        def arm(value: ArmResult) -> dict[str, list]:
            return {
                "ranks": [list(row) for row in value.ranks],
                "counts": [list(row) for row in value.counts],
                "probabilities": [list(row) for row in value.probabilities],
            }

        return {
            "schema_id": RESULT_SCHEMA,
            "athlete_ids": list(self.athlete_ids),
            "n_simulations": self.n_simulations,
            "clip_lower": self.clip_lower,
            "clip_upper": self.clip_upper,
            "position_thresholds": list(self.position_thresholds),
            "bounded_scores": [list(row) for row in self.bounded_scores],
            "arms": {A0: arm(self.clipped), B1: arm(self.latent)},
        }


def _validated_request(*, athlete_ids: object, latent_scores: object,
                       tie_priorities: object, clip_lower: object,
                       clip_upper: object, position_thresholds: object) -> RankGeometryRequest:
    ids = tuple(_sequence(athlete_ids, "athlete_ids"))
    _require(bool(ids), "field must not be empty")
    _require(all(type(key) is str and key and key == key.strip() for key in ids),
             "athlete IDs must be distinct nonempty exact strings")
    _require(len(set(ids)) == len(ids), "duplicate athlete ID")
    lower = _number(clip_lower, "clip_lower")
    upper = _number(clip_upper, "clip_upper")
    _require(lower < upper, "clip_lower must be less than clip_upper")
    thresholds = tuple(_sequence(position_thresholds, "position_thresholds"))
    _require(bool(thresholds) and all(type(k) is int and k > 0 for k in thresholds),
             "thresholds must be positive integers, not bool")
    _require(tuple(sorted(set(thresholds))) == thresholds,
             "thresholds must be unique and increasing")

    def matrix(value: object, label: str) -> Matrix:
        rows = _sequence(value, label)
        _require(len(rows) == len(ids), f"{label} must have one row per athlete")
        converted = tuple(
            tuple(_number(cell, label) for cell in _sequence(row, label + " row"))
            for row in rows
        )
        _require(bool(converted[0]), "simulation columns must not be empty")
        _require(all(len(row) == len(converted[0]) for row in converted),
                 f"{label} must be rectangular")
        return converted

    x = matrix(latent_scores, "latent_scores")
    u = matrix(tie_priorities, "tie_priorities")
    _require(len(x[0]) == len(u[0]), "X and U dimensions must agree")
    _require(all(0.0 <= value < 1.0 for row in u for value in row),
             "tie priorities must be in [0,1)")
    return RankGeometryRequest(ids, x, u, lower, upper, thresholds)


def paired_rank_geometry(*, athlete_ids: object, latent_scores: object,
                         tie_priorities: object, clip_lower: object,
                         clip_upper: object, position_thresholds: object) -> RankGeometryResult:
    """Rank one supplied X/U pair under common clipping and latent ranking.

    Higher score ranks first. Smaller supplied U breaks ties; if both keys
    are exactly equal, original field index wins (never athlete-ID sorting).
    The caller must separately prove this convention against its pinned R
    implementation. Negative or above-bound X is retained for the latent arm.
    No input is mutated, no rounding is applied, and no athlete is filtered.

    The low-level kernel accepts explicit common finite bounds and thresholds.
    The closed v1 adapter below restricts them to the registered distance rule.
    """
    r = _validated_request(
        athlete_ids=athlete_ids, latent_scores=latent_scores,
        tie_priorities=tie_priorities, clip_lower=clip_lower,
        clip_upper=clip_upper, position_thresholds=position_thresholds,
    )
    # Strict comparisons also preserve equal endpoints, including signed zero,
    # like the source's indexed assignments for values <0 and >100.
    bounded = tuple(tuple(
        r.clip_lower if value < r.clip_lower else
        r.clip_upper if value > r.clip_upper else value
        for value in row
    ) for row in r.latent_scores)
    n = len(r.athlete_ids)
    simulations = len(r.latent_scores[0])

    def evaluate(values: Matrix) -> ArmResult:
        ranks = [[0] * simulations for _ in range(n)]
        for column in range(simulations):
            order = sorted(range(n), key=lambda i: (
                -values[i][column], r.tie_priorities[i][column], i,
            ))
            for position, index in enumerate(order, 1):
                ranks[index][column] = position
        counts = tuple(tuple(sum(rank <= k for rank in row)
                             for k in r.position_thresholds) for row in ranks)
        return ArmResult(
            tuple(tuple(row) for row in ranks), counts,
            tuple(tuple(count / simulations for count in row) for row in counts),
        )

    return RankGeometryResult(
        r.athlete_ids, simulations, r.clip_lower, r.clip_upper,
        r.position_thresholds, bounded, evaluate(bounded), evaluate(r.latent_scores),
    )


def evaluate_request(payload: Mapping[str, object]) -> RankGeometryResult:
    """Evaluate only the closed kernel request, not a study or producer request."""
    r = RankGeometryRequest.from_mapping(payload)
    return paired_rank_geometry(
        athlete_ids=r.athlete_ids, latent_scores=r.latent_scores,
        tie_priorities=r.tie_priorities, clip_lower=r.clip_lower,
        clip_upper=r.clip_upper, position_thresholds=r.position_thresholds,
    )
