"""Conditional team selection from one retained same-weekend individual roster.

Selection adapts the championship squad concept, using current accepted hill Elo
and explicit event size. It never establishes attendance or an official lineup.
"""

from __future__ import annotations
import csv
from datetime import datetime
import hashlib
import json
import math

from pathlib import Path
from urllib.parse import urlparse, parse_qs

from bs4 import BeautifulSoup

ELO_FIELDS = ("Elo", "Small_Elo", "Medium_Elo", "Normal_Elo", "Large_Elo", "Flying_Elo")


def dump(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, indent=2, ensure_ascii=False) + "\n")


def sha(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def csv_write(path, fields, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fields)
        w.writeheader()
        w.writerows(rows)


def csv_read(path):
    with path.open(newline="", encoding="utf-8-sig") as f:
        r = csv.DictReader(f)
        return list(r.fieldnames or []), list(r)


def race_id(url):
    u = urlparse(url)
    if (
        u.scheme != "https"
        or u.hostname != "www.fis-ski.com"
        or u.path != "/DB/general/results.html"
    ):
        raise ValueError("expected an official FIS result URL")
    q = parse_qs(u.query)
    if (
        q.get("sectorcode") != ["JP"]
        or len(q.get("raceid", [])) != 1
        or not q["raceid"][0].isdigit()
    ):
        raise ValueError("invalid FIS race identity")
    return q["raceid"][0]


def select_team_members(mapped, ratings, size, rating_field):
    """Rank strictly mapped, fully rated current squad members, never impute Elo."""
    if size not in (2, 4) or rating_field not in ELO_FIELDS:
        raise ValueError("explicit team size/hill rating required")
    nations = {}
    excluded = {}
    seen, fis_seen = set(), set()
    for row in mapped:
        ident = str(row["canonical_athlete_id"])
        fis = str(row["fis_competitor_id"])
        if ident in seen or fis in fis_seen:
            raise ValueError("duplicate canonical or FIS athlete in squad")
        seen.add(ident)
        fis_seen.add(fis)
        nation = str(row["nation"])
        if not nation or nation != row["canonical_nation"]:
            raise ValueError("squad nation conflict requires review")
        if row["canonical_sex"] != row["sex"] or row["sex"] not in ("M", "L"):
            raise ValueError("squad sex conflict")
        nations.setdefault(nation, [])
        rating = ratings.get(ident, {})
        if rating and rating.get("Nation") != nation:
            raise ValueError("latest rating nation conflict requires review")
        try:
            values = {field: float(rating[field]) for field in ELO_FIELDS}
            complete = all(math.isfinite(v) for v in values.values())
        except (KeyError, TypeError, ValueError):
            complete = False
        if not complete or ident.startswith("-"):
            excluded.setdefault(nation, []).append(ident)
            continue
        nations[nation].append((values[rating_field], ident, row))
    selected, omitted = [], []
    for nation, athletes in sorted(nations.items()):
        if len(athletes) < size:
            omitted.append(
                {
                    "nation": nation,
                    "reason": "insufficient_rated_squad",
                    "available": len(athletes),
                    "required": size,
                    "unrated_or_incomplete_ids": excluded.get(nation, []),
                }
            )
            continue
        athletes.sort(key=lambda x: (-x[0], x[1]))
        for order, (_, _, row) in enumerate(athletes[:size], 1):
            selected.append(
                {
                    **row,
                    "event_kind": "team",
                    "team_name": nation,
                    "team_nation": nation,
                    "member_order": order,
                }
            )
    if len({r["team_name"] for r in selected}) < 2:
        raise ValueError("fewer than two complete projected teams")
    return selected, omitted


def projection_for(row, schedule_rows):
    kind = row["RaceType"].strip().casefold()
    sizes = {
        "team large": 4,
        "team normal": 4,
        "team flying": 4,
        "super team large": 2,
        "super team normal": 2,
    }
    if kind not in sizes or row["Sex"] not in ("M", "L"):
        raise ValueError("team format not supported for projected lineups")

    def parse(value):
        return datetime.strptime(value, "%m/%d/%Y").date()

    day = parse(row["Date"])
    candidates = [
        r
        for r in schedule_rows
        if r["Sex"] == row["Sex"]
        and r["City"] == row["City"]
        and r["Country"] == row["Country"]
        and "team" not in r["RaceType"].lower()
        and abs((parse(r["Date"]) - day).days) <= 2
    ]
    if not candidates:
        raise ValueError("no scheduled individual squad source for same weekend")
    candidates.sort(
        key=lambda r: (abs((parse(r["Date"]) - day).days), r["Date"], r["Startlist"])
    )
    hill = "Normal" if "normal" in kind else "Flying" if "flying" in kind else "Large"
    return {
        "target_race_id": race_id(row["Startlist"]),
        "squad_schedule_row": candidates[0],
        "team_size": sizes[kind],
        "rating_field": hill + "_Elo",
        "format_evidence": {
            "source_url": row["Startlist"],
            "scheduled_race_type": row["RaceType"],
            "assumption": "standard Team=4, Super Team=2; projected format until official lineup confirms",
        },
    }


def projected_normalization(
    acquire, normalizer, row, scope, history, aliases, config, target
):
    if row["Sex"] not in ("M", "L") or "team" not in row["RaceType"].lower():
        raise ValueError("projection supports single-sex teams only")
    expected = projection_for(row, [config["squad_schedule_row"]])
    if config != expected:
        raise ValueError("projection config differs from scheduled conditional format")
    for output in (scope, target):
        if (
            output.exists()
            or output.resolve().is_relative_to(history.resolve())
            or output.resolve() == aliases.resolve()
        ):
            raise ValueError(
                "projection output must be new and outside accepted inputs"
            )
    squad_row = config["squad_schedule_row"]
    day = datetime.strptime(row["Date"], "%m/%d/%Y").date()
    squad_day = datetime.strptime(squad_row["Date"], "%m/%d/%Y").date()
    if (
        squad_row["Sex"] != row["Sex"]
        or squad_row["City"] != row["City"]
        or squad_row["Country"] != row["Country"]
        or abs((squad_day - day).days) > 2
        or "team" in squad_row["RaceType"].lower()
    ):
        raise ValueError(
            "squad must be an individual event at the same weekend/venue/sex"
        )
    roster_url = squad_row["Startlist"]
    race_id(roster_url)
    html = acquire.fetch_html(roster_url)
    validate_squad_page(html, squad_row)
    acquire.validate_page_identity(html, city=squad_row["City"], logical_date=squad_day)
    scope.mkdir(parents=True, exist_ok=True)
    (scope / "squad.html").write_bytes(html)
    people = acquire.parse_individual_entrants(html)
    raw = [
        {
            **p,
            "logical_date": day.isoformat(),
            "sex": row["Sex"],
            "event_kind": "individual",
            "race": row["Race"],
            "city": row["City"],
            "country": row["Country"],
            "hill_size": row["HillSize"],
            "race_type": row["RaceType"],
            "source_url": roster_url,
            "source_sha256": sha(scope / "squad.html"),
        }
        for p in people
    ]
    mapped, unresolved, _ = normalizer._resolve_identities(
        rows=raw,
        men_history=history / "men_chrono_elevation.csv",
        ladies_history=history / "ladies_chrono_elevation.csv",
        aliases_path=aliases,
    )
    if unresolved:
        dump(scope / "unresolved.json", unresolved)
        raise ValueError("unresolved squad identities")
    label = "men" if row["Sex"] == "M" else "ladies"
    ratings = normalizer._latest_ratings(history / f"{label}_chrono_elevation.csv", day)
    selected, omitted = select_team_members(
        mapped, ratings, config["team_size"], config["rating_field"]
    )
    for member in selected:
        member["source_order"] = (
            sorted({r["team_nation"] for r in selected}).index(member["team_nation"])
            + 1
        )
    output_fields, output_rows = normalizer._team_candidates(
        selected,
        ratings if label == "men" else {},
        ratings if label == "ladies" else {},
        day,
    )
    target.mkdir(parents=True, exist_ok=True)
    evidence = target / "evidence"
    evidence.mkdir(exist_ok=True)
    (evidence / "squad.html").write_bytes(html)
    dump(evidence / "pool.json", mapped)
    dump(
        evidence / "ratings.json",
        {
            str(m["canonical_athlete_id"]): ratings.get(
                str(m["canonical_athlete_id"]), {}
            )
            for m in mapped
        },
    )
    candidate = target / "candidates" / f"startlist_team_races_{label}.csv"
    csv_write(candidate, output_fields, output_rows)
    proof = {
        "basis": "projected_lineup",
        "target_race_id": race_id(row["Startlist"]),
        "team_size": config["team_size"],
        "rating_field": config["rating_field"],
        "format_evidence": config["format_evidence"],
        "squad_url": roster_url,
        "squad_sha256": sha(scope / "squad.html"),
        "members": selected,
        "omitted_nations": omitted,
        "conditional_on_projected_teams": True,
        "logical_date": day.isoformat(),
        "target_schedule_row": row,
        "squad_schedule_row": squad_row,
        "excluded_unrated_ids": [
            str(m["canonical_athlete_id"])
            for m in mapped
            if str(m["canonical_athlete_id"])
            not in {str(s["canonical_athlete_id"]) for s in selected}
            and (
                str(m["canonical_athlete_id"]).startswith("-")
                or not all(
                    _finite(ratings.get(str(m["canonical_athlete_id"]), {}).get(f))
                    for f in ELO_FIELDS
                )
            )
        ],
        "evidence": {
            name: {"file": "evidence/" + name, "sha256": sha(evidence / name)}
            for name in ("squad.html", "pool.json", "ratings.json")
        },
        "accepted_input_sha256": {
            str(path.name): sha(path)
            for path in (
                history / "men_chrono_elevation.csv",
                history / "ladies_chrono_elevation.csv",
                aliases,
            )
        },
        "candidate_sha256": sha(candidate),
    }
    dump(target / "projection.json", proof)
    report = {
        "schema_version": "nordicnumbers.skijump-startlist-normalization/v1",
        "logical_date": day.isoformat(),
        "status": "ready",
        "prediction_eligible": True,
        "accepted_startlists_modified": False,
        "entry_basis": "projected_lineup",
        "projection_sha256": sha(target / "projection.json"),
        "outputs": {
            label + "_team": {
                "file": str(candidate.relative_to(target)),
                "rows": len(output_rows),
                "sha256": sha(candidate),
            }
        },
    }
    dump(target / "report.json", report)
    return report


def _finite(value):
    try:
        return math.isfinite(float(value))
    except (TypeError, ValueError):
        return False


def validate_projection(report_path, candidate_root, logical_date, active_categories):
    """Recheck the retained projection proof at both model and publication gates."""
    report_path, candidate_root = Path(report_path), Path(candidate_root)
    report = json.loads(report_path.read_text())
    proof_path = report_path.parent / "projection.json"
    if report.get("projection_sha256") != sha(proof_path):
        raise ValueError("projected lineup evidence hash mismatch")
    proof = json.loads(proof_path.read_text())
    if (
        proof.get("basis") != "projected_lineup"
        or proof.get("conditional_on_projected_teams") is not True
        or proof.get("logical_date") != logical_date.isoformat()
    ):
        raise ValueError(
            "projected lineup must remain explicitly conditional and date scoped"
        )
    row = proof["target_schedule_row"]
    config = projection_for(row, [proof["squad_schedule_row"]])
    if any(
        proof.get(k) != config[k]
        for k in ("target_race_id", "team_size", "rating_field", "format_evidence")
    ):
        raise ValueError("projection format/scope differs from schedule evidence")
    if datetime.strptime(row["Date"], "%m/%d/%Y").date() != logical_date:
        raise ValueError("projected target date mismatch")
    label = "men" if row["Sex"] == "M" else "ladies"
    category = label + "_team"
    if active_categories != {category} or set(report.get("outputs", {})) != {category}:
        raise ValueError("projected lineup basis requires one single-sex team event")
    evidence = {}
    for name in ("squad.html", "pool.json", "ratings.json"):
        item = proof["evidence"][name]
        path = (report_path.parent / item["file"]).resolve()
        if path.parent != (report_path.parent / "evidence").resolve() or item[
            "sha256"
        ] != sha(path):
            raise ValueError("projected source evidence hash/path mismatch")
        evidence[name] = path
    if (
        proof["squad_sha256"] != sha(evidence["squad.html"])
        or proof["squad_url"] != config["squad_schedule_row"]["Startlist"]
    ):
        raise ValueError("projected source roster mismatch")
    hashes = proof.get("accepted_input_sha256", {})
    if len(hashes) != 3 or any(
        not isinstance(v, str)
        or len(v) != 64
        or any(c not in "0123456789abcdef" for c in v)
        for v in hashes.values()
    ):
        raise ValueError("accepted rating/identity source hashes missing")
    pool = json.loads(evidence["pool.json"].read_text())
    ratings = json.loads(evidence["ratings.json"].read_text())
    source_people = validate_squad_page(
        evidence["squad.html"].read_bytes(), config["squad_schedule_row"]
    )
    if len(source_people) != len(pool):
        raise ValueError("mapped squad count differs from retained roster")
    for member in pool:
        ident = str(member["fis_competitor_id"])
        if source_people.get(ident) != {
            k: str(member[k]) for k in ("fis_code", "name", "birth_year", "nation")
        }:
            raise ValueError("mapped squad differs from retained FIS roster")
    for member in pool:
        if (
            member["sex"] != row["Sex"]
            or member["logical_date"] != logical_date.isoformat()
            or member["source_url"] != proof["squad_url"]
            or member["source_sha256"] != proof["squad_sha256"]
            or member["city"] != row["City"]
            or member["country"] != row["Country"]
        ):
            raise ValueError("projected member source scope mismatch")
        rating = ratings.get(str(member["canonical_athlete_id"]), {})
        if rating:
            observed = next(
                (
                    datetime.strptime(rating["Date"], fmt).date()
                    for fmt in ("%Y-%m-%d", "%m/%d/%Y", "%m/%d/%y")
                    if _date_matches(rating["Date"], fmt)
                ),
                None,
            )
            if (
                observed is None
                or observed >= logical_date
                or str(rating["ID"]) != str(member["canonical_athlete_id"])
            ):
                raise ValueError("projection rating date/identity mismatch")
    selected, omitted = select_team_members(
        pool, ratings, proof["team_size"], proof["rating_field"]
    )
    for member in selected:
        member["source_order"] = (
            sorted({m["team_nation"] for m in selected}).index(member["team_nation"])
            + 1
        )
    if proof["members"] != selected or proof["omitted_nations"] != omitted:
        raise ValueError(
            "projected members/omitted nations differ from rated squad selection"
        )
    candidate = candidate_root / f"startlist_team_races_{label}.csv"
    metadata = report["outputs"][category]
    if (
        candidate.resolve() != (report_path.parent / metadata["file"]).resolve()
        or sha(candidate) != metadata["sha256"]
        or sha(candidate) != proof["candidate_sha256"]
    ):
        raise ValueError("projected candidate evidence mismatch")
    fields, rows = csv_read(candidate)
    expected = {}
    for member in selected:
        expected.setdefault(member["team_nation"], []).append(member)
    if len(rows) != len(expected) or metadata["rows"] != len(rows):
        raise ValueError("projected candidate team count mismatch")
    if len({r["Nation"] for r in rows}) != len(rows):
        raise ValueError("duplicate projected candidate nation")
    for team in rows:
        nation = team["Nation"]
        if (
            nation not in expected
            or team["Team_Name"] != nation
            or team["Race_Type"] != row["RaceType"]
            or team["Race_Date"] != logical_date.strftime("%m/%d/%Y")
            or team["City"] != row["City"]
            or team["Country"] != row["Country"]
            or team["Hill_Size"] != row["HillSize"]
        ):
            raise ValueError("projected candidate event/team mismatch")
        member_fields = {
            f for f in fields if f.startswith("Member_") and f.endswith("_ID")
        }
        if member_fields != {
            f"Member_{i}_ID" for i in range(1, proof["team_size"] + 1)
        }:
            raise ValueError("projected candidate team size mismatch")
        for i, member in enumerate(expected[nation], 1):
            ident = str(member["canonical_athlete_id"])
            if (
                team[f"Member_{i}_ID"] != ident
                or team[f"Member_{i}"] != member["canonical_name"]
                or team[f"Member_{i}_FisCode"] != str(member["fis_code"])
            ):
                raise ValueError("projected candidate member identity mismatch")
            for field in ELO_FIELDS:
                if float(team[f"Member_{i}_{field}"]) != float(ratings[ident][field]):
                    raise ValueError("projected candidate rating mismatch")
        for field in ELO_FIELDS:
            total = sum(
                float(ratings[str(m["canonical_athlete_id"])][field])
                for m in expected[nation]
            )
            if (
                float(team[f"Total_{field}"]) != total
                or float(team[f"Avg_{field}"]) != total / proof["team_size"]
            ):
                raise ValueError("projected candidate aggregate mismatch")
    return proof


def _date_matches(value, fmt):
    try:
        datetime.strptime(value, fmt)
        return True
    except ValueError:
        return False


def validate_projection_plan(proof, plan):
    row = proof["target_schedule_row"]
    expected = {
        "category": "men_team" if row["Sex"] == "M" else "ladies_team",
        "sex": row["Sex"],
        "race_type": row["RaceType"],
        "city": row["City"],
        "country": row["Country"],
        "hill_size": row["HillSize"],
        "race": int(row["Race"]),
        "startlist": row["Startlist"],
    }
    if plan.get("events") != [expected]:
        raise ValueError("projection target differs from model schedule")


def projection_label(proof):
    lines = [
        "**Projected teams:** lineups and participation are assumed, not official entries. "
        "Probabilities are conditional on the listed teams; omitted nations are outside the denominator.",
        "",
        f"Format assumption: {proof['team_size']} members per team. {proof['format_evidence']['assumption']}",
        "",
        f"Squad source: [same-weekend individual roster]({proof['squad_url']}).",
        "",
    ]
    nations = sorted({m["team_nation"] for m in proof["members"]})
    for nation in nations:
        members = [m for m in proof["members"] if m["team_nation"] == nation]
        lines.append(
            "- "
            + nation
            + ": "
            + ", ".join(
                m["canonical_name"] + " (ID " + str(m["canonical_athlete_id"]) + ")"
                for m in members
            )
        )
    if proof["omitted_nations"]:
        lines.extend(
            [
                "",
                "Omitted nations: "
                + ", ".join(
                    f"{m['nation']} ({m['available']}/{m['required']} fully rated squad members)"
                    for m in proof["omitted_nations"]
                )
                + ".",
            ]
        )
    else:
        lines.extend(["", "Omitted nations from the source roster: none."])
    return "\n".join(lines)


def validate_squad_page(html, row):
    """Fail closed when retained HTML identifies a different event or sex."""
    soup = BeautifulSoup(html, "html.parser")
    kind = soup.select_one(".event-header__kind")
    selected = soup.select("option[selected]")
    dates = {
        node.get("data-date") for node in soup.select(".event-header__date [data-date]")
    }
    expected_date = datetime.strptime(row["Date"], "%m/%d/%Y").date().isoformat()
    prefix = "Men's Individual" if row["Sex"] == "M" else "Women's Individual"
    if (
        kind is None
        or not kind.get_text(" ", strip=True).startswith(prefix)
        or len(selected) != 1
        or selected[0].get("value") != race_id(row["Startlist"])
        or dates != {expected_date}
    ):
        raise ValueError("squad page event/date/sex identity mismatch")
    title = soup.select_one(".event-header__name")
    if title is None or row["City"] not in title.get_text(" ", strip=True):
        raise ValueError("squad page venue mismatch")
    container = soup.select_one("#events-info-results") or soup
    people = {}
    for node in container.select("a.table-row"):
        if "table-row_theme_additional" in node.get("class", []):
            continue
        grid = node.select_one(".g-row.justify-sb")
        cells = grid.find_all("div", recursive=False) if grid else []
        ids = parse_qs(urlparse(node.get("href", "")).query).get("competitorid", [])
        if (
            len(cells) < 6
            or not cells[0].get_text(strip=True).isdigit()
            or len(ids) != 1
            or not ids[0].isdigit()
        ):
            continue
        if ids[0] in people:
            raise ValueError("duplicate FIS competitor in retained roster")
        people[ids[0]] = dict(
            zip(
                ("fis_code", "name", "birth_year", "nation"),
                (cells[i].get_text(" ", strip=True) for i in range(2, 6)),
            )
        )
    if len(people) < 3:
        raise ValueError("squad roster unavailable or incomplete")
    return people


def validate_projection_histories(proof, normalization_root, history_root):
    """Bind selection snapshots to the exact accepted histories sent to R."""
    logical_date = datetime.strptime(proof["logical_date"], "%Y-%m-%d").date()
    for label in ("men", "ladies"):
        path = history_root / f"{label}_chrono_elevation.csv"
        if sha(path) != proof["accepted_input_sha256"][path.name]:
            raise ValueError("projection accepted history differs from model input")
    label = "men" if proof["target_schedule_row"]["Sex"] == "M" else "ladies"
    _, rows = csv_read(history_root / f"{label}_chrono_elevation.csv")
    latest = {}
    for row in rows:
        observed = next(
            (
                datetime.strptime(row["Date"], fmt).date()
                for fmt in ("%Y-%m-%d", "%m/%d/%Y", "%m/%d/%y")
                if _date_matches(row["Date"], fmt)
            ),
            None,
        )
        if observed is None:
            raise ValueError("invalid accepted rating date")
        if observed >= logical_date:
            continue
        key = (observed, int(row.get("Race") or "0"))
        ident = str(row["ID"])
        if ident not in latest or key >= latest[ident][0]:
            latest[ident] = (key, row)
    evidence = proof["evidence"]["ratings.json"]["file"]
    snapshot = json.loads((normalization_root / evidence).read_text())
    if any(
        value != latest.get(ident, (None, {}))[1] for ident, value in snapshot.items()
    ):
        raise ValueError(
            "projected rating snapshot differs from accepted latest ratings"
        )
