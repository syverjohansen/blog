"""Bind partial prediction pools to consumed official-source and acquisition bytes."""

from __future__ import annotations

import csv
import hashlib
import json
import re
from datetime import datetime
from pathlib import Path
from urllib.parse import urlparse, parse_qs

from bs4 import BeautifulSoup


class IdentityQualityError(ValueError):
    pass


def _require(condition, message):
    if not condition:
        raise IdentityQualityError(message)


def _json(path):
    try:
        return json.loads(path.read_text())
    except (OSError, ValueError) as exc:
        raise IdentityQualityError(
            f"missing/corrupt identity evidence: {path}"
        ) from exc


def _rows(path):
    try:
        with path.open(newline="", encoding="utf-8-sig") as handle:
            return list(csv.DictReader(handle))
    except OSError as exc:
        raise IdentityQualityError(f"missing identity input: {path}") from exc


def exact_alpine_discipline(value, *, source_label=False):
    text = str(value).casefold()
    names = {"slalom": "SL", "giantslalom": "GS", "superg": "SG", "downhill": "DH",
             "sl": "SL", "gs": "GS", "sg": "SG", "dh": "DH"}
    if not source_label:
        return names.get(re.sub(r"[^a-z]", "", text))
    if re.search(r"\b(?:parallel|combined|combination|cross)\b", text):
        return None
    matches = re.findall(r"\b(?:giant[\s-]*slalom|super[\s-]*g|downhill|slalom)\b", text)
    codes = {names[re.sub(r"[^a-z]", "", match)] for match in matches}
    return next(iter(codes)) if len(codes) == 1 else None


def validate_identity_report(path: Path, logical_date: str) -> dict:
    """Validate records, source bytes, schedule, and CSV membership, not just counts."""
    report = _json(path)
    root = path.parent.parent
    replay = _json(path.parent / "replay.json")
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    _require(
        report.get("schema_version") == "nordicnumbers.alpine-prediction-identity/v1"
        and report.get("policy") in {"omit-unresolved-v1", "omit-unresolved-v2", "reviewed-known-identities-v1"},
        "identity policy/schema mismatch",
    )
    _require(
        report.get("logical_date") == logical_date == replay.get("logical_date"),
        "identity date mismatch",
    )
    _require(
        report.get("status") in {"passed", "warning", "unavailable"}
        and report.get("prediction_eligible") is (report.get("status") != "unavailable")
        and report.get("accepted_histories_modified") is False,
        "identity report is not eligible",
    )
    _require(
        replay.get("status") == "passed"
        and replay.get("prediction_identity_policy") == report["policy"]
        and replay.get("prediction_identity_report_sha256") == digest,
        "identity replay digest/policy mismatch",
    )
    schedule = _rows(root / "races.csv")
    events = report.get("events", [])
    _require(
        events and len(events) == len(schedule) == len(replay.get("races", [])),
        "identity event coverage mismatch",
    )
    reviewed_policy = report["policy"] == "reviewed-known-identities-v1"
    if reviewed_policy:
        _require(replay.get("late_source_transport", {}).get("mode") == "LATE_RECONSTRUCTION"
                 and report.get("as_issued") is False
                 and report.get("excluded_from_prematch_evaluation") is True,
                 "reviewed no-history policy is late-only")
    seen = set()
    warnings = []
    for event in events:
        sex, rid = event.get("sex"), event.get("race_id")
        _require(
            sex in {"M", "L"} and str(rid).isdigit() and (sex, rid) not in seen,
            "duplicate/invalid identity event",
        )
        seen.add((sex, rid))
        context = event.get("schedule_context", {})
        _require(
            schedule.count(context) == 1 and context.get("Sex") == sex,
            "identity schedule mismatch",
        )
        url = urlparse(event.get("source_url", ""))
        query = parse_qs(url.query)
        _require(
            url.scheme == "https"
            and url.netloc == "www.fis-ski.com"
            and query.get("sectorcode") == ["AL"]
            and query.get("raceid") == [rid]
            and context.get("Startlist") == event["source_url"],
            "identity source URL mismatch",
        )
        expected_date = datetime.strptime(logical_date, "%Y-%m-%d")
        _require(
            datetime.strptime(context["Date"], "%m/%d/%Y").date()
            == expected_date.date(),
            "schedule date mismatch",
        )
        source = root / f"reports/sources/{sex}-{rid}.html"
        _require(
            event.get("source_file") == str(source.relative_to(root)),
            "identity source path mismatch",
        )
        try:
            raw = source.read_bytes()
        except OSError as exc:
            raise IdentityQualityError("identity source missing") from exc
        _require(
            len(raw) == event.get("source_bytes")
            and hashlib.sha256(raw).hexdigest() == event.get("source_sha256"),
            "identity source digest mismatch",
        )
        soup = BeautifulSoup(raw, "html.parser")
        selected = soup.select("select#raceid option[selected]")
        _require(
            len(selected) == 1 and selected[0].get("value") == rid,
            "source selected event mismatch",
        )
        label = selected[0].get_text(" ", strip=True)
        expected_discipline = exact_alpine_discipline(context["Distance"])
        source_discipline = exact_alpine_discipline(label, source_label=True)
        _require(
            expected_date.strftime("%d.%m.%Y") in label
            and any(
                s in label
                for s in (("Men's",) if sex == "M" else ("Women's", "Ladies'"))
            )
            and expected_discipline is not None
            and expected_discipline == source_discipline,
            "source event context mismatch",
        )
        body = soup.select_one("#events-info-results")
        _require(body is not None, "source field missing")
        section = body.find_parent("section") or body
        native = {}
        for link in section.select('a.table-row[href*="athlete-biography.html"]'):
            u = urlparse(link["href"])
            q = parse_qs(u.query, keep_blank_values=True)
            key = q.get("competitorid", [""])[0]
            _require(
                u.netloc == "www.fis-ski.com"
                and q.get("sectorcode") in (["AL"], ["Al"], ["aL"], ["al"])
                and len(q.get("competitorid", [])) == 1
                and key.isdigit()
                and key not in native,
                "source native identity duplicate/invalid",
            )
            native[key] = link
        participants = event.get("source_participants", [])
        _require(
            native
            and len(native) == len(participants)
            and {p["FISCompetitorID"] for p in participants} == set(native),
            "source native coverage mismatch",
        )
        # This finite known source actor cannot become history-backed by
        # retagging producer policy/counts/CSV flags. Omission remains governed
        # by ordinary v1/v2; modeling the actor requires reviewed admission.
        finite_known_actor = (logical_date == "2026-12-18" and sex == "L"
            and rid == "131604" and any(
                p.get("FISCompetitorID") == "271386" and p.get("canonical_id") is not None
                for p in participants))
        _require(not finite_known_actor or reviewed_policy,
                 "finite known-no-history actor cannot be retagged as ordinary history")
        canonical = []
        omissions = []
        codes = set()
        for p in participants:
            key = p["FISCompetitorID"]
            link = native[key]
            code = link.select_one(
                ".g-lg-2.g-md-2.g-sm-2.hidden-xs.justify-right.gray.pr-1"
            )
            nation = link.select_one(".country__name-short")
            _require(
                code is not None
                and code.get_text(strip=True) == p.get("FisCode")
                and str(p.get("FisCode", "")).isdigit()
                and p["FisCode"] not in codes,
                "source native code mismatch",
            )
            codes.add(p["FisCode"])
            _require(
                p.get("Name")
                and p["Name"] in link.get_text(" ", strip=True)
                and nation is not None
                and nation.get_text(strip=True) == p.get("Nation"),
                "source name/nation mismatch",
            )
            cid = p.get("canonical_id")
            if cid is None:
                matches = [
                    r
                    for r in event.get("omitted_identities", [])
                    if r.get("fis_competitor_id") == key
                ]
                _require(len(matches) == 1, "omission missing/duplicate")
                r = matches[0]
                _require(
                    r.get("sex") == sex
                    and r.get("fis_code") == p["FisCode"]
                    and r.get("fis_name") == p["Name"]
                    and r.get("fis_nation") == p["Nation"]
                    and r.get("reason") in {"missing", "ambiguous"}
                    and isinstance(r.get("candidate_identities"), list)
                    and (
                        len(r["candidate_identities"]) > 1
                        if r["reason"] == "ambiguous"
                        else not r["candidate_identities"]
                    ),
                    "omission identity/reason mismatch",
                )
                omissions.append(key)
            else:
                _require(
                    isinstance(cid, str) and cid.isdigit() and cid not in canonical,
                    "modeled canonical collision/invalid ID",
                )
                canonical.append(cid)
        n, m = len(participants), len(canonical)
        known_no_history = set()
        if reviewed_policy:
            from pipelines.alpine_reviewed_identity import validate_known_event
            try:
                known_no_history = validate_known_event(event, root, logical_date)
            except (ValueError, KeyError, TypeError, OSError) as exc:
                raise IdentityQualityError("reviewed no-history evidence invalid") from exc
        _require(
            (report["policy"] == "omit-unresolved-v2" or (m > 0 and m / n >= 0.8)),
            "identified prediction pool is empty or legacy v1 coverage is below 0.8",
        )
        _require(
            event.get("athletes") == n
            and event.get("modeled_athletes") == m
            and event.get("history_matches") == m - len(known_no_history)
            and event.get("history_match_rate") == (m - len(known_no_history)) / n
            and event.get("omitted_athletes")
            == n - m
            == len(omissions)
            == len(event.get("omitted_identities", []))
            and event.get("modeled_ids") == sorted(canonical),
            "identity counts/pool mismatch",
        )
        race = [
            r
            for r in replay["races"]
            if r.get("sex") == sex and r.get("race_id") == rid
        ]
        _require(
            len(race) == 1
            and all(
                race[0].get(k) == event.get(k)
                for k in (
                    "athletes",
                    "modeled_athletes",
                    "omitted_athletes",
                    "omitted_identities",
                    "history_matches",
                    "history_match_rate",
                    *(["known_no_history_count", "known_no_history_ids", "reviewed_identity_evidence"] if reviewed_policy else []),
                )
            ),
            "replay event binding mismatch",
        )
        gender = "men" if sex == "M" else "ladies"
        rows = _rows(root / f"startlist_races_{gender}.csv")
        column = event.get("probability_column", "")
        _require(
            re.fullmatch(r"Race[1-9][0-9]*_Prob", column) is not None,
            "identity probability column invalid",
        )
        try:
            pool = [r for r in rows if float(r[column]) > 0]
        except (KeyError, ValueError) as exc:
            raise IdentityQualityError("identity CSV probability invalid") from exc
        _require(
            len(pool) == m and {r["ID"] for r in pool} == set(canonical),
            "identity CSV pool mismatch",
        )
        for p in participants:
            if p.get("canonical_id") is not None:
                matches = [r for r in pool if r["ID"] == p["canonical_id"]]
                _require(
                    len(matches) == 1
                    and matches[0].get("FISCompetitorID") == p["FISCompetitorID"]
                    and matches[0].get("FisCode") == p["FisCode"]
                    and matches[0].get("HistoryMatched", "").lower() == ("false" if p["canonical_id"] in known_no_history else "true")
                    and (p["canonical_id"] not in known_no_history or (
                        matches[0].get("IdentityMatchMethod") == "reviewed_known_identity_no_history"
                        and matches[0].get("IdentitySourceRole") == "combined_raw_metadata_only")),
                    "identity CSV native binding mismatch",
                )
        warnings.append(
            {
                "sex": sex,
                "race_id": rid,
                "discipline": context["Distance"],
                "official_athletes": n,
                "modeled_athletes": m,
                "unknown_omissions": n - m,
                "modeled_ids": sorted(canonical),
                "source_url": event["source_url"],
                "source_sha256": event["source_sha256"],
                "as_of": logical_date,
                "excluded_identities": event["omitted_identities"],
                "availability": "available" if m else "unavailable",
            }
        )
    _require(
        report["status"]
        == ("unavailable" if not any(e["modeled_athletes"] for e in warnings)
            else "warning" if any(e["unknown_omissions"] for e in warnings) else "passed"),
        "identity status mismatch",
    )
    # The independently consumed notification queue must preserve every omission,
    # including repeated athletes in distinct event contexts.
    queue_fields = (
        "sex",
        "fis_competitor_id",
        "fis_code",
        "fis_name",
        "fis_nation",
        "reason",
        "race_id",
        "source_url",
        "source_sha256",
    )
    expected_queue = []
    for event in events:
        for row in event["omitted_identities"]:
            expected_queue.append(
                {
                    **row,
                    "race_id": event["race_id"],
                    "source_url": event["source_url"],
                    "source_sha256": event["source_sha256"],
                }
            )

    def queue_fact(row):
        candidates = row["candidate_identities"]
        if isinstance(candidates, str):
            try:
                candidates = json.loads(candidates)
            except ValueError as exc:
                raise IdentityQualityError(
                    "corrupt identity review candidates"
                ) from exc
        _require(isinstance(candidates, list), "invalid identity review candidates")
        return tuple(row.get(key, "") for key in queue_fields) + (tuple(candidates),)

    actual_queue = _rows(path.parent / "unresolved_identities.csv")
    _require(
        sorted(queue_fact(r) for r in actual_queue)
        == sorted(queue_fact(r) for r in expected_queue),
        "identity notification queue does not match event omissions",
    )
    return {
        "status": report["status"],
        "report_sha256": digest,
        "events": warnings,
        "probability_scope": "conditional_on_identified_pool",
        "minimum_history_match_rate": None if report["policy"] == "omit-unresolved-v2" else 0.8,
        "coverage_schema": "nordicnumbers.alpine-prediction-coverage/v1",
        "review_queue": "reports/unresolved_identities.csv",
        "review_queue_sha256": hashlib.sha256((path.parent / "unresolved_identities.csv").read_bytes()).hexdigest(),
        "eligible_genders": [gender for sex, gender in (("M", "men"), ("L", "ladies"))
                             if any(e["sex"] == sex and e["modeled_athletes"] for e in warnings)],
    }
