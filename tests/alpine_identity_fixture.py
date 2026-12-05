"""Small synthetic official field: four known identities and one unresolved."""

import csv
import hashlib
import json
from datetime import date


def write_fixture(root, logical_date="2026-11-21"):
    reports = root / "reports"
    reports.mkdir(parents=True, exist_ok=True)
    context = dict(
        Date=date.fromisoformat(logical_date).strftime("%m/%d/%Y"),
        Startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=AL&raceid=999",
        Sex="L",
        City="Test",
        Country="Norway",
        Distance="Slalom",
        Period="1",
        Championship="0",
        Race="1",
    )
    participants = [
        dict(
            ID=str(100 + i),
            FISCompetitorID=str(100 + i),
            FisCode=str(1000 + i),
            Name=f"Athlete {i}",
            Nation="NOR",
            canonical_id=str(i) if i <= 4 else None,
        )
        for i in range(1, 6)
    ]
    html = f'<select id="raceid"><option selected value="999">{date.fromisoformat(logical_date).strftime("%d.%m.%Y")} Ladies\' Slalom</option></select><section><div id="events-info-results">'
    for p in participants:
        html += f'<a class="table-row" href="https://www.fis-ski.com/DB/general/athlete-biography.html?sectorcode=AL&amp;competitorid={p["FISCompetitorID"]}"><div class="g-lg-2 g-md-2 g-sm-2 hidden-xs justify-right gray pr-1">{p["FisCode"]}</div><span class="athlete-name">{p["Name"]}</span><span class="country__name-short">NOR</span></a>'
    raw = (html + "</div></section>").encode()
    source = reports / "sources/L-999.html"
    source.parent.mkdir(exist_ok=True)
    source.write_bytes(raw)
    omission = dict(
        sex="L",
        fis_competitor_id="105",
        fis_code="1005",
        fis_name="Athlete 5",
        fis_nation="NOR",
        reason="missing",
        candidate_identities=[],
    )
    event = dict(
        sex="L",
        race_id="999",
        probability_column="Race1_Prob",
        schedule_context=context,
        source_url=context["Startlist"],
        source_file="reports/sources/L-999.html",
        source_sha256=hashlib.sha256(raw).hexdigest(),
        source_bytes=len(raw),
        source_participants=participants,
        modeled_ids=["1", "2", "3", "4"],
        athletes=5,
        modeled_athletes=4,
        omitted_athletes=1,
        omitted_identities=[omission],
        history_matches=4,
        history_match_rate=0.8,
    )
    report = dict(
        schema_version="nordicnumbers.alpine-prediction-identity/v1",
        logical_date=logical_date,
        status="warning",
        policy="omit-unresolved-v1",
        prediction_eligible=True,
        accepted_histories_modified=False,
        events=[event],
    )
    path = reports / "prediction-identity-report.json"
    path.write_text(json.dumps(report))
    replay = dict(
        status="passed",
        logical_date=logical_date,
        publication={"status": "disabled"},
        prediction_identity_policy=report["policy"],
        prediction_identity_report_sha256=hashlib.sha256(path.read_bytes()).hexdigest(),
        races=[
            dict(
                event,
                source="historical_result_proxy",
                result_fields_in_prediction_input=False,
            )
        ],
    )
    (reports / "replay.json").write_text(json.dumps(replay))
    (reports / "actual-results.json").write_text("[]")

    def csvfile(path, rows):
        with path.open("w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=list(rows[0]))
            w.writeheader()
            w.writerows(rows)

    csvfile(root / "races.csv", [context])
    csvfile(
        root / "startlist_races_ladies.csv",
        [
            dict(
                ID=p["canonical_id"],
                FISCompetitorID=p["FISCompetitorID"],
                FisCode=p["FisCode"],
                HistoryMatched="True",
                Race1_Prob=1,
            )
            for p in participants[:4]
        ],
    )
    csvfile(
        reports / "unresolved_identities.csv",
        [
            dict(
                omission,
                candidate_identities="[]",
                race_id="999",
                source_url=context["Startlist"],
                source_sha256=event["source_sha256"],
            )
        ],
    )
    return path
