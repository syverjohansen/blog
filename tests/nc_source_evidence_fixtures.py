"""Synthetic source files for the mandatory v2 proof; never reads production data."""
import csv
import hashlib
import io
import json
from collections import Counter, defaultdict


def official_row(category, race, native_id, canonical_id, *, name=None, nation="NOR", team_name="", leg=""):
    sex = "Mixed" if category.startswith("mixed") else "L" if category.startswith("ladies") else "M"
    kind = "team_sprint" if category.endswith("team_sprint") else "team" if "team" in category else "individual"
    row = dict(logical_date="2026-02-10", sex=sex, event_kind=kind, race=str(race), city="Predazzo", country="Italy",
               distance="10", race_type=("Team Sprint" if kind=="team_sprint" else "Team" if kind=="team" else "Individual Compact" if sex=="L" else "Individual"), source_order=str(native_id), team_name=team_name,
               team_nation=nation if team_name else "", member_order=str(leg), fis_competitor_id=str(native_id),
               fis_code=str(700000 + int(native_id)), name=name or f"Athlete {native_id}", birth_year="2000", nation=nation,
               source_url="https://www.fis-ski.com/DB/general/results.html?sectorcode=NK&raceid=1", source_sha256="a" * 64)
    mapped = None if canonical_id is None else dict(row, canonical_athlete_id=str(canonical_id), canonical_name=row["name"],
                                                   canonical_nation=nation, canonical_sex="L" if sex=="L" else "M",
                                                   identity_match_method="synthetic")
    return row, mapped


def attach_sources(root, report, pairs):
    for row, mapped_row in pairs:
        row["logical_date"] = report["logical_date"]
        if mapped_row is not None: mapped_row["logical_date"] = report["logical_date"]
    official = [r for r, _ in pairs]
    mapped = [r for _, r in pairs if r is not None]
    missing = [r for r, m in pairs if m is None]
    incomplete = {(r["sex"], r["event_kind"], r["race"], r["team_nation"], r["team_name"])
                  for r in missing if r["event_kind"] != "individual"}
    usable = [r for r in mapped if (r["sex"], r["event_kind"], r["race"], r["team_nation"], r["team_name"]) not in incomplete]
    usable_keys = {(r["sex"], r["event_kind"], r["race"], r["fis_competitor_id"]) for r in usable}
    unresolved = {}
    for row in missing:
        unresolved[row["sex"], row["fis_competitor_id"]] = dict(event_sex=row["sex"], fis_competitor_id=row["fis_competitor_id"],
            fis_code=row["fis_code"], fis_name=row["name"], fis_nation=row["nation"], reason="missing", candidate_identities="")
    def encode(rows, fields):
        out = io.StringIO(newline=""); writer = csv.DictWriter(out, fieldnames=fields, lineterminator="\n")
        writer.writeheader(); writer.writerows(rows); return out.getvalue().encode()
    acquired = encode(official, list(official[0]))
    report.update(schema_version="nordicnumbers.nordic-combined-startlist-normalization/v2",
                  input_sha256=hashlib.sha256(acquired).hexdigest(), entrant_rows=len(official), mapped_rows=len(mapped),
                  usable_rows=len(usable), unresolved_identities=len(unresolved), accepted_startlists_modified=False,
                  prediction_eligible=bool(usable), match_methods=dict(Counter(r["identity_match_method"] for r in mapped)))
    events = defaultdict(list)
    for row in official: events[row["sex"], row["event_kind"], row["race"]].append(row)
    coverage = []
    for (sex, kind, race), members in sorted(events.items()):
        label = "mixed" if sex=="Mixed" else "men" if sex=="M" else "ladies"
        category = label if kind=="individual" else f"{label}_{kind}"
        count = sum((r["sex"], r["event_kind"], r["race"], r["fis_competitor_id"]) in usable_keys for r in members)
        coverage.append(dict(sex=sex, event_kind=kind, race=race, category=category, official_rows=len(members),
                             modeled_rows=count, omitted_rows=len(members)-count, coverage_ratio=count/len(members)))
    report["coverage"] = coverage
    report["omissions"] = [dict(type="unresolved_identity" if m is None else "incomplete_team", sex=r["sex"],
        event_kind=r["event_kind"], race=r["race"], fis_competitor_id=r["fis_competitor_id"], fis_code=r["fis_code"],
        fis_name=r["name"], prediction_status="unknown", omitted_from_prediction=True)
        for r,m in pairs if (r["sex"],r["event_kind"],r["race"],r["fis_competitor_id"]) not in usable_keys]
    report["status"] = ("ready_with_warnings" if report["omissions"] else "ready") if usable else "blocked"
    for label, metadata in report["outputs"].items():
        metadata["race_count"] = sum(e["category"]==label and e["modeled_rows"]>0 for e in coverage)
    acquisition = dict(schema_version="nordicnumbers.nordic-combined-startlist-acquisition/v1", logical_date=report["logical_date"],
                       status="ready", prediction_eligible=True, startlists_sha256=report["input_sha256"])
    proof = {"acquired": ("source-evidence/acquired-startlists.csv", acquired),
             "acquisition": ("source-evidence/acquisition-report.json", json.dumps(acquisition).encode()),
             "mapped": ("mapped_startlists.csv", encode(mapped, list(mapped[0]) if mapped else list(official[0])+["canonical_athlete_id", "canonical_name", "canonical_nation", "canonical_sex", "identity_match_method"])),
             "unresolved": ("unresolved_identities.csv", encode(list(unresolved.values()), ["event_sex", "fis_competitor_id", "fis_code", "fis_name", "fis_nation", "reason", "candidate_identities"]))}
    report["source_evidence"] = {}
    for role, (filename, data) in proof.items():
        path = root / filename; path.parent.mkdir(parents=True, exist_ok=True); path.write_bytes(data)
        report["source_evidence"][role] = dict(file=filename, bytes=len(data), sha256=hashlib.sha256(data).hexdigest())
    return report


def save_sources(report, normalization_root, run_root):
    from pipelines.nordic_combined_startlist_evidence import SAVED_FILES
    bindings = []
    for role, spec in report["source_evidence"].items():
        data = (normalization_root / spec["file"]).read_bytes()
        path = run_root / SAVED_FILES[role]; path.parent.mkdir(parents=True, exist_ok=True); path.write_bytes(data)
        bindings.append(dict(role=role, file=SAVED_FILES[role], bytes=len(data), sha256=hashlib.sha256(data).hexdigest()))
    return bindings
