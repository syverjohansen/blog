"""Independent saved daily-XC field verifier. No histories or model execution."""
from __future__ import annotations
import csv
import hashlib
import io
import json
import math
from pathlib import Path
from urllib.parse import parse_qs, urlparse
from bs4 import BeautifulSoup

SCHEMA = "nordicnumbers.cross-country-daily-field/v1"
SOURCE_FIELDS = ("fis_competitor_id", "fis_code", "fis_name", "fis_nation", "source_order")
REVIEW_FIELDS = ("sex", "fis_competitor_id", "fis_code", "fis_name", "fis_nation", "reason", "race_id", "source_url", "source_sha256", "candidate_identities")


class DailyFieldEvidenceError(ValueError):
    pass


def _source_rows(data):
    soup=BeautifulSoup(data.decode("utf-8-sig"),"html.parser"); anchors=soup.select("a.table-row"); rows=[]; seen=set()
    if not anchors: raise DailyFieldEvidenceError("empty official source")
    for index, row in enumerate(anchors,1):
        query=parse_qs(urlparse(row.get("href","")).query); native=query.get("competitorid",[""])[0]
        name=row.select_one(".athlete-name") or row.select_one("div.g-lg-18.g-md-18.g-sm-16.g-xs-16.justify-left.bold") or row.select_one("div.g-lg-12.g-md-12.g-sm-11.g-xs-8.justify-left.bold")
        nation=row.select_one(".country__name-short"); code=row.select_one(".justify-right.gray.pr-1")
        if (query.get("sectorcode") not in (["CC"], ["Cc"], ["cC"], ["cc"]) or not native.isascii() or not native.isdigit() or int(native)<1
                or native in seen or name is None or nation is None or not name.get_text(strip=True) or not nation.get_text(strip=True)):
            raise DailyFieldEvidenceError("malformed/duplicate official source row")
        seen.add(native)
        rows.append(dict(fis_competitor_id=native,fis_code=code.get_text(strip=True) if code else "",
                         fis_name=" ".join(name.get_text().split()),fis_nation=nation.get_text(strip=True),source_order=str(index)))
    return rows


def _csv(data, required):
    reader=csv.DictReader(io.StringIO(data.decode("utf-8-sig"),newline="")); fields=reader.fieldnames or []
    if len(set(fields))!=len(fields) or not set(required)<=set(fields): raise DailyFieldEvidenceError("missing/duplicate evidence CSV header")
    rows=list(reader)
    if any(None in r or any(v is None for v in r.values()) for r in rows): raise DailyFieldEvidenceError("evidence CSV width differs")
    return fields,rows


def verify_field(report_path, logical_date, *, model_data_root=None, model_schedule=None):
    report_path=Path(report_path); root=report_path.parent.resolve(); report_bytes=report_path.read_bytes(); report=json.loads(report_bytes)
    if (report.get("schema_version")!=SCHEMA or report.get("logical_date")!=logical_date.isoformat()
            or report.get("prediction_eligible") is not True or report.get("status") not in {"ready","ready_with_warnings"}):
        raise DailyFieldEvidenceError("daily field is not prediction eligible")
    def consume(spec, expected):
        if (not isinstance(spec,dict) or set(spec)!={"file","bytes","sha256"} or spec["file"]!=expected
                or type(spec["bytes"]) is not int or spec["bytes"]<0):
            raise DailyFieldEvidenceError("invalid closed daily evidence descriptor")
        path=root/expected
        if path.is_symlink() or not path.is_file() or root not in path.resolve().parents: raise DailyFieldEvidenceError("missing/outside daily proof path")
        data=path.read_bytes()
        if len(data)!=spec["bytes"] or hashlib.sha256(data).hexdigest()!=spec["sha256"]: raise DailyFieldEvidenceError("consumed daily proof bytes differ")
        return data
    schedule=consume(report.get("official_schedule"),"official-schedule.csv")
    fields, scheduled=_csv(schedule,("Date","Sex","City","Country","Distance","Technique","Race","Startlist"))
    events=report.get("events")
    if not isinstance(events,list) or len(events)!=len(scheduled) or not events: raise DailyFieldEvidenceError("official event membership differs")
    pools={}; active=[]; expected_reviews=[]; native_outcomes={}; source_bindings=[]; seen=set(); event_ids={}
    for index,(event,race) in enumerate(zip(events,scheduled),1):
        query=parse_qs(urlparse(race["Startlist"]).query); rid=query.get("raceid",[""])[0]
        parsed=urlparse(race["Startlist"])
        if (parsed.scheme!="https" or parsed.hostname not in {"www.fis-ski.com","fis-ski.com"}
                or query.get("sectorcode")!=["CC"] or not rid.isascii() or not rid.isdigit() or int(rid)<1
                or rid in seen or type(event.get("index")) is not int or event.get("index")!=index or event.get("sex")!=race["Sex"]
                or event.get("race_id")!=rid or event.get("schedule")!=race or race["Sex"] not in {"M","L"}
                or race["Distance"] in {"Rel","Ts","Mix"}):
            raise DailyFieldEvidenceError("official event/source metadata differs")
        from datetime import datetime
        dates=[]
        for fmt in ("%Y-%m-%d","%m/%d/%Y"):
            try: dates.append(datetime.strptime(race["Date"],fmt).date())
            except ValueError: pass
        if dates!=[logical_date]: raise DailyFieldEvidenceError("official event date differs")
        seen.add(rid)
        body=consume(event.get("source"),f"sources/{index}-{rid}.html")
        if not body or len(body)>16*1024*1024: raise DailyFieldEvidenceError("invalid official source size")
        official=_source_rows(body)
        mapping_bytes=consume(event.get("mapping"),f"mappings/{index}-{rid}.csv")
        _, mappings=_csv(mapping_bytes,(*SOURCE_FIELDS,"status","canonical_id","canonical_name","canonical_nation","reason"))
        if len(mappings)!=len(official): raise DailyFieldEvidenceError("mapping lost official source rows")
        modeled=[]; omissions=[]; ids=set(); sex=race["Sex"]; gender="men" if sex=="M" else "ladies"
        for source,row in zip(official,mappings):
            if {k:row[k] for k in SOURCE_FIELDS}!=source: raise DailyFieldEvidenceError("mapped source identity differs")
            key=sex,row["fis_competitor_id"]
            signature=(row["status"],row["canonical_id"])
            if key in native_outcomes and native_outcomes[key]!=signature: raise DailyFieldEvidenceError("one native is both unresolved and modeled or changes canonical ID")
            native_outcomes[key]=signature
            if row["status"]=="modeled":
                if (not row["canonical_id"] or not row["canonical_name"] or row["canonical_id"] in ids or row["reason"]):
                    raise DailyFieldEvidenceError("invalid/duplicate accepted canonical member")
                ids.add(row["canonical_id"]); modeled.append(row)
            elif row["status"]=="omitted":
                if row["canonical_id"] or row["canonical_name"] or row["canonical_nation"] or not row["reason"]:
                    raise DailyFieldEvidenceError("omitted identity invents a canonical value or lacks reason")
                omissions.append({**{k:row[k] for k in SOURCE_FIELDS if k!="source_order"},"sex":sex,"reason":row["reason"],
                    "prediction_status":"unknown","omitted_from_prediction":True,"race_id":rid,"source_url":race["Startlist"],
                    "source_sha256":event["source"]["sha256"],"candidate_identities":[]})
            else: raise DailyFieldEvidenceError("unknown identity classification")
        event_ids[index] = set(ids)
        expected=dict(official_rows=len(official),modeled_rows=len(modeled),omitted_rows=len(omissions),coverage_ratio=len(modeled)/len(official))
        for name,value in expected.items():
            if ((name!="coverage_ratio" and type(event.get(name)) is not int)
                    or name=="coverage_ratio" and (type(event.get(name)) not in {int,float} or not math.isfinite(event[name]))
                    or event.get(name)!=value):
                raise DailyFieldEvidenceError("official denominator/coverage differs")
        if event.get("omitted_identities")!=omissions: raise DailyFieldEvidenceError("typed omissions differ from source partition")
        expected_reviews.extend({k:json.dumps(v) if isinstance(v,list) else str(v) for k,v in row.items() if k in REVIEW_FIELDS} for row in omissions)
        if modeled:
            ordinal=1+sum(e["sex"]==sex for e in active)
            expected_sheet=f"{'Men' if sex=='M' else 'Ladies'} Race {ordinal}"
            if event.get("model_sheet")!=expected_sheet: raise DailyFieldEvidenceError("usable event sheet differs")
            active.append(event)
            pool=pools.setdefault(gender,{})
            for row in modeled:
                prior = pool.get(row["canonical_id"])
                if prior is not None and any(prior[k] != row[k] for k in ("canonical_name", "canonical_nation")):
                    raise DailyFieldEvidenceError("canonical metadata differs across official events")
                pool.setdefault(row["canonical_id"], row)
        elif event.get("model_sheet") is not None: raise DailyFieldEvidenceError("empty event invents a model sheet")
        source_bindings.extend([event["source"],event["mapping"]])
    sidecar=consume(report.get("review_sidecar"),"unresolved_identities.csv")
    _,reviews=_csv(sidecar,REVIEW_FIELDS)
    if reviews!=expected_reviews or type(report.get("review_rows")) is not int or report["review_rows"]!=len(reviews):
        raise DailyFieldEvidenceError("review sidecar differs from exact event omissions")
    if (report["status"]=="ready_with_warnings")!=bool(reviews): raise DailyFieldEvidenceError("field uncertainty status differs")
    model_bytes=consume(report.get("model_schedule"),"model-schedule.csv")
    model_fields, model_rows=_csv(model_bytes,fields)
    if model_fields!=fields or model_rows!=[e["schedule"] for e in active] or not active:
        raise DailyFieldEvidenceError("usable schedule differs from source partition")
    if model_schedule is not None and Path(model_schedule).read_bytes()!=model_bytes: raise DailyFieldEvidenceError("actual model schedule differs")
    candidates=report.get("candidates")
    if not isinstance(candidates,dict) or set(candidates)!=set(pools): raise DailyFieldEvidenceError("candidate gender pool differs")
    for gender,pool in pools.items():
        data=consume(candidates[gender],f"candidates/startlist_races_{gender}.csv")
        _,rows=_csv(data,("ID","Skier","Nation","In_FIS_List"))
        by_id={str(row["ID"]).removesuffix(".0"):row for row in rows}
        if len(by_id)!=len(rows) or set(by_id)!=set(pool): raise DailyFieldEvidenceError("candidate accepted identity set differs")
        selected=[e for e in active if ("men" if e["sex"]=="M" else "ladies")==gender]
        for aid,row in by_id.items():
            if (row["Skier"]!=pool[aid]["canonical_name"] or row["Nation"]!=pool[aid]["canonical_nation"]
                    or row["In_FIS_List"]!="True"):
                raise DailyFieldEvidenceError("candidate identity metadata differs")
            for i,event in enumerate(selected,1):
                expected=1.0 if aid in event_ids[event["index"]] else 0.0
                if float(row.get(f"Race{i}_Prob","nan"))!=expected: raise DailyFieldEvidenceError("candidate official membership differs")
        if model_data_root is not None and (Path(model_data_root)/f"startlist_races_{gender}.csv").read_bytes()!=data:
            raise DailyFieldEvidenceError("actual candidate bytes differ")
    source_bindings += [report["official_schedule"],report["review_sidecar"],report["model_schedule"],*report["candidates"].values()]
    return {"report":report,"report_sha256":hashlib.sha256(report_bytes).hexdigest(),
            "candidate_identities":{gender:{aid:{"Skier":row["canonical_name"],"Nation":row["canonical_nation"]} for aid,row in pool.items()} for gender,pool in pools.items()},"active_events":active,"event_candidate_ids":{e["model_sheet"]:event_ids[e["index"]] for e in active},"candidate_ids":{k:set(v) for k,v in pools.items()},
            "source_bindings":source_bindings,"model_schedule_bytes":model_bytes}
