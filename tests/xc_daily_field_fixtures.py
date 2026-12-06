"""Tiny independent public-field witness writer; no Ski or model imports."""
import csv
import io
import json
import hashlib
from pathlib import Path


def field_fixture(root, day, *, unknown=True, known_id="123", sex="M", distance="Sprint", technique="C"):
    root.mkdir(parents=True,exist_ok=True)
    def retain(name,data):
        path=root/name;path.parent.mkdir(parents=True,exist_ok=True);path.write_bytes(data)
        return dict(file=name,bytes=len(data),sha256=hashlib.sha256(data).hexdigest())
    def table(rows,fields):
        out=io.StringIO(newline="");writer=csv.DictWriter(out,fieldnames=fields,lineterminator="\n");writer.writeheader();writer.writerows(rows);return out.getvalue().encode()
    race=dict(Date=day.isoformat(),Sex=sex,City="Ruka",Country="FIN",Distance=distance,Technique=technique,Race="1",Startlist="https://www.fis-ski.com/DB/general/results.html?sectorcode=CC&raceid=1")
    data=table([race],list(race));official_schedule=retain("official-schedule.csv",data);model_schedule=retain("model-schedule.csv",data)
    source_rows=[dict(fis_competitor_id="1",fis_code="10001",fis_name="Example Skier",fis_nation="Norway",source_order="1")]
    if unknown:source_rows.append(dict(fis_competitor_id="2",fis_code="10002",fis_name="Unknown Athlete",fis_nation="NOR",source_order="2"))
    body=("<html>"+"".join(f'<a class="table-row" href="https://www.fis-ski.com/DB/general/biographies.html?sectorcode=CC&amp;competitorid={r["fis_competitor_id"]}"><div class="athlete-name">{r["fis_name"]}</div><span class="country__name-short">{r["fis_nation"]}</span><div class="justify-right gray pr-1">{r["fis_code"]}</div></a>' for r in source_rows)+"</html>").encode()
    source=retain("sources/1-1.html",body);mapped=[];omissions=[];reviews=[]
    for index,row in enumerate(source_rows):
        modeled=index==0
        mapped.append(dict(row,status="modeled" if modeled else "omitted",canonical_id=known_id if modeled else "",canonical_name="Example Skier" if modeled else "",canonical_nation="Norway" if modeled else "",reason="" if modeled else "No accepted identity"))
        if not modeled:
            omission={k:v for k,v in row.items() if k!="source_order"};omission.update(sex=sex,reason="No accepted identity",prediction_status="unknown",omitted_from_prediction=True,race_id="1",source_url=race["Startlist"],source_sha256=source["sha256"],candidate_identities=[])
            omissions.append(omission)
            reviews.append({k:json.dumps(v) if isinstance(v,list) else v for k,v in omission.items() if k not in {"prediction_status","omitted_from_prediction"}})
    mapping=retain("mappings/1-1.csv",table(mapped,list(mapped[0])))
    review_fields=["sex","fis_competitor_id","fis_code","fis_name","fis_nation","reason","race_id","source_url","source_sha256","candidate_identities"]
    sidecar=retain("unresolved_identities.csv",table(reviews,review_fields))
    gender="men" if sex=="M" else "ladies"
    candidate=retain(f"candidates/startlist_races_{gender}.csv",table([dict(ID=known_id,Skier="Example Skier",Nation="Norway",In_FIS_List="True",Race1_Prob="1.0")],["ID","Skier","Nation","In_FIS_List","Race1_Prob"]))
    event=dict(index=1,race_id="1",sex=sex,schedule=race,source=source,mapping=mapping,official_rows=len(source_rows),modeled_rows=1,omitted_rows=int(unknown),coverage_ratio=1/len(source_rows),model_sheet=f"{'Men' if sex=='M' else 'Ladies'} Race 1",omitted_identities=omissions)
    report=dict(schema_version="nordicnumbers.cross-country-daily-field/v1",logical_date=day.isoformat(),status="ready_with_warnings" if unknown else "ready",prediction_eligible=True,official_schedule=official_schedule,model_schedule=model_schedule,review_rows=len(reviews),review_sidecar=sidecar,events=[event],candidates={gender:candidate})
    path=root/"report.json";path.write_text(json.dumps(report));return path
