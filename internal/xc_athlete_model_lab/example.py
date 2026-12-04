"""Tiny synthetic empirical-participation example; not historical evidence."""
import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import sys
from pipelines.model_lab import canonical, digest
from pipelines.xc_athlete_model_lab import SCHEMA, PROTOCOL_SHA256
from pipelines.xc_existing_quota_bridge import PRODUCTION


def fixture():
    meetings=[];records=[]
    def meeting(mid,day,offers,classification='ordinary_WC'):
        source_ids=[p+'-'+stage for parents in offers.values() for p in parents for stage in ('qualification','final')]
        meetings.append({'meeting_id':mid,'season':2026,'start_date':day,'end_date':day,
            'source_event_ids':source_ids,'sex':'L','type_offers':offers,'offered_types_complete':True,
            'normal_WC_classification':classification,'source_sha256':'1'*64,
            'available_at_or_unknown':day+'T23:00:00Z','classification_evidence':'2'*64})
    def record(mid,day,parent,typ,started,status,stage='final',proof=None):
        records.append({'canonical_id_string':'fixture:A','sex':'L','meeting_id':mid,'parent_competition_id':parent,
            'source_event_id':parent+'-'+stage,'stage':stage,'type':typ,'date':day,
            'started_tristate':started,'status':status,'negative_or_completeness_evidence':proof,
            'source_sha256':'3'*64,'available_at_or_unknown':day+'T23:00:00Z'})
    for i,day in enumerate(('2026-01-03','2026-01-10','2026-01-17','2026-01-24','2026-01-31','2026-02-07'),1):
        offers={'Distance_C':['d'+str(i)]}
        if i!=4:offers['Sprint_F']=['s'+str(i)]
        meeting('m'+str(i),day,offers,'Worlds' if i==5 else 'ordinary_WC')
        record('m'+str(i),day,'d'+str(i),'Distance_C',i!=6,'CLASSIFIED' if i!=6 else 'DNS',proof='4'*64 if i==6 else None)
        if i==1:
            record('m1',day,'s1','Sprint_F',True,'CLASSIFIED','qualification')
            record('m1',day,'s1','Sprint_F',False,'DNS',proof='4'*64)
        elif i!=4:
            unknown=i==3
            record('m'+str(i),day,'s'+str(i),'Sprint_F',None if unknown else False,'UNKNOWN' if unknown else 'DNS',proof=None if unknown else '4'*64)
    targets=[]
    for i,(name,scope,q) in enumerate((('A','positive_weekend',.3),('B','unknown',.4),('C','explicit_event',.6),('D','complete_country_out',.2))):
        targets.append({'canonical_id_string':'fixture:'+name,'sex':'L','event_id':'9001','meeting_id':'target',
            'type':'Sprint_F','nation':'Sweden','national_selection_scope':scope,
            'selection_source_sha256':None if scope=='unknown' else '5'*64,
            'selection_available_at':None if scope=='unknown' else '2026-12-03T12:00:00Z',
            'event_known_mask':{'official':None,'announced':1 if name=='C' else None,'complete_out':name=='D'},
            'official_precedence':False,'baseline_raw_q':q,'conditional_mu':60+i*5,
            'model_receipt_sha256':'6'*64,'history_receipt_sha256':'7'*64,'identity_receipt_sha256':'8'*64,
            'native':{'namespace':'FIS:CC','profile_id':str(100+i),'fis_code':str(10000+i)},
            'start_at':'2026-12-04T10:00:00Z'})
    data={'schema':SCHEMA,'protocol_sha256':PROTOCOL_SHA256,'study_id':'synthetic-only',
        'source_revision':'0'*40,'logical_date':'2026-12-04','information_cutoff_at':'2026-12-04T06:00:00Z',
        'baseline_clock':'logical_date','target_meeting_start':'2026-12-04','target_meeting_id':'target',
        'vintage_class':'synthetic_functional','split':'development','split_registration_sha256':'9'*64,
        'registry_sha256':digest(meetings),'production_source_sha256':hashlib.sha256(PRODUCTION.read_bytes()).hexdigest(),
        'meeting_records':meetings,'athlete_competition_records':records,'target_rows':targets,
        'quota_vectors':[{'event_id':'9001','sex':'L','nation':'Sweden','complete':True,'source_sha256':'a'*64,
             'available_at':'2026-12-03T10:00:00Z','shared_event_quota':2,'max_nation_starters':4,
             'members':[{'canonical_id_string':t['canonical_id_string'],'personal_quota':0} for t in targets]}]}
    return data


def run(output):
    output=Path(output);output.mkdir(parents=True,exist_ok=False)
    data=fixture();path=output/'input.json';path.write_bytes(canonical(data));pin=hashlib.sha256(path.read_bytes()).hexdigest()
    frozen=output/'frozen-forecast.json'
    subprocess.run([sys.executable,'-m','pipelines.xc_athlete_model_lab','forecast','--input',str(path),'--sha256',pin,'--output',str(frozen)],check=True,timeout=30)
    value=json.loads(frozen.read_text())
    truth={'forecast_sha256':digest(value),'source_sha256':'b'*64,'observed_at':'2026-12-04T12:00:00Z','rows':[]}
    for i,target in enumerate(data['target_rows']):
        truth['rows'].append({'canonical_id_string':target['canonical_id_string'],'sex':'L','event_id':'9001',
            'native':target['native'],'status':'CLASSIFIED' if i<3 else 'DNS','started':i<3,'place':i+1 if i<3 else None})
    actual=output/'truth.json';actual.write_bytes(canonical(truth));actual_pin=hashlib.sha256(actual.read_bytes()).hexdigest()
    subprocess.run([sys.executable,'-m','pipelines.xc_athlete_model_lab','evaluate','--forecast',str(frozen),
        '--forecast-sha256',hashlib.sha256(frozen.read_bytes()).hexdigest(),'--truth',str(actual),'--truth-sha256',actual_pin,
        '--output',str(output/'metrics.json')],check=True,timeout=30)
    print(json.dumps({'synthetic_only':True,'fits':0,'draws':0,'output':str(output)}))

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--output',required=True,type=Path);run(p.parse_args().output)
