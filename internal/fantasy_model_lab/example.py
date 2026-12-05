"""Runnable synthetic functional example; never historical performance evidence."""
import argparse
import copy
import csv
import hashlib
import json
import subprocess
import sys
from pathlib import Path

from pipelines.fantasy_model_lab import VERSION, RULES, components, digest, canonical


def fixture(representation='retained_aggregate_score'):
    snapshot={'schema':VERSION,'study_id':'synthetic-functional-only','weekend_id':'synthetic-weekend-1',
              'data_class':'synthetic_functional','cutoff_utc':'2026-12-04T06:00:00Z',
              'created_at':'2026-12-03T20:00:00Z','rules_version':RULES,'price_currency':'game_credits',
              'forecast_provenance':{'run_id':'synthetic-no-model-fit','code_revision':'0'*40,
                'input_snapshot_sha256':'1'*64,'producer_timestamp':'2026-12-03T19:00:00Z'},
              'forecast_representation':representation,
              'forecast_role':'original_retained_forecast' if representation=='retained_aggregate_score' else 'supplied_expected_points',
              'events':[],'athletes':[],
              'coverage':{'scope':'retained_admitted_priced_pool','market_athletes':22,'pool_athletes':18,'outside_pool':4},'availability':{}}
    for sex,event_id in [('M','1001'),('L','1002')]:
        snapshot['events'].append({'namespace':'FIS:CC','event_id':event_id,'stage':'final','sex':sex,
                                   'start_utc':'2026-12-04T10:00:00Z','discipline':'Sprint_F','competition':'WC_regular_individual'})
        for i in range(9):
            code=str((10000 if sex=='M' else 20000)+i)
            snapshot['athletes'].append({'canonical_id':'fixture-'+sex+'-'+str(i),
                'canonical_namespace':'legacy_ski_canonical_id','native':{'namespace':'FIS:CC','profile_id':str(int(code)+100000),'fis_code':code},
                'sex':sex,'name':'Synthetic '+sex+' '+str(i),'nation':'Fixture',
                'price':4000+100*i,'active':True,'is_team':False,'eligibility':'eligible',
                'aggregate_expected_points':100-i*5 if representation=='retained_aggregate_score' else None,
                'predictions':None if representation=='retained_aggregate_score' else
                    [{'event_id':event_id,'q':1,'conditional_mu':100-i*5,'known_status':'UNKNOWN'}]})
    rebind(snapshot)
    results={'schema':VERSION,'snapshot_sha256':digest(snapshot),'truth_version':'synthetic-final-v1',
             'observed_at':'2026-12-04T12:00:00Z','source_sha256':'f'*64,'rows':[]}
    for a in snapshot['athletes']:
        results['rows'].append({'canonical_id':a['canonical_id'],'sex':a['sex'],'native':copy.deepcopy(a['native']),
                               'event_id':'1001' if a['sex']=='M' else '1002','status':'CLASSIFIED','place':int(a['canonical_id'].split('-')[-1])+1})
    return snapshot,results


def rebind(snapshot):
    snapshot['availability']={role:{'component_sha256':digest(body),'source_sha256':digest(body),
        'observed_at':'2026-12-03T19:00:00Z','retained_at':'2026-12-03T19:30:00Z',
        'independent_receipt_sha256':None} for role,body in components(snapshot).items()}


def run(output):
    output=Path(output);output.mkdir(parents=True,exist_ok=False)
    snapshot,results=fixture()
    snap=output/'decision-snapshot.json';snap.write_bytes(canonical(snapshot));pin=hashlib.sha256(snap.read_bytes()).hexdigest()
    decision=output/'frozen-decisions.json'
    common=[sys.executable,'-m','pipelines.fantasy_model_lab']
    subprocess.run(common+['select','--snapshot',str(snap),'--snapshot-sha256',pin,'--output',str(decision)],check=True,timeout=30)
    # Truth is materialized only after the decision artifact exists and is pinned.
    decision_pin=hashlib.sha256(decision.read_bytes()).hexdigest()
    truth=output/'results.json';truth.write_bytes(canonical(results));truth_pin=hashlib.sha256(truth.read_bytes()).hexdigest()
    report=output/'evaluation.json'
    subprocess.run(common+['evaluate','--snapshot',str(snap),'--snapshot-sha256',pin,
                          '--decision',str(decision),'--decision-sha256',decision_pin,
                          '--results',str(truth),'--results-sha256',truth_pin,
                          '--hindsight','--output',str(report)],check=True,timeout=30)
    x=json.loads(report.read_text())
    with (output/'paired-metrics.csv').open('x',newline='') as handle:
        writer=csv.DictWriter(handle,fieldnames=['weekend_id','data_class','strategy','status','actual_points','known_subtotal','unknown_events','cost','paired_model_minus_price'])
        writer.writeheader()
        for strategy,team in x['teams'].items():
            writer.writerow({'weekend_id':x['weekend_id'],'data_class':x['data_class'],'strategy':strategy,
                'status':team['status'],'actual_points':team['total'],'known_subtotal':team['known_subtotal'],
                'unknown_events':team['unknown_events'],'cost':team['cost'],'paired_model_minus_price':x['paired_model_minus_price']})
    print(json.dumps({'synthetic_only':True,'report':str(report),
        'paired_model_minus_price':x['paired_model_minus_price'],'historical_skill_claim':False}))

if __name__=='__main__':
    parser=argparse.ArgumentParser(description=__doc__);parser.add_argument('--output',required=True,type=Path)
    run(parser.parse_args().output)
