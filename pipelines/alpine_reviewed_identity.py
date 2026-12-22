"""Finite AL/L131604 reviewed identity transport; never creates history/state.

The mathematical no-history branch belongs to the unchanged legacy R model.
This module distinguishes physical identity from prior-history membership.
"""
from pathlib import Path
import csv
import hashlib
import json

POLICY = 'reviewed-known-identities-v1'
PINS = {
 'proposal.json': '0ffb16a941fc22f8ff1e922390736143857adc1fb1b5075078193cfbc19ba44d',
 'membership.json': '38498a4a29903e69880209d48b69583be2e6fa8a8e90a6e0176efa8d31e30cac',
 'physical-verdict.json': 'bce4f261cc10099057ff4815e1b09179d37c45e176dfeee912f9055a339b6bfa',
}
EXPECTED = {
 '212707': ('25210','MORENO Cande','AND','2000','3777','Cande Moreno Becerra','accepted_chrono_and_combined_raw_metadata'),
 '271386': ('516884','WENGER Fabienne','SUI','2006','5935','Fabienne Wenger','combined_raw_metadata_only'),
}

def require(ok, why):
 if not ok: raise ValueError(why)

def load_evidence(root):
 root = Path(root)
 values = {}
 for name, digest in PINS.items():
  path = root/name
  require(path.is_file() and not path.is_symlink(), 'reviewed identity evidence missing')
  data = path.read_bytes()
  require(len(data) <= 65536 and hashlib.sha256(data).hexdigest() == digest, 'reviewed identity evidence digest differs')
  values[name] = json.loads(data)
 proposal, membership, verdict = (values[n] for n in PINS)
 require(verdict['overall'] == 'CLEAR_BOTH_PHYSICAL_IDENTITY_ONLY', 'physical identity review absent')
 require(membership['cutoff_exclusive']=='2026-12-18' and membership['eof_verified'] is True,
         'strict-prior membership authority differs')
 require(len(proposal['records'])==2, 'duplicate/extra reviewed record')
 records = {r['fis_competitor_id']: r for r in proposal['records']}
 require(len(verdict.get('rows',[]))==2 and verdict.get('adoption_authorized') is False and verdict.get('prediction_admission_cleared') is False, 'physical-only authority boundary differs')
 decisions={r['native']:r for r in verdict['rows']}
 require(set(decisions)==set(EXPECTED), 'physical review actor coverage differs')
 require(set(records)==set(EXPECTED), 'exact two reviewed records required')
 for native, expected in EXPECTED.items():
  r=records[native]
  require(r['sex']=='L' and r['sector']=='AL' and r['provider']=='FIS' and
      tuple(r[k] for k in ('fis_code','fis_name','fis_nation','source_year','canonical_id','canonical_name','source_role')) == expected,
      'typed physical source conjunction differs')
  decision=decisions[native]
  require((decision.get('sex'),decision.get('code'),decision.get('existing_local_id'),decision.get('canonical_name_preserved'),decision.get('source_role')) == ('L',r['fis_code'],r['canonical_id'],r['canonical_name'],r['source_role']), 'external physical decision differs')
 return records, membership

def resolve_field(normal, participants, history, aliases, evidence_root):
 records, membership = load_evidence(evidence_root)
 participants = list(participants)
 by_native = {str(p['FISCompetitorID']):p for p in participants}
 require(len(by_native)==len(participants), 'duplicate native participant')
 require(set(EXPECTED) <= set(by_native), 'reviewed source participant missing')
 for native, r in records.items():
  p=by_native[native]
  require(tuple(str(p.get(k,'')) for k in ('FisCode','Name','Nation','Year')) ==
      tuple(r[k] for k in ('fis_code','fis_name','fis_nation','source_year')), 'reviewed field conjunction differs')
 ids=history['ID'].map(normal.normalize_id)
 moreno=history.loc[ids=='3777']
 wenger=history.loc[ids=='5935']
 require(len(moreno)==33 and set(moreno['Skier'].dropna().map(lambda x:str(x).strip()))=={'Cande Moreno Becerra'}, 'actual Moreno history differs')
 require(wenger.empty, 'known-no-history actor now has history; requalify separately')
 require(membership['copied_input_sha256']=='bfcd8cc786db2c31fc1c9df8018b70e93c573bdbc1287075e8c9a848aede78c3', 'membership input changed')
 # Extend only this invocation's alias map. Original accepted CSV stays unchanged.
 aliases = dict(aliases)
 key=('L','212707')
 moreno_alias={k:records['212707'][k] for k in ('sex','fis_competitor_id','fis_code','fis_name','canonical_id','canonical_name')}
 require(key not in aliases or aliases[key]==moreno_alias, 'conflicting existing Moreno alias')
 aliases[key]=moreno_alias
 resolved, identity = normal.resolve_participant_identities(participants,history,'L',aliases,omit_unresolved=True)
 missing=identity['omitted_identities']
 require(len(missing)==1 and missing[0]['fis_competitor_id']=='271386' and missing[0]['reason']=='missing', 'unexpected unresolved actor; no shrink/default identity')
 require(all(str(p['ID'])!='5935' for p in resolved), 'known raw-local collision')
 # Stable existing raw local identity, explicitly without accepted actor/state.
 # Original build_startlist and R no-history branch perform all feature/fill work.
 known={**by_native['271386'],'ID':'5935','IdentityMatchMethod':'reviewed_known_identity_no_history',
        'HistoryMatched':False,'CanonicalName':'Fabienne Wenger','IdentitySourceRole':'combined_raw_metadata_only'}
 resolved.append(known)
 for p in resolved:
  native=str(p['FISCompetitorID'])
  if native in records:
   p['CanonicalName']=records[native]['canonical_name']
   p['IdentitySourceRole']=records[native]['source_role']
 order={str(p['FISCompetitorID']):i for i,p in enumerate(participants)}
 resolved.sort(key=lambda p:order[str(p['FISCompetitorID'])])
 require(len({str(p['ID']) for p in resolved})==len(participants), 'canonical collision')
 identity.update({'athletes':len(participants),'modeled_athletes':len(resolved),
     'history_matches':len(resolved)-1,'history_match_rate':(len(resolved)-1)/len(participants),
     'known_no_history_count':1,'known_no_history_ids':['5935'],'omitted_athletes':0,'omitted_identities':[],
     'prediction_identity_policy':POLICY,'reviewed_identity_evidence':{name:digest for name,digest in PINS.items()}})
 identity['identity_match_methods']['unresolved_missing']=0
 identity['identity_match_methods']['reviewed_known_identity_no_history']=1
 return resolved, identity

def validate_known_event(event, root, logical_date):
 """Independent normal quality admission; never treats missing history as matched."""
 require(logical_date=='2026-12-18' and event.get('sex')=='L' and event.get('race_id')=='131604', 'reviewed identity event differs')
 records, _ = load_evidence(Path(root)/'reports/reviewed-identity')
 require(event.get('reviewed_identity_evidence')==PINS and event.get('known_no_history_count')==1 and event.get('known_no_history_ids')==['5935'], 'reviewed identity declaration differs')
 require(event.get('athletes')==event.get('modeled_athletes')==62 and event.get('history_matches')==61 and event.get('history_match_rate')==61/62, 'finite history/identity counts differ')
 for native, r in records.items():
  selected=[p for p in event['source_participants'] if p.get('FISCompetitorID')==native]
  require(len(selected)==1, 'reviewed native mapping absent')
  p=selected[0]
  require((p.get('canonical_id'),p.get('FisCode'),p.get('Name'),p.get('Nation'),str(p.get('Year')),p.get('canonical_name'),p.get('identity_source_role')) ==
      (r['canonical_id'],r['fis_code'],r['fis_name'],r['fis_nation'],r['source_year'],r['canonical_name'],r['source_role']), 'reviewed native mapping changed')
 # Reconstruct metadata membership from the actual normal consumed acquisition.
 modeled=[p.get('canonical_id') for p in event['source_participants']]
 require(len(modeled)==len(set(modeled))==62 and all(isinstance(x,str) and x.isdigit() for x in modeled), 'complete disjoint actor partition required')
 counts={actor:0 for actor in modeled}; names=set()
 with (Path(root)/'ladies_chrono.csv').open(newline='',encoding='utf-8-sig') as f:
  for row in csv.DictReader(f):
   actor=str(row['ID']).strip()
   if actor.endswith('.0') and actor[:-2].isdigit(): actor=actor[:-2]
   if actor in counts:
    require(row['Date']<'2026-12-18' and row['Date']>='1900-01-01', 'non-prior reviewed actor row')
    counts[actor]+=1
    if actor=='3777': names.add(row['Skier'].strip())
 require(counts['3777']==33 and counts['5935']==0 and all(n>0 for actor,n in counts.items() if actor!='5935') and names=={'Cande Moreno Becerra'}, 'consumed reviewed actor history differs')
 # Bind both reviewed identities to the actual consumed startlist too.
 # Moreno's original builder selects the canonical prior-history name; the
 # no-history Wenger row retains the original source-name fallback. The
 # canonical identity name remains separately represented for both.
 with (Path(root)/'startlist_races_ladies.csv').open(newline='',encoding='utf-8-sig') as f:
  startlist=list(csv.DictReader(f))
 for native,r in records.items():
  selected=[row for row in startlist if row.get('ID')==r['canonical_id']]
  require(len(selected)==1, 'reviewed consumed identity missing/duplicate')
  row=selected[0]; has_history=native=='212707'
  expected_skier=r['canonical_name'] if has_history else r['fis_name']
  require(tuple(row.get(k) for k in ('FISCompetitorID','FisCode','FISName','Nation','Year','Skier','CanonicalName','IdentitySourceRole','IdentityMatchMethod')) ==
    (native,r['fis_code'],r['fis_name'],r['fis_nation'],r['source_year'],expected_skier,r['canonical_name'],r['source_role'],
     'reviewed_alias' if has_history else 'reviewed_known_identity_no_history'), 'reviewed consumed source/name/role conjunction differs')
  require(row.get('HistoryMatched','').lower()==('true' if has_history else 'false'), 'reviewed consumed history status differs')
 return {'5935'}
