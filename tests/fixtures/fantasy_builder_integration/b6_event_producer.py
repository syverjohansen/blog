"""B6 supplied prediction extraction for C, no fitting/matching/account calls.

C supplies its admitted normal bridge. FIS IDs are never treated as internal game
IDs. Missing bridge stays coverage; C emits every full-pool event as null.
"""
from copy import deepcopy
from decimal import Decimal


def extract_supplied(supplied,bridges):
 if supplied['schema_version']!='b6-supplied-event-predictions/v1':raise ValueError('version required')
 if supplied['units'] not in {'official_wc_points','legacy_surrogate'}:raise ValueError('declared units required')
 index={};seen=set();out=[];missing=[]
 for b in bridges:
  if b['bridge_state']!='verified':continue
  key=(b['sex'],b['source_athlete_id'])
  if key in index or not b['canonical_athlete_id']:raise ValueError('unique admitted source/local bridge required')
  index[key]=b['canonical_athlete_id']
 for r in supplied['rows']:
  key=(r['sex'],r['athlete_id'],r['event_id'])
  if key in seen:raise ValueError('duplicate producer event')
  seen.add(key);canonical=index.get(key[:2])
  if canonical is None:missing.append(dict(sex=r['sex'],source_athlete_id=r['athlete_id'],event_id=r['event_id'],reason='NO_ADMITTED_LOCAL_BRIDGE'));continue
  q=r['p_start'];state=r['participation_state']
  if state not in {'unknown','estimated','confirmed_dns','confirmed_starter'}:raise ValueError('participation state')
  if q is not None and (isinstance(q,bool) or not 0<=q<=1):raise ValueError('valid source q')
  if state=='unknown' and q is not None:raise ValueError('unknown source q remains null')
  if state=='confirmed_dns' and q!=0:raise ValueError('known DNS source q0')
  mean=r['mean_points'];conditional=None;unconditional=None
  if mean is not None:
   value=Decimal(mean)
   if not value.is_finite() or value<0:raise ValueError('valid mean')
   if r['mean_basis']=='CONDITIONAL_ON_START':conditional=float(value)
   elif r['mean_basis']=='UNCONDITIONAL_OPPORTUNITY':unconditional=float(value)
   else:raise ValueError('mean conditioning required')
  out.append(dict(sex=r['sex'],canonical_athlete_id=canonical,event_id=r['event_id'],participation_state=state,p_start=q,
   conditional_mean_points=conditional,unconditional_mean_points=unconditional,
   uncertainty={'availability':'unavailable','sd_points':None,'interval':None,'joint_ref':None}))
 return dict(schema_version='b6-event-projections/v1',units=supplied['units'],model=deepcopy(supplied['model']),
  rules=deepcopy(supplied['rules']),source_pins=deepcopy(supplied['source_pins']),rows=out,unbridged=missing,
  complete_pool_authority='C_NORMAL_CATALOG_ONLY_NOT_THIS_PRODUCER',joint_risk_available=False)
