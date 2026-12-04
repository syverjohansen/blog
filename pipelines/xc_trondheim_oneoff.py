"""User-authorized Trondheim-only reuse of the previously admitted model pool."""
import csv,hashlib,io,json,os,subprocess,sys,zipfile
from pathlib import Path
OLD_ID=15790415818;OLD_SHA='dea63baf9cfa0f27c1f7804fde7ac2ac290b5075b68dd673c7e6fe0663277473'
MASK_ID=15810172557;MASK_SHA='c026484f8f4eefec705b0435de19b8418dc41b0c80daf56a52d277f04415a711'
H=lambda b:hashlib.sha256(b).hexdigest()
def archive(ident,expected):
 raw=subprocess.check_output(['gh','api',f'repos/syverjohansen/blog/actions/artifacts/{ident}/zip'])
 assert len(raw)<8*1024*1024 and H(raw)==expected,'artifact digest/size'
 return zipfile.ZipFile(io.BytesIO(raw))
def doc(z,name):return json.loads(z.read(name))
def csvrows(raw):
 reader=csv.DictReader(io.StringIO(raw.decode('utf8')));return reader.fieldnames,list(reader)
def encoded(fields,rows):
 out=io.StringIO(newline='');w=csv.DictWriter(out,fieldnames=fields,lineterminator='\n');w.writeheader();w.writerows(rows);return out.getvalue().encode()
def main():
 root=Path(sys.argv[1]);ski=Path(sys.argv[2]);root.mkdir(parents=True,exist_ok=True)
 old=archive(OLD_ID,OLD_SHA);new=archive(MASK_ID,MASK_SHA)
 masks=doc(new,'reports/participation_masks.json');assert masks['status']=='source_masks_inspected' and masks['logical_date']=='2026-12-04'
 assert masks['public_fantasy_blocked'] is True and all(type(v)is bool and v is False for v in masks['permissions'].values())
 accepted=doc(old,'bundle/report.json');report=doc(old,'runtime/runtime_report.json')
 for gender in ['men','ladies']:
  path=ski/f'{gender}_chrono_elevation.csv';assert H(path.read_bytes())==accepted['input_sha256'][path.name],'admitted history bytes changed'
 runtime=root/'runtime';runtime.mkdir();(runtime/'weekends.csv').write_bytes(old.read('runtime/weekends.csv'))
 announced=doc(new,'roster/automated-announced-rosters.json')['entries'];changes=[];source_outside=[]
 old_keys=set();new_bundle={sex:csvrows(new.read(f'bundle/{gender}_startlist.csv'))[1]for sex,gender in [('M','men'),('L','ladies')]}
 for sex,gender in [('M','men'),('L','ladies')]:
  name=f'startlist_weekend_{gender}.csv';original=old.read('runtime/'+name);assert H(original)==report['outputs'][name]['sha256']
  fields,rows=csvrows(original);prior_ids=[r['ID'] for r in rows];old_keys.update((sex,r['ID'])for r in rows)
  current=masks['masks'][sex]['rows'];by_id={r['ID']:r for r in current}
  by_code={}
  for row in current:
   if row['FIS_Code']:by_code.setdefault(row['FIS_Code'],[]).append(row)
  for row in rows:
   ident=row['ID'];matches=[by_id[ident]] if ident in by_id else []
   if ident=='fis:265468':
    assert row['FIS_Code']=='3290955'
    physical=[x for x in new_bundle[sex]if x['fis_competitor_id']=='265468'and x['fis_code']=='3290955']
    assert physical and {x['canonical_athlete_id']for x in physical}<={'fis:265468','3290955'}
    matches=[x for x in current if x['FIS_Code']=='3290955']
   elif not matches and row['FIS_Code']:
    matches=by_code.get(row['FIS_Code'],[])
    assert len(matches)<=1,'ambiguous native code outside reviewed Matli pair'
   for i in [1,2,3]:
    pc,oc,ac=f'Race{i}_Prob',f'Race{i}_Official',f'Race{i}_Announced';before=[row.get(pc,''),row.get(oc,''),row.get(ac,'')]
    official=next(x[oc]for x in current)=='true'
    if official:
     values=[x[pc]for x in matches];prob='1'if'1'in values else'0';ann='false'
    else:
     known=[x[pc]for x in matches if x.get(ac)=='true'];assert len(set(known))<=1,'conflicting native event masks'
     exclusions=[x for x in announced if x['sex']==sex and x['canonical_athlete_id']==ident and x['status']=='excluded'and ('*'in x['race_ids']or str(next(e['race_id']for e in masks['event_order']if e['sex']==sex and e['order']==i))in x['race_ids'])]
     if known:prob=known[0];ann='true'
     elif exclusions:prob='0';ann='true'
     else:prob='';ann='false'
    row[pc]=prob;row[oc]='true'if official else'false';row[ac]=ann
    if ac not in fields:fields.append(ac)
    if before!=[row[pc],row[oc],row[ac]]:changes.append({'sex':sex,'ID':ident,'event_index':i,'before':before,'after':[row[pc],row[oc],row[ac]]})
  assert [r['ID']for r in rows]==prior_ids,'model pool changed'
  raw=encoded(fields,rows);(runtime/name).write_bytes(raw);report['outputs'][name]={'rows':len(rows),'sha256':H(raw)}
 for hold in masks['eligibility_holds']:
  if (hold['sex'],hold['canonical_athlete_id'])not in old_keys:
   # Matli is retained under the already-admitted explicit native prediction ID.
   if hold['canonical_athlete_id']=='3290955'and ('M','fis:265468')in old_keys:continue
   source_outside.append({**hold,'oneoff_status':'UNSCORED_outside_previously_admitted_model_pool'})
 report['participation_provenance']='official-event-column+per-athlete-announced-bit/v1'
 report['oneoff_user_requested']={'old_run':47237698395,'source_run':47269703370,'old_archive_sha256':OLD_SHA,'mask_archive_sha256':MASK_SHA,'no_new_model_IDs':True,'complete_current_field_claimed':False,'unscored':source_outside}
 (runtime/'runtime_report.json').write_text(json.dumps(report,indent=2)+'\n')
 # Keep the old source bundle report for honest original-model-input provenance.
 (root/'old_bundle_report.json').write_bytes(old.read('bundle/report.json'))
 (root/'oneoff_receipt.json').write_text(json.dumps({'authority':'explicit_user_Trondheim_oneoff_artifact_request','logical_date':'2026-12-04','old_run':47237698395,'source_run':47269703370,'old_archive_sha256':OLD_SHA,'mask_archive_sha256':MASK_SHA,'model_pool_preserved':True,'no_history_or_ratings_created':True,'unscored':source_outside,'Matli_native_join':{'old_model_ID':'fis:265468','profile':'265468','code':'3290955','new_source_IDs':['fis:265468','3290955'],'historical_merge':False},'changes':changes,'model_math_sha256':H(Path('content/post/cross-country/drafts/weekly-picks-simulation.R').read_bytes()),'parameters_sha256':H(Path('content/post/shared/sport_params.R').read_bytes()),'N':250,'seed':20261127,'complete_field_or_0_8_claimed':False,'publication':False,'email':False},indent=2)+'\n')
 print(json.dumps({'runtime':str(runtime),'unscored':source_outside,'mask_changes':len(changes)}))
if __name__=='__main__':main()
