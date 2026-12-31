"""Validate a staged direct-point run and export a private, reviewable Hugo candidate.
No model/scorer rerun, acquisition, install, Git operation, account or deployment.
"""
from __future__ import annotations
import argparse
from datetime import date
import hashlib,html,json,shutil,subprocess,tempfile
from pathlib import Path
from pipelines.cross_country_tour_point_contract import Held,canonical,persist
from pipelines.cross_country_tour_direct_points import DELIVERY_MODE,consume_direct
from pipelines.cross_country_tour_fantasy import external_binding,source_identity

SCHEMA='nordicnumbers.tour-fantasy-publication-candidate/v1'

def sha(body):return hashlib.sha256(body).hexdigest()
def read_verified(run,name,complete):
 entry=complete['outputs'].get(name)
 if not entry:raise Held('completed run did not seal required output '+name)
 path=run/name
 if path.is_symlink():raise Held('symlink run output')
 body=path.read_bytes()
 if len(body)!=entry['bytes'] or sha(body)!=entry['sha256']:raise Held('changed completed output '+name)
 return body

def run_report_documents(request, body, *, run_root, post_path):
 # One consolidated payload for the EXISTING FantasyXC roster-digest sender.
 # No recipients, SMTP credentials, transport or delivery claims are invented.
 lines=['Tour Fantasy run report',f"Run: {run_root}",f"Post: /{str(post_path).removeprefix('content/').removesuffix('.md')}/",'Unmatched/unsupported athletes are automatically excluded before modeling; no individual approvals are required.','']
 total=0
 for sex,c in body['coverage']['by_sex'].items():
  total+=c['excluded_count']
  lines += [f"{sex}: {c['included_count']} included / {c['original_count']} original / {c['excluded_count']} excluded",f"Source {c['source_url']}; captured {c['source_as_of']}; SHA256 {c['source_sha256']}"]
  lines += [f"- {x['name']}; native {x['source_native_id']}; original FIS code {x.get('fis_code') or 'not supplied'}; {x['reason']}" for x in c['excluded']]
 text='\n'.join(lines)+'\n';html_body='<pre>'+html.escape(text)+'</pre>\n'
 digest=sha(canonical({'request_sha256':sha(canonical(request)),'text':text,'html':html_body}))
 return {Path('run-report/text.txt'):text.encode(),Path('run-report/html.html'):html_body.encode(),
  Path('run-report/metadata.json'):canonical({'subject':'Tour Fantasy run report — included and unmatched athletes','logical_date':request['information_cutoff'][:10],'unresolved':total,'digest_sha256':digest,'source_request_sha256':sha(canonical(request))}),
  Path('run-report/status.json'):canonical({'status':'NOT_ATTEMPTED','delivery':'not_confirmed','channel':'existing .github/scripts/fantasyxc_roster_digest.py send','publication_dependency':False,'reason':'staged offline candidate; use only existing configured recipient/channel at authorized delivery'})}

def export_candidate(*,run_root,admission_path,output_root):
 run=Path(run_root).resolve();out=Path(output_root).resolve()
 if run==out or run in out.parents or out in run.parents:raise Held('candidate must be isolated from scientific run')
 complete=json.loads((run/'COMPLETE.json').read_bytes())
 if complete.get('status')!='PASS_UNPUBLISHED_ONLY' or complete['identity']['source']!=source_identity():raise Held('completed source/status mismatch')
 manifest_raw=read_verified(run,'MANIFEST.json',complete);manifest=json.loads(manifest_raw)
 if sha(manifest_raw)!=complete['identity']['manifest_sha256']:raise Held('manifest identity mismatch')
 context=json.loads(read_verified(run,'BUILD-CONTEXT.json',complete));now=context['as_issued_utc']
 if context.get('purpose')!='FANTASY_POST_DELIVERY' or context['input_manifest_sha256']!=sha(manifest_raw):raise Held('no delivery build context')
 request=json.loads(read_verified(run,'REQUEST.json',complete))
 if request.get('mode')!=DELIVERY_MODE or request.get('fixture') is not False:raise Held('only separately admitted delivery-mode runs may become candidates')
 read_verified(run,'PRODUCT.json',complete)
 selected=json.loads(read_verified(run,'SELECTED-FIELD-RECEIPT.json',complete))
 if selected.get('selected_before_fit') is not True or selected['coverage_sha256']!=sha(canonical(request['coverage'])) or selected['raw_field_sha256']!=sha(canonical(manifest['current_field'])):raise Held('pre-fit selection receipt mismatch')
 # Saved artifact validation is at its actual admitted build time, not a new fit
 # or permission to execute after expiry. Publication still needs review/user merge.
 binding=external_binding(manifest,sha(manifest_raw),now,admission_path)
 query=next(c for c in manifest['plan']['contexts'] if c['edition']==manifest['plan']['query_edition'])
 ledger=read_verified(run,'projection/COVERAGE.json',complete)
 binding['feature_contract']={'coverage_bytes':ledger,'expected_sha256':complete['outputs']['projection/COVERAGE.json']['sha256'],'edition':manifest['plan']['query_edition'],'cutoff':query['opening'],'source_by_sex':{s:{'field_source':query['field_source'],'source_url':query['source_url'],'source_as_of':query['as_of'],'source_sha256':query['field_sha256']} for s in ['M','L']}}
 body=consume_direct(request,run/'PRODUCT.json',now=now,binding=binding)
 receipt=json.loads(binding['receipt_bytes']);fixture=receipt.get('data_origin')=='FICTIONAL_SOURCE_ACCEPTANCE'
 if receipt.get('data_origin') not in ['FICTIONAL_SOURCE_ACCEPTANCE','OFFICIAL_CURRENT_FIELD']:raise Held('unbound delivery data origin')
 if not fixture and any(c['field_source']!='OFFICIAL' for c in body['coverage']['by_sex'].values()):raise Held('this delivery requires actual official field evidence')
 key=date.fromisoformat(query['opening']).strftime('%Y%m%d');data=Path('data/cross-country/fantasy-tour')/key
 field={a['athlete_id']:a for a in request['field']};documents={}
 for sex,name in [('M','men'),('L','ladies')]:
  rows=[]
  for row in body['rankings'][sex]:
   actor=field[row['athlete_id']]
   rows.append([actor['name'],actor['model_id'],actor['nation'],sex,row['price'],row['direct_expected_FIS50']])
  documents[data/(name+'.json')]=canonical({'headers':['Skier','ID','Nation','Sex','Price','Expected FIS50 points'],'rows':rows})
 team=[]
 for row in body['team']:
  actor=field[row['athlete_id']];team.append([actor['name'],actor['model_id'],actor['nation'],row['sex'],row['price'],row['direct_expected_FIS50']])
 documents[data/'team.json']=canonical({'headers':['Skier','ID','Nation','Sex','Price','Expected FIS50 points'],'rows':team})
 documents[data/'coverage.json']=canonical({'fixture':fixture,'coverage':body['coverage'],'input_provenance':body['input_provenance'],'model_version':body['model_version'],'cost':body['cost'],'budget':request['rules']['budget'],'direct_expected_FIS50_total':body['expected_FIS50_points'],'source_request_sha256':sha(canonical(request))})
 title=('FICTIONAL TEST — ' if fixture else '')+'Tour de Ski Fantasy Picks'
 lines=['---','title: '+json.dumps(title),'date: '+json.dumps(now),'draft: '+('true' if fixture else 'false'),'fantasy_field: official_first_race','fantasy_source_mode: staged_delivery','---','',('# FICTIONAL SOURCE ACCEPTANCE — never publish\n' if fixture else ''),'Expected final-overall FantasyXC points, using the official opening-race field. Men and women share one budget. These estimates are conditional on the declared included athletes completing/classifying in the Tour; they do not model withdrawals or promise a result.','']
 provenance=body['input_provenance'];lines += [f"Prices captured {provenance['price_capture_utc']}; provider price as-of is {'unknown' if provenance.get('price_provider_as_of') is None else provenance['price_provider_as_of']}. Selection {provenance['game_selection_id']}; deadline {request['lock']}. Prices, entry status and withdrawals can change after this snapshot.",'']
 for sex,c in body['coverage']['by_sex'].items():
  lines += [f"**{sex} coverage:** {c['included_count']} included of {c['original_count']} official entrants; {c['excluded_count']} pending/excluded before field calculations. Source: {c['source_url']} (captured {c['source_as_of']}; SHA256 {c['source_sha256']})."]
  lines += [f"- Pending {x['name']} (native {x['source_native_id']}; FIS code {x.get('fis_code','unknown')}): {x['reason'].replace('_',' ').lower()}." for x in c['excluded']]
 lines += ['','Only an exact original official FIS-code match to one active, non-team, correctly sexed, positive-price game record is included. Names, aliases and registry price bridges cannot rescue an unmatched code.']
 lines += ['',f"## Suggested value team\n\nCost **{body['cost']:,} / {request['rules']['budget']:,}**; model expected overall total **{float(body['expected_FIS50_points']):.2f}**. Maximum {request['rules']['max_per_sex']} per sex. This is a model-based combination for the stated field and prices; check current eligibility before submitting.",f'{{{{< cross-country/datatable "cross-country/fantasy-tour/{key}/team" >}}}}','',"## Men's expected overall points",f'{{{{< cross-country/datatable "cross-country/fantasy-tour/{key}/men" >}}}}','',"## Women's expected overall points",f'{{{{< cross-country/datatable "cross-country/fantasy-tour/{key}/ladies" >}}}}','',"## Method and missing-form coverage",'The fixed additive Elo/Final-Climb model uses strictly pre-opening inputs and an earlier-only learned personal-overall history complement. Newcomers retain the same base point estimate; normalized historical recency weights are not an inactivity penalty. Historical development results were mixed, so these are uncertain estimates rather than a claim of validated predictive superiority. Direct expected overall points drive this team; separate rank simulations are not counted as an additional award conversion.']
 for sex,c in body['coverage']['by_sex'].items():
  actors={a['model_id']:a for a in request['field'] if a['sex']==sex}
  imputed=[(aid,p) for aid,p in c['form_feature_provenance'].items() if p['status']=='IMPUTED_Q1']
  if imputed:lines += ['',f'### {sex}: missing recent freestyle form','Where recent freestyle form was missing, the feature uses the lower quartile of finite observed same-sex, same-edition pre-opening field values. These are imputed inputs, not observed results.','| Athlete | Form input | Observed donors | Cutoff |','|---|---:|---:|---|']
  for aid,p in imputed:lines += [f"| {actors[aid]['name'].replace('|','/')} | {p['value']} | {p['donor_count']} | Date < {p['strict_cutoff']} |"]
 documents[Path('content/post/fantasy-tour')/(key+'.md')]=('\n'.join(lines)+'\n').encode()
 documents.update(run_report_documents(request,body,run_root=run,post_path=Path('content/post/fantasy-tour')/(key+'.md')))
 report={'schema':SCHEMA,'status':'candidate','fixture':fixture,'publication':{'status':'disabled'},'eligible_for_reviewable_live_PR':not fixture,'logical_date':query['opening'],'source_run_request_sha256':sha(canonical(request)),'outputs':{str(p):{'bytes':len(b),'sha256':sha(b)} for p,b in documents.items()},'no_installer_or_network':True}
 # All authority, coverage and model checks precede the first output write.
 for p,b in documents.items():persist(out/p,b)
 persist(out/'publication_candidate_report.json',canonical(report));return report

def validate_candidate(root):
 root=Path(root);report=json.loads((root/'publication_candidate_report.json').read_bytes())
 if report.get('schema')!=SCHEMA or report.get('status')!='candidate' or report.get('publication')!={'status':'disabled'}:raise Held('invalid direct publication candidate')
 for rel,entry in report['outputs'].items():
  path=Path(rel)
  if path.is_absolute() or '..' in path.parts:raise Held('unsafe candidate path')
  body=(root/path).read_bytes()
  if len(body)!=entry['bytes'] or sha(body)!=entry['sha256']:raise Held('changed publication candidate output')
 return report

def render_candidate(*,blog_root,candidate_root,destination,report_path):
 blog=Path(blog_root).resolve();candidate=Path(candidate_root).resolve();destination=Path(destination).resolve();report=validate_candidate(candidate)
 hugo=shutil.which('hugo')
 if not hugo:raise Held('real Hugo runtime required')
 key=date.fromisoformat(report['logical_date']).strftime('%Y%m%d')
 with tempfile.TemporaryDirectory(prefix='tour-fantasy-hugo-') as tmp:
  tmp=Path(tmp);(tmp/'static').mkdir();config=tmp/'hugo.toml'
  config.write_text('baseURL = "https://test.invalid/"\ntitle = "Tour Fantasy Candidate"\ntheme = "white"\nlanguageCode = "en-us"\n'+f'contentDir = "{(candidate/"content").as_posix()}"\ndataDir = "{(candidate/"data").as_posix()}"\nstaticDir = "{(tmp/"static").as_posix()}"\n'+'disableKinds = ["home","section","taxonomy","term","RSS","sitemap","robotsTXT","404"]\n[params]\nheader_image = ""\ndescription = "Tour Fantasy candidate"\n')
  done=subprocess.run([hugo,'--source',str(blog),'--config',str(config),'--destination',str(destination),'--cleanDestinationDir','--noBuildLock','--buildFuture','--buildDrafts','--panicOnWarning','--logLevel','warn'],cwd=blog,text=True,capture_output=True,timeout=15)
  if done.returncode:raise Held('actual Hugo render failed: '+done.stdout+done.stderr)
 page=destination/'post/fantasy-tour'/key/'index.html'
 if not page.is_file():raise Held('rendered direct Fantasy page missing')
 html=page.read_text();markers=['Tour de Ski Fantasy Picks','Suggested value team']
 for name in ['men','ladies','team']:
  document=json.loads((candidate/'data/cross-country/fantasy-tour'/key/(name+'.json')).read_bytes())
  if not document['rows']:raise Held('empty delivered table')
  markers += [str(document['rows'][0][0])]
 if report['fixture']:markers+=['FICTIONAL SOURCE ACCEPTANCE']
 if any(m not in html for m in markers):raise Held('rendered page missing visible product marker')
 result={'schema':SCHEMA+'/render','status':'passed','publication':{'status':'disabled'},'fixture':report['fixture'],'page':str(page.relative_to(destination)),'bytes':page.stat().st_size,'sha256':sha(page.read_bytes())};persist(report_path,canonical(result));return result

def main():
 p=argparse.ArgumentParser(description=__doc__);p.add_argument('--run-root',required=True,type=Path);p.add_argument('--admission',required=True,type=Path);p.add_argument('--output-root',required=True,type=Path);p.add_argument('--blog-root',type=Path);p.add_argument('--render-root',type=Path);a=p.parse_args();result=export_candidate(run_root=a.run_root,admission_path=a.admission,output_root=a.output_root)
 if a.render_root:
  if not a.blog_root:raise Held('blog-root required for actual render')
  result['render']=render_candidate(blog_root=a.blog_root,candidate_root=a.output_root,destination=a.render_root,report_path=a.output_root/'render_report.json')
 print(json.dumps(result,sort_keys=True))
if __name__=='__main__':main()
