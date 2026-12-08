"""Generate an offline, read-only Testing Zone HTML from derived run envelopes.

No fitting, evaluation, optimizer, acquisition, workflow or adoption is invoked.
The shared contract validates inputs; only an explicit scalar display projection
is embedded. Raw envelopes, paths, athlete/team members and private inputs are not.
"""
from __future__ import annotations
import argparse
import base64
import hashlib
import html
import json
import math
import re
from pathlib import Path

from pipelines.testing_zone import validate_envelope

ROOT=Path(__file__).resolve().parents[1]
ASSETS=ROOT/'internal/testing_zone'
COVERAGE={'attempted_events':'Attempted events','forecast_rows':'Forecast rows in this record',
          'known_outcomes':'Known outcomes','unknown_outcomes':'Unknown outcomes',
          'unforecast_truth_rows':'Unforecast truth rows'}
LOCAL=re.compile(r'(?:file://[^\s<>"\']+|/(?:Users|home|private|tmp|var)/[^\s<>"\']*|[A-Za-z]:\\[^\s<>"\']*)')


def require(ok,message):
    if not ok:raise ValueError(message)


def text(value):
    require(isinstance(value,str) and len(value)<=3000,'Bounded display text required')
    return LOCAL.sub('[local path omitted]',value)


def count(value):
    require(type(value) is int and value>=0,'Nonnegative count required')
    return str(value)


def scalar(value):
    require(value is None or type(value) in (int,float) and math.isfinite(value),'Finite saved metric or NULL required')
    require(value is None or value>=0,'Nonnegative saved metric required')
    return value


def metric(label,baseline,candidate,unit,direction,definition,scope,reason=''):
    return dict(label=text(label),baseline=scalar(baseline),candidate=scalar(candidate),unit=text(unit),direction=direction,definition=text(definition),scope=text(scope),reason=text(reason))


def archive_metrics(value):
    metrics=[]
    for grouping,title in [('sport_event_macro','Sport'),('sport_sex_event_macro','Subgroup')]:
        groups=value[grouping]
        require(isinstance(groups,dict) and len(groups)<=30,'Bounded saved diagnostic groups required')
        for group,record in groups.items():
            require(record['label']=='EXPOSED_RETROSPECTIVE_COVERED_CLASSIFIED_DIAGNOSTIC_ONLY','Diagnostic evidence label changed')
            for target,values in record['targets'].items():
                require(target in ('win','podium'),'Unsupported saved diagnostic target')
                n=count(values['available_events']);missing=count(values['unavailable_events'])
                scope=f'{n} available events; {missing} unavailable. Equal-event mean.'
                for name,definition in [('brier','Per-entry binary squared probability error within an event, then equal-event mean on the covered classified mask. Not percent accuracy; scale depends on field size.'),('ece','Saved fixed-bin calibration error on the same covered classified mask. Sparse bins and this small retrospective cohort do not establish fitted calibration quality.')]:
                    entry=metric(f'{title}: {group.replace("|", " · ")} · {target} {name.upper()}',values['uniform_'+name],values['model_'+name],'error','lower',definition,scope)
                    require(all(v is None or 0<=v<=1 for v in (entry['baseline'],entry['candidate'])),'Diagnostic probability error outside0..1')
                    entry['subgroup']=grouping=='sport_sex_event_macro';metrics.append(entry)
    return metrics


def fantasy_metrics(report):
    metrics=[];results=report['results']
    points=results['athlete_points'];decision=results['team_decision']
    if points['metrics'] is None:
        metrics.append(metric('Athlete points',None,None,'points','lower','Athlete point forecast error is separate from constrained team choice.',points['status'],points['reason']))
    else:
        values=points['metrics'];require(values['weighting']=='paired_known_athlete_mean','Unknown athlete scoring normalization')
        for key,label,definition in [('mae','MAE','Mean absolute point error on the paired known athlete mask.'),('rmse','RMSE','Root mean squared point error on the paired known athlete mask.')]:
            metrics.append(metric('Athlete points · '+label,values['baseline'][key],values['candidate'][key],'points','lower',definition,f"{count(values['paired_rows'])} paired rows; {count(values['unknown_rows'])} unknown rows."))
    if decision['metrics'] is None:
        metrics.append(metric('Team decision',None,None,'points','descriptive','Team totals require the saved constrained team and complete selected outcomes.',decision['status'],decision['reason']))
    else:
        values=decision['metrics'];require(values['objective']=='normal','Unsupported team objective')
        constraints=values['constraints'];scope=f"Budget {count(constraints['budget'])}; {count(constraints['men'])} men + {count(constraints['ladies'])} ladies."
        specs=[('predicted_points','Team · predicted objective','points','descriptive','Saved team forecast objective under the same constraints; not an observed performance score.'),('realized_points','Team · realized points','points','higher','Observed scored total only when every selected outcome is known; missing selected outcomes make this NULL. Not oracle regret.'),('cost','Team · cost','budget units','descriptive','Saved total team cost, not raw price rows.'),('roster_size','Team · roster size','athletes','descriptive','Number of selected members; member identities are not exported.'),('selected_known','Team · known selected outcomes','athletes','descriptive','Known selected outcomes. Read together with unknown count.'),('selected_unknown','Team · unknown selected outcomes','athletes','descriptive','Unknown selected outcomes are never treated as zero points.')]
        for key,label,unit,direction,definition in specs:
            metrics.append(metric(label,values['baseline'][key],values['candidate'][key],unit,direction,definition,scope))
    return metrics


def project(report):
    validate_envelope(report)
    require(report['track'] in ('race_probability','fantasy_xc'),'Unknown view track')
    require(all(len(report[name])<=100 for name in ('attempts',)),'Bounded attempt ledger required')
    evidence=report['evidence'];chronology=report['chronology'];limits=[text(v) for v in evidence['limitations']]
    if report['track']=='race_probability':
        result=report['results']['archived_diagnostic']
        metrics=archive_metrics(result['metrics']) if result['metrics'] is not None else [metric('Race probability diagnostic',None,None,'error','lower','Saved probability scores only; no new evaluation is performed.',result['status'],result['reason'])]
        notice='Unchanged archived forecasts versus original-field uniform probabilities. Retrospective covered-classified diagnostic only; not a model change, held-out test or improvement claim.'
    else:
        metrics=fantasy_metrics(report)
        notice='Athlete point quality and constrained team decisions are separate. Synthetic functional tests are not historical performance; no outcome-optimized oracle team is used. Point inputs are already-scored totals; this view does not implement or certify external FantasyXC scoring rules.'
    timing=[{'label':'Information cutoff','value':text(chronology['information_cutoff_at']) if chronology['information_cutoff_at'] else 'Not recorded — pre-start availability unverified'}, {'label':'Split / evidence role','value':text(chronology['split'])}]
    windows=chronology['windows']
    if windows is None:timing.append({'label':'Training / selection / calibration / test windows','value':'Not recorded'})
    else:
        require(isinstance(windows,dict) and len(windows)<=15,'Bounded chronology windows required')
        for key,value in windows.items():timing.append({'label':text(key.replace('_',' ')),'value':text(value)})
    hashes=[]
    for group in ('sources','inputs'):
        for i,ref in enumerate(report['provenance'][group],1):hashes.append(group.title()+f' {i}: '+ref['sha256'])
    for attempt in report['attempts']:hashes.append('Attempt source: '+attempt['source_sha256'])
    # Never copy provenance paths, raw report JSON, selected_fis_codes, legacy
    # inputs, price rows, scoring rows, fitted objects or unknown extra fields.
    return {'id':text(report['run_id']),'label':text(report['run_id']),'track':report['track'],'status':report['status'],'group':report['track']+' · '+text(report['cohort']['id']),'evidence':text(evidence['label'])+'\n'+'\n'.join(limits),'evidence_short':text(evidence['status']),'baseline_label':text(report['arms']['baseline']['label']),'candidate_label':text(report['arms']['candidate']['label']),'comparison_notice':notice,'metrics':metrics,'coverage':[{'label':label,'value':count(report['coverage'][key])} for key,label in COVERAGE.items()],'chronology':timing,'attempts':[{'label':text(a['attempt_id']),'status':text(a['status']),'reason':text(a['reason'])} for a in report['attempts']],'limitations':limits+['Viewing validates the supplied envelope structure, not the authenticity of evidence or approval to adopt a model.','No automatic model adoption or publication.'],'hashes':hashes}


def view_data(reports):
    require(0<len(reports)<=100,'Supply one to100 small saved run envelopes')
    runs=[project(report) for report in reports]
    require(len({run['id'] for run in runs})==len(runs),'Duplicate run identity after display projection')
    synthetic=any(report['evidence']['status']=='synthetic_functional' for report in reports)
    notice=('SYNTHETIC FUNCTIONAL FIXTURES INCLUDED — no real performance claim.\n' if synthetic else '')+'Saved derived records only. Retrospective diagnostics, unavailable evidence and failed attempts are not approved production results.'
    hashes=[hashlib.sha256(json.dumps(r,sort_keys=True,allow_nan=False).encode()).hexdigest() for r in reports]
    return {'runs':runs,'notice':notice,'input_digest':hashlib.sha256(json.dumps(hashes).encode()).hexdigest()}


def render_html(reports):
    view=view_data(reports)
    data=json.dumps(view,ensure_ascii=False,allow_nan=False).replace('&','\\u0026').replace('<','\\u003c').replace('>','\\u003e').replace('\u2028','\\u2028').replace('\u2029','\\u2029')
    style=(ASSETS/'view.css').read_text()
    script=(ASSETS/'view.js').read_text()+"\nTestingZoneView.mount(JSON.parse(document.getElementById('testing-zone-data').textContent),document);\n"
    encoded=lambda value:base64.b64encode(hashlib.sha256(value.encode()).digest()).decode()
    policy="default-src 'none'; script-src 'sha256-"+encoded(script)+"'; style-src 'sha256-"+encoded(style)+"'; connect-src 'none'; base-uri 'none'; form-action 'none'"
    template=(ASSETS/'template.html').read_text()
    replacements={'__CSP__':html.escape(policy,quote=True),'__STYLE__':style,'__DATA__':data,'__SCRIPT__':script}
    return re.sub(r'__(?:CSP|STYLE|DATA|SCRIPT)__',lambda match:replacements[match.group()],template)


def parse_report(raw):
    require(len(raw)<=128*1024,'Saved run envelope exceeds128KiB')
    def unique(pairs):
        result={}
        for key,value in pairs:require(key not in result,'Duplicate JSON key');result[key]=value
        return result
    return json.loads(raw,object_pairs_hook=unique,parse_constant=lambda _:require(False,'Nonfinite JSON'))


def load_report(path):
    return parse_report(Path(path).read_bytes())


def generate(paths, output):
    raw_inputs=[Path(path).read_bytes() for path in paths]
    document=render_html([parse_report(raw) for raw in raw_inputs])
    document_bytes=document.encode('utf-8')
    output=Path(output).resolve();require(not output.exists(),'Use a new output directory; never overwrite evidence')
    require(not set(output.parts)&{'static','content','data','public','assets','resources','layouts','themes'},'Local report cannot enter Hugo output/source surfaces, including non-Git staging')
    for parent in (output,*output.parents):
        if (parent/'.git').exists():
            require(output.relative_to(parent).parts[0] in ('research','evaluation'),'Local report cannot enter source/Hugo publication trees')
            break
    output.mkdir(parents=True)
    report=output/'index.html';report.write_bytes(document_bytes)
    (output/'receipt.json').write_text(json.dumps({'kind':'internal_read_only_derived_report','html_sha256':hashlib.sha256(report.read_bytes()).hexdigest(),'input_digests':[hashlib.sha256(raw).hexdigest() for raw in raw_inputs],'public_hugo_output':False,'compute_started':False,'adoption':False},indent=2)+'\n')
    return report


def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('--run',required=True,action='append',type=Path);p.add_argument('--output',required=True,type=Path)
    args=p.parse_args();print(generate(args.run,args.output))

if __name__=='__main__':main()
