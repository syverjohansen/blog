/* Read-only local view. All values enter the DOM as text, never HTML. */
(function(root){
'use strict';
const TRACKS={race_probability:'Race probabilities',fantasy_xc:'FantasyXC'};
const STATUS={completed:'Completed',failed:'Failed',unavailable:'Unavailable',not_run:'Not run'};
const finite=value=>typeof value==='number'&&Number.isFinite(value);
function number(value){if(!finite(value))return 'Unavailable';return new Intl.NumberFormat('en',{maximumFractionDigits:6}).format(value);}
function mount(view,doc){
 const byId=id=>doc.getElementById(id);let selected=null;
 function el(tag,text){const node=doc.createElement(tag);if(text!==undefined)node.textContent=String(text);return node;}
 function clear(id){byId(id).replaceChildren();return byId(id);}
 function pair(list,label,value){list.appendChild(el('dt',label));list.appendChild(el('dd',value));}
 function detail(run,focus=false){
  selected=run.id;byId('runDetail').hidden=false;byId('runTitle').textContent=run.label;
  byId('runEvidence').textContent=run.evidence;
  byId('baselineHeading').textContent=run.baseline_label;byId('candidateHeading').textContent=run.candidate_label;
  byId('comparisonNotice').textContent=run.comparison_notice;
  const context=clear('runContext');for(const [label,value] of [['Track',TRACKS[run.track]],['Group (track + cohort)',run.group],['Run',run.id],['Status',STATUS[run.status]],['Baseline',run.baseline_label],['Candidate',run.candidate_label]])pair(context,label,value);
  const hasGroups=run.metrics.some(metric=>metric.subgroup);byId('metricScopeLabel').hidden=!hasGroups;
  const visibleMetrics=run.metrics.filter(metric=>!hasGroups||(byId('metricScope').value==='subgroup'?metric.subgroup:!metric.subgroup));
  const metrics=clear('metricRows'),charts=clear('metricCharts'),definitions=clear('metricDefinitions');
  for(const metric of visibleMetrics){
   const row=el('tr'),name=el('th',metric.label);name.scope='row';row.appendChild(name);
   const delta=finite(metric.baseline)&&finite(metric.candidate)?metric.candidate-metric.baseline:null;
   for(const value of [metric.baseline,metric.candidate,delta]){const cell=el('td',number(value));cell.className='metric-number';row.appendChild(cell);}
   row.appendChild(el('td',metric.scope+(metric.reason?' · '+metric.reason:'')));metrics.appendChild(row);
   const definition=el('p');definition.appendChild(el('strong',metric.label+': '));definition.appendChild(el('span',metric.definition+' '+(metric.direction==='lower'?'Lower is better.':metric.direction==='higher'?'Higher is better.':'Descriptive; no preferred direction.')));definitions.appendChild(definition);
   if(finite(metric.baseline)&&finite(metric.candidate)&&metric.baseline>=0&&metric.candidate>=0){
    const maximum=Math.max(metric.baseline,metric.candidate),chart=el('div');chart.className='chart';chart.appendChild(el('h4',metric.label));
    for(const [label,value,klass] of [['Baseline',metric.baseline,'baseline'],['Candidate',metric.candidate,'candidate']]){
     const barRow=el('div');barRow.className='bar-row';barRow.appendChild(el('span',label));
     const track=el('div');track.className='bar-track';const bar=el('div');bar.className='bar '+klass;bar.style.width=(maximum===0?0:100*(value/maximum))+'%';track.setAttribute('aria-hidden','true');track.appendChild(bar);barRow.appendChild(track);barRow.appendChild(el('span',number(value)));chart.appendChild(barRow);
    }
    const axis=el('div');axis.className='axis';axis.appendChild(el('span','0'));axis.appendChild(el('span',number(maximum)+' '+metric.unit));chart.appendChild(axis);charts.appendChild(chart);
   }
  }
  if(!visibleMetrics.length){const row=el('tr'),cell=el('td','No paired metrics available. Missing is not zero.');cell.colSpan=5;row.appendChild(cell);metrics.appendChild(row);definitions.appendChild(el('p','No metric definitions available for this run.'));}
  byId('comparisonFigure').hidden=charts.children.length===0;
  for(const [id,items] of [['coverageRows',run.coverage],['chronologyRows',run.chronology]]){const list=clear(id);for(const item of items)pair(list,item.label,item.value);}
  const attempts=clear('attemptRows');for(const attempt of run.attempts){const row=el('tr');for(const value of [attempt.label,attempt.status,attempt.reason])row.appendChild(el('td',value));attempts.appendChild(row);}
  if(!run.attempts.length){const row=el('tr'),cell=el('td','No attempt records supplied.');cell.colSpan=3;row.appendChild(cell);attempts.appendChild(row);}
  const limits=clear('runLimits');for(const limit of run.limitations)limits.appendChild(el('li',limit));
  const hashes=clear('evidenceHashes');for(const item of run.hashes)hashes.appendChild(el('li',item));
  if(!run.hashes.length)hashes.appendChild(el('li','No evidence digest supplied.'));
  if(focus)byId('runTitle').focus();
 }
 function render(){
  const track=byId('trackFilter').value,status=byId('statusFilter').value,query=byId('searchFilter').value.toLowerCase().trim();
  const filtered=view.runs.filter(run=>(track==='all'||track===run.track)&&(status==='all'||status===run.status)&&(!query||(run.label+' '+run.id+' '+run.group).toLowerCase().includes(query)));
  const table=clear('runRows');byId('runCount').textContent=filtered.length+' of '+view.runs.length+' supplied runs shown';byId('emptyRuns').hidden=filtered.length>0;
  if(!filtered.length){byId('runDetail').hidden=true;return;}
  if(!filtered.some(run=>run.id===selected))selected=filtered[0].id;
  for(const run of filtered){const row=el('tr');row.appendChild(el('td',run.group));const cell=el('td'),button=el('button',run.label);button.type='button';button.setAttribute('aria-current',String(run.id===selected));button.addEventListener('click',()=>{selected=run.id;render();byId('runTitle').focus();});cell.appendChild(button);cell.appendChild(el('small',run.id));row.appendChild(cell);const state=el('td',STATUS[run.status]);state.className='status-text';row.appendChild(state);row.appendChild(el('td',run.evidence_short));table.appendChild(row);}
  detail(filtered.find(run=>run.id===selected));
 }
 byId('reportNotice').textContent=view.notice;byId('reportDigest').textContent='Derived input set SHA256: '+view.input_digest;
 byId('metricScope').addEventListener('change',()=>{const run=view.runs.find(item=>item.id===selected);if(run)detail(run);});
 for(const id of ['trackFilter','statusFilter'])byId(id).addEventListener('change',render);
 byId('searchFilter').addEventListener('input',render);
 byId('filters').addEventListener('submit',event=>event.preventDefault());
 byId('resetFilters').addEventListener('click',()=>{byId('trackFilter').value='all';byId('statusFilter').value='all';byId('searchFilter').value='';render();});
 render();return {render,select(id){const run=view.runs.find(item=>item.id===id);if(run)detail(run);}};
}
const api={mount,number};if(typeof module!=='undefined'&&module.exports)module.exports=api;else root.TestingZoneView=api;
})(typeof globalThis!=='undefined'?globalThis:this);
