/* Dated qualified history is separate from unrebuilt legacy/current data. */
(function(root){
'use strict';
const names=root.AlpineDisplayNames||(typeof module!=='undefined'&&module.exports?require('./alpine-display-names.js'):null);
const base='/python/alpine/excel365/qualified/2026-11-29/';
function legacyRows(rows, snapshot, sex){
    if(!snapshot || snapshot.unavailable) return rows;
    const keys=new Set(snapshot.event_scope.filter(e=>e.sex===sex).map(e=>e.season+':'+e.race+':'+e.date));
    return rows.filter(r=>!keys.has(Number(r.Season)+':'+Number(r.Race)+':'+String(r.Date).slice(0,10)));
}
function node(doc,tag,text){const n=doc.createElement(tag);if(text!==undefined)n.textContent=String(text);return n;}
function table(doc,host,title,headers,rows){
    host.appendChild(node(doc,'h3',title));const wrap=node(doc,'div');wrap.style.overflowX='auto';wrap.tabIndex=0;wrap.setAttribute('role','region');wrap.setAttribute('aria-label',title);
    const t=node(doc,'table');t.className='table';const head=node(doc,'thead'),tr=node(doc,'tr');headers.forEach(h=>{const c=node(doc,'th',h);c.scope='col';tr.appendChild(c);});head.appendChild(tr);t.appendChild(head);
    const body=node(doc,'tbody');rows.forEach(values=>{const r=node(doc,'tr');values.forEach(v=>{const c=node(doc,'td');if(v&&v.nodeType===1)c.appendChild(v);else c.textContent=v===null||v===undefined?'—':String(v);r.appendChild(c);});body.appendChild(r);});t.appendChild(body);wrap.appendChild(t);host.appendChild(wrap);
}
function render(doc,host,snapshot){
    host.textContent='';if(!snapshot)return;
    if(snapshot.unavailable){host.appendChild(node(doc,'p','A corrected snapshot is unavailable. The remaining table is legacy history, not a corrected continuation.'));return;}
    host.appendChild(node(doc,'h2',(snapshot.display_name?snapshot.display_name+' — ':'')+'Corrected snapshot through '+snapshot.as_of));host.appendChild(node(doc,'p',snapshot.notice));
    table(doc,host,'Dated ratings (not current global ratings)',Object.keys(snapshot.current_ratings),[Object.values(snapshot.current_ratings).map(x=>Number(x).toFixed(1))]);
    const scope=new Map(snapshot.event_scope.map(e=>[e.event_id,e]));
    function raceLink(id){const e=scope.get(id),a=node(doc,'a',e.discipline+' #'+e.race);a.href='/alpine/races/race/?year='+encodeURIComponent(e.season)+'&race='+encodeURIComponent(e.race)+'&gender='+encodeURIComponent(e.sex);return a;}
    table(doc,host,'Eligible race rating history',['Date','Event','Place','Previous Elo','New Elo','Change'],snapshot.rating_history.map(r=>[scope.get(r.event_id).date,raceLink(r.event_id),names.place(r),r.previous_elo.toFixed(1),r.new_elo.toFixed(1),Number.isFinite(r.change)?r.change.toFixed(1):'Not recorded']));
    table(doc,host,'Official classified results — separate from rating order',['Date','Event','Place'],snapshot.official_results.map(r=>[scope.get(r.event_id).date,raceLink(r.event_id),r.official_place]));
    host.appendChild(node(doc,'p','The legacy history below excludes these corrected events. Other dates and current/global values remain legacy; no rating line is joined across the correction boundary.'));
}
async function load(fetcher,sex,id){
    const response=await fetcher(base+'index.json');if(response.status===404)return {unavailable:true};if(!response.ok)throw Error('Snapshot index unavailable');const index=await response.json();
    const relative=index.athletes[sex+':'+id];if(!relative)return null;
    if(index.as_of!=='2026-11-29'||!new RegExp('^'+sex+'/[0-9]+\\.json$').test(relative))throw Error('Invalid snapshot scope');
    const r=await fetcher(base+relative);if(!r.ok)throw Error('Snapshot athlete unavailable');const data=await r.json();
    if(data.sex!==sex||String(data.canonical_athlete_id)!==String(id)||data.as_of!==index.as_of||data.latest_global_state!==false)throw Error('Snapshot identity/chronology mismatch');
    const profiles=await names.loadProfiles(fetcher,sex);
    const last=data.rating_history[data.rating_history.length-1]||{};
    const actor=names.decorate([{...last,id:data.canonical_athlete_id}],profiles,sex)[0];
    return {...data,display_name:actor.display_name,display_name_source:actor.display_name_source,
        rating_history:names.decorate(data.rating_history,profiles,sex),official_results:names.decorate(data.official_results,profiles,sex)};
}
const api={legacyRows,render,load};if(typeof module!=='undefined'&&module.exports)module.exports=api;root.AlpineQualifiedSnapshot=api;
if(root.document){
 const query=new URLSearchParams(root.location.search),sex=query.get('gender')?.toUpperCase(),id=query.get('id');
 api.ready=['M','L'].includes(sex)&&/^[0-9]+$/.test(id||'')?load(root.fetch.bind(root),sex,id).catch(()=>({unavailable:true})):Promise.resolve(null);
 root.document.addEventListener('DOMContentLoaded',async()=>{const host=root.document.getElementById('qualified-snapshot');if(host)render(root.document,host,await api.ready);});
}
})(typeof window!=='undefined'?window:globalThis);
