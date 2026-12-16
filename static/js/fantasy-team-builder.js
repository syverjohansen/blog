/* Reader-local FantasyXC editor. No network, account action, model tuning or optimiser. */
(function (root) {
  'use strict';
  const SCHEMA = 'fantasy-team-builder/v1';
  const require = (ok, why) => { if (!ok) throw new Error(why); };
  const finite = x => typeof x === 'number' && Number.isFinite(x);
  const integer = x => Number.isSafeInteger(x) && x >= 0;
  const stamp = x => typeof x === 'string' && /(?:Z|[+-]\d\d:\d\d)$/.test(x) && Number.isFinite(Date.parse(x));
  const text = x => typeof x === 'string' && x.trim().length > 0;
  const hash = x => typeof x === 'string' && /^[a-f0-9]{64}$/.test(x);
  const nullableNumber = x => x === null || finite(x);
  function validate(data) {
    require(data && [SCHEMA,'fantasy-team-builder/v2'].includes(data.schema_version), 'Unsupported builder data version.');
    require(text(data.dataset_id) && stamp(data.generated_at), 'Missing dataset identity or timestamp.');
    require(['legacy_surrogate','official_wc_points','fantasy_game_points'].includes(data.units), 'Unknown points units.');
    require(text(data.model.version) && hash(data.model.source_sha256) && stamp(data.model.forecast_asof) && Array.isArray(data.model.supported_formats), 'Missing model provenance.');
    require(text(data.rules.version) && text(data.rules.authority_ref) && integer(data.rules.budget_price_units), 'Invalid budget/rules.');
    require(stamp(data.rules.selection_deadline_utc), 'Selection deadline must be explicit.');
    for (const sex of ['M','L']) {
      const rule = data.rules.roster_by_sex[sex];
      require(rule && integer(rule.max) && (rule.exact === null || (integer(rule.exact) && rule.exact <= rule.max)), 'Invalid roster limits.');
    }
    require(text(data.price_snapshot.version) && stamp(data.price_snapshot.asof) && text(data.price_snapshot.authority_ref), 'Missing price provenance.');
    require(['complete_eligible_priced','partial','unknown'].includes(data.pool.completeness) && text(data.pool.authority_ref), 'Missing pool coverage.');
    require(Array.isArray(data.pool.eligible_priced_ids) && data.pool.eligible_priced_ids.every(text) && new Set(data.pool.eligible_priced_ids).size === data.pool.eligible_priced_ids.length, 'Invalid eligible pool identifiers.');
    require(Array.isArray(data.events) && data.events.length > 0 && Array.isArray(data.athletes), 'Missing pool/events.');
    const events = new Set();
    for (const e of data.events) {
      require(text(e.event_id) && !events.has(e.event_id) && (e.native_id === null || text(e.native_id)) && text(e.format), 'Invalid event identity.');
      events.add(e.event_id);
      if(data.schema_version==='fantasy-team-builder/v2') {
        require(e.eligible_sexes===null || (Array.isArray(e.eligible_sexes) && e.eligible_sexes.length>0 && new Set(e.eligible_sexes).size===e.eligible_sexes.length && e.eligible_sexes.every(x=>['M','L'].includes(x)) && text(e.eligibility_authority_ref) && text(e.eligibility_mapping_version)), 'Invalid physical-event eligibility authority.');
      }
      require(['confirmed','partial','missing'].includes(e.startlist.state) && text(e.startlist.authority_ref) && stamp(e.startlist.asof) && (e.startlist.refresh_after === null || stamp(e.startlist.refresh_after)), 'Invalid list status/provenance.');
    }
    const ids = new Set();
    for (const a of data.athletes) {
      require(text(a.game_id) && !ids.has(a.game_id) && text(a.label) && ['M','L'].includes(a.sex) && integer(a.price_units), 'Invalid or duplicate priced athlete.');
      ids.add(a.game_id);
      require((a.local_id === null || text(a.local_id)) && (a.fis_code === null || text(a.fis_code)), 'Identity namespaces must remain strings or null.');
      require(['game_only','verified','unresolved'].includes(a.identity_bridge.state) && text(a.identity_bridge.version), 'Missing identity bridge.');
      const seen = new Set();
      require(Array.isArray(a.projections), 'Missing per-event projections.');
      for (const p of a.projections) {
        require(events.has(p.event_id) && !seen.has(p.event_id), 'Projection event differs or repeats.'); seen.add(p.event_id);
        require(data.schema_version!=='fantasy-team-builder/v1' || !Object.hasOwn(p,'applicability'), 'Physical applicability requires v2 data.');
        if(data.schema_version==='fantasy-team-builder/v2') {
          const event=data.events.find(e=>e.event_id===p.event_id);
          const expected=event.eligible_sexes===null?'unknown':(event.eligible_sexes.includes(a.sex)?'applicable':'not_applicable');
          require(p.applicability===expected, 'Physical-event applicability differs.');
          if(expected!=='applicable') {
            require(['participation_state','p_start','conditional_mean_points','unconditional_mean_points'].every(k=>p[k]===null) && p.uncertainty.availability==='unavailable' && ['sd_points','interval','joint_ref'].every(k=>p.uncertainty[k]===null), 'Outside-target/unknown eligibility must remain null, not DNS.');
            continue;
          }
        }
        require(['confirmed_starter','confirmed_dns','estimated','unknown'].includes(p.participation_state), 'Unknown participation state.');
        require(p.p_start === null || (finite(p.p_start) && p.p_start >= 0 && p.p_start <= 1), 'Invalid start probability.');
        require(p.participation_state !== 'confirmed_dns' || p.p_start === 0, 'Known nonstarter must have source q=0.');
        require(p.participation_state !== 'confirmed_starter' || p.p_start === 1, 'Confirmed starter source q must equal one.');
        require(p.participation_state !== 'unknown' || p.p_start === null, 'Unknown participation is null.');
        require(p.participation_state !== 'estimated' || finite(p.p_start), 'Estimated participation needs a probability.');
        require(nullableNumber(p.conditional_mean_points) && nullableNumber(p.unconditional_mean_points) && (p.conditional_mean_points===null||p.conditional_mean_points>=0) && (p.unconditional_mean_points===null||p.unconditional_mean_points>=0), 'Point means must be finite nonnegative or unknown.');
        const supported=data.model.supported_formats.includes(data.events.find(e=>e.event_id===p.event_id).format);
        require(supported || (p.conditional_mean_points===null && p.unconditional_mean_points===null), 'Unsupported format needs explicit unknown means.');
        const u = p.uncertainty;
        require(u && ['unavailable','marginal','joint'].includes(u.availability) && (u.sd_points === null || (finite(u.sd_points) && u.sd_points >= 0)), 'Invalid marginal uncertainty.');
        require(u.interval === null || (Array.isArray(u.interval) && u.interval.length === 2 && u.interval.every(finite) && u.interval[0] <= u.interval[1]), 'Invalid interval.');
        require(u.joint_ref === null, 'Joint scenario risk is unavailable in this editor.');
        require(u.availability !== 'joint', 'Joint scenario risk is unavailable in this editor.');
        require(u.availability !== 'unavailable' || (u.sd_points===null && u.interval===null), 'Unavailable uncertainty cannot carry values.');
        require(u.availability !== 'marginal' || u.sd_points!==null || u.interval!==null, 'Marginal uncertainty needs source values.');
      }
      // Keep unsupported/unmodelled athletes, but make each missing contribution explicit.
      require(seen.size === events.size, 'Every athlete needs explicit per-event unknowns.');
    }
    if (data.pool.completeness === 'complete_eligible_priced') {
      require(ids.size === data.pool.eligible_priced_ids.length && data.pool.eligible_priced_ids.every(id => ids.has(id)), 'Complete pool cannot omit eligible athletes.');
    } else {
      require([...ids].every(id => data.pool.eligible_priced_ids.includes(id)), 'Athlete not in supplied eligible pool.');
    }
    require(data.joint_uncertainty.availability === 'unavailable' && ['scenario_set_id','producer_contract_version','scenario_body_sha256'].every(k => data.joint_uncertainty[k] === null), 'This editor cannot validate joint scenario risk; use unavailable.');
    return data;
  }
  const key = (id, event) => JSON.stringify([id, event]);
  function initial(data) { validate(data); return {selected: [], overrides: {}}; }
  function checkedState(data, saved) {
    require(saved && Array.isArray(saved.selected) && saved.overrides && typeof saved.overrides === 'object' && !Array.isArray(saved.overrides), 'Invalid saved controls.');
    const ids = new Set(data.athletes.map(a => a.game_id));
    require(new Set(saved.selected).size === saved.selected.length && saved.selected.every(id => ids.has(id)), 'Saved lineup differs from dataset.');
    const allowed = new Map(data.athletes.flatMap(a => a.projections.map(p => [key(a.game_id,p.event_id),p])));
    for (const [k,v] of Object.entries(saved.overrides)) {
      require(allowed.has(k) && allowed.get(k).participation_state !== 'confirmed_dns' && (allowed.get(k).applicability===undefined || allowed.get(k).applicability==='applicable'), 'Saved override cannot change known nonstarter.');
      require(v === null || (finite(v) && v >= 0 && v <= 1), 'Invalid saved personal probability.');
    }
    return {selected: [...saved.selected], overrides: {...saved.overrides}};
  }
  function edit(data, state, id, event, value) {
    const a = data.athletes.find(a => a.game_id === id); require(a, 'Unknown game athlete.');
    const p = a.projections.find(p => p.event_id === event); require(p && p.participation_state !== 'confirmed_dns' && (p.applicability===undefined || p.applicability==='applicable'), 'Known nonstarter is locked.');
    require(value === null || (finite(value) && value >= 0 && value <= 1), 'Enter a percentage from 0 to 100, or leave unknown.');
    const next = checkedState(data,state); next.overrides[key(id,event)] = value; return next;
  }
  function expectation(data, state, athlete) {
    let subtotal = 0, missing = 0, edited = false;
    for (const p of athlete.projections) {
      if(p.applicability==='not_applicable') continue;
      if(p.applicability==='unknown') { missing++; continue; }
      const k = key(athlete.game_id,p.event_id), own = Object.hasOwn(state.overrides,k);
      const q = own ? state.overrides[k] : p.p_start; edited ||= own;
      // An unsupported stage/overall law cannot erase retained awards via q0.
      if (!data.model.supported_formats.includes(data.events.find(e=>e.event_id===p.event_id).format)) { missing++; continue; }
      // Ordinary-race no-start-zero contribution is explicit, not a TdS law.
      if (q === 0) continue;
      if (q === null || p.conditional_mean_points === null) missing++;
      else subtotal += q * p.conditional_mean_points;
    }
    return {mean: missing ? null : subtotal, subtotal, missing, edited};
  }
  function summary(data, state) {
    checkedState(data,state);
    const selected = data.athletes.filter(a=>state.selected.includes(a.game_id)), counts={M:0,L:0};
    let cost=0, subtotal=0, missing=0;
    for (const a of selected) { cost += a.price_units; counts[a.sex]++; const e=expectation(data,state,a); subtotal+=e.subtotal; missing+=e.missing; }
    const issues=[];
    if (cost > data.rules.budget_price_units) issues.push('Over budget.');
    for (const sex of ['M','L']) {
      const r=data.rules.roster_by_sex[sex];
      if (counts[sex]>r.max || (r.exact!==null && counts[sex]!==r.exact)) issues.push((sex==='M'?'Men':'Women')+': select '+(r.exact===null?'at most '+r.max:r.exact)+'.');
    }
    return {cost, remaining:data.rules.budget_price_units-cost, counts, issues, valid:issues.length===0,
            expected_points:missing?null:subtotal, known_subtotal:subtotal, unknown_contributions:missing,
            uncertainty:'unavailable'};
  }
  const storageKey = data => 'fantasy-team-builder:'+(data.schema_version==='fantasy-team-builder/v2'?'v2:':'')+data.dataset_id+':'+data.model.source_sha256+':'+data.price_snapshot.version;
  function mount(host, data, storage) {
    validate(data); let state=initial(data), storageNote='';
    const document=host.ownerDocument, el=(tag,text,cls)=>{const x=document.createElement(tag);if(text!==undefined)x.textContent=text;if(cls)x.className=cls;return x;};
    try {const raw=storage && storage.getItem(storageKey(data));if(raw)state=checkedState(data,JSON.parse(raw));}
    catch (_) {storageNote='Saved controls could not be restored. Source values are shown.';}
    host.replaceChildren();host.classList.add('ftb');
    const title=el('h3','Build your team');host.append(title);
    const notice=el('p',data.fixture?'Fictional example • no real athletes, prices or recommendations.':'Explore your lineup using this post’s versioned model and prices.','ftb-notice');host.append(notice);
    const units={legacy_surrogate:'Legacy performance-point surrogate, not official or game scoring.',official_wc_points:'Expected official World Cup points.',fantasy_game_points:'Expected FantasyXC game points.'};
    host.append(el('p',units[data.units]+' Personal start probabilities change your expected-points calculation only; model forecasts stay unchanged.'));
    const lists=data.events.map(e=>e.startlist.state);
    host.append(el('p',(lists.every(x=>x==='confirmed')?'Confirmed lists.':'Provisional field: '+[...new Set(lists)].join(' / ')+' startlists.')+' Eligible priced pool: '+data.pool.completeness.replaceAll('_',' ')+'. Unknown participation is not a nonstarter.','ftb-notice'));
    const provenance=el('details');provenance.append(el('summary','Sources, coverage and model limits'));
    provenance.append(el('p','Pool: '+data.pool.completeness+' ('+data.athletes.length+' priced entries). Model '+data.model.version+'; forecast '+data.model.forecast_asof+'; prices '+data.price_snapshot.asof+'.'));
    for(const e of data.events)provenance.append(el('p',e.event_id+' · '+e.format+' · list '+e.startlist.state+' · '+e.startlist.asof+' · source '+e.startlist.authority_ref+(data.model.supported_formats.includes(e.format)?'':' · scoring unsupported; expectation unknown.')));
    provenance.append(el('p','Joint team uncertainty unavailable. Marginal standard deviations and quantiles are never added. No account submission.'));
    host.append(provenance);
    host.append(el('p','Selection deadline: '+data.rules.selection_deadline_utc+(Date.now()>=Date.parse(data.rules.selection_deadline_utc)?' — closed; exploratory only.':'')));
    const live=el('div',undefined,'ftb-summary');live.setAttribute('role','status');live.setAttribute('aria-live','polite');live.setAttribute('aria-atomic','true');host.append(live);
    const note=el('p',storageNote,'ftb-note');host.append(note);
    const controls=el('div',undefined,'ftb-tools');
    const searchLabel=el('label','Find athlete '), search=el('input');search.type='search';searchLabel.append(search);controls.append(searchLabel);
    const sexLabel=el('label','Show '), sexSelect=el('select');for(const [v,t] of [['','All athletes'],['M','Men'],['L','Women']]){const o=el('option',t);o.value=v;sexSelect.append(o);}sexLabel.append(sexSelect);controls.append(sexLabel);
    const reset=el('button','Reset personal controls');reset.type='button';controls.append(reset);host.append(controls);
    const list=el('div',undefined,'ftb-pool');host.append(list);
    const records=[];
    function save() { try {if(storage)storage.setItem(storageKey(data),JSON.stringify(state));}catch(_){note.textContent='Browser storage unavailable. Controls still work for this page visit.';} }
    function update() {
      const s=summary(data,state);live.replaceChildren();
      live.append(el('strong',s.valid?'Valid roster':'Roster incomplete or invalid'));
      live.append(el('p',s.counts.M+' men · '+s.counts.L+' women · Cost '+s.cost.toLocaleString()+' / '+data.rules.budget_price_units.toLocaleString()+' · Remaining '+s.remaining.toLocaleString()));
      live.append(el('p',s.expected_points===null?'Team expectation unknown · known subtotal '+s.known_subtotal.toFixed(1)+' · '+s.unknown_contributions+' unknown event contributions.':'Expected team points: '+s.expected_points.toFixed(1)));
      if(s.issues.length)live.append(el('p',s.issues.join(' ')));
      live.append(el('small','Expectation uses your start assumptions; no joint team risk estimate.'));
      for(const r of records){const e=expectation(data,state,r.a);r.points.textContent=e.mean===null?'Expected points unknown':'Expected points '+e.mean.toFixed(1);r.points.textContent+=e.edited?' · personal assumptions':' · source assumptions';r.select.checked=state.selected.includes(r.a.game_id);}
    }
    for(const a of data.athletes) {
      const card=el('article',undefined,'ftb-athlete');
      const choose=el('label'), checkbox=el('input');checkbox.type='checkbox';choose.append(checkbox,document.createTextNode(' '+a.label+' · '+(a.sex==='M'?'Men':'Women')));card.append(choose);
      card.append(el('p','Price '+a.price_units.toLocaleString()+' · '+({game_only:'catalog identity',verified:'registry identity verified',unresolved:'registry identity unresolved'}[a.identity_bridge.state]),'ftb-price'));
      if(a.projections.every(p=>p.participation_state==='confirmed_dns'))card.append(el('p','Known nonstarter · source start probabilities locked.'));
      else if(a.projections.some(p=>p.participation_state==='unknown'))card.append(el('p','Participation unknown for at least one event.'));
      const points=el('p');card.append(points);
      const personal=el('details');personal.append(el('summary','Start probabilities'));
      const editors=[];
      for(const p of a.projections) {
        const label=el('label',p.event_id+' ('+(p.applicability && p.applicability!=='applicable'?p.applicability:p.participation_state).replaceAll('_',' ')+') '), input=el('input');
        input.type='number';input.min='0';input.max='100';input.step='any';input.inputMode='decimal';input.placeholder='Unknown';input.disabled=p.participation_state==='confirmed_dns'||(p.applicability!==undefined&&p.applicability!=='applicable');
        const setInput=()=>{const k=key(a.game_id,p.event_id),v=Object.hasOwn(state.overrides,k)?state.overrides[k]:p.p_start;input.value=v===null?'':String(v*100);};setInput();
        label.append(input,document.createTextNode('%'));personal.append(label);
        personal.append(el('small','Source: '+(p.p_start===null?'unknown':(p.p_start*100)+'%')+(p.applicability==='not_applicable'?' · outside this event target, locked.':p.applicability==='unknown'?' · event eligibility unknown, locked.':input.disabled?' · known nonstarter, locked.':' · blank means unknown.')));
        input.addEventListener('change',()=>{try {state=edit(data,state,a.game_id,p.event_id,input.value.trim()===''?null:Number(input.value)/100);input.setCustomValidity('');save();update();}catch(e){input.setCustomValidity(e.message);input.reportValidity();}});editors.push(setInput);
      }
      card.append(personal);list.append(card);
      checkbox.addEventListener('change',()=>{state.selected=checkbox.checked?[...state.selected,a.game_id]:state.selected.filter(x=>x!==a.game_id);save();update();});
      records.push({a,card,select:checkbox,points,editors});
    }
    function filter() {for(const r of records)r.card.hidden=!!((sexSelect.value&&r.a.sex!==sexSelect.value)||!r.a.label.toLocaleLowerCase().includes(search.value.toLocaleLowerCase()));}
    search.addEventListener('input',filter);sexSelect.addEventListener('change',filter);
    reset.addEventListener('click',()=>{state=initial(data);search.value='';sexSelect.value='';for(const r of records)r.editors.forEach(f=>f());filter();save();note.textContent='Source values restored, including unknowns. Lineup cleared.';update();});
    update();return {getState:()=>checkedState(data,state),reset:()=>reset.click()};
  }
  const api={validate,initial,checkedState,edit,expectation,summary,storageKey,mount};
  if(typeof module!=='undefined'&&module.exports)module.exports=api;
  root.FantasyTeamBuilder=api;
  if(root.document)root.document.addEventListener('DOMContentLoaded',()=>{
    for(const host of root.document.querySelectorAll('[data-fantasy-builder]'))try {
      const script=root.document.getElementById(host.dataset.fantasyBuilder);require(script,'Missing versioned pool.');
      let storage;try{storage=root.localStorage;}catch(_){storage=null;}mount(host,JSON.parse(script.textContent),storage);
    }catch(e){host.textContent='Team builder unavailable: '+e.message;host.setAttribute('role','status');}
  });
})(typeof window!=='undefined'?window:globalThis);
