const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const builder = require('../static/js/fantasy-team-builder.js');
const fixture = JSON.parse(fs.readFileSync(path.join(__dirname,'fixtures/fantasy_team_builder/complete-pool-v1.json')));
const fresh=()=>structuredClone(fixture);
test('versioned complete eligible priced pool includes unknown and known DNS',()=>{
 const d=fresh();assert.equal(builder.validate(d),d);assert.equal(d.athletes.length,10);
 assert.equal(d.athletes[2].projections[0].p_start,null);assert.equal(d.athletes[4].projections[0].p_start,0);
 d.athletes.pop();assert.throws(()=>builder.validate(d),/Complete pool/);
});
test('source payload never mutates; personal q uses conditional expectation once',()=>{
 const d=fresh(),original=JSON.stringify(d),a=d.athletes[1];let s=builder.initial(d);
 const e=builder.expectation(d,s,a);assert.equal(e.mean,.75*(59+48));
 s=builder.edit(d,s,a.game_id,'fictional-sprint',.5);
 assert.equal(builder.expectation(d,s,a).mean,.5*59+.75*48);assert.equal(JSON.stringify(d),original);
});
test('unknown is not zero; unconditional-only mean cannot be rescaled',()=>{
 const d=fresh(),s=builder.initial(d);s.selected=[d.athletes[2].game_id];
 assert.equal(builder.summary(d,s).expected_points,null);assert.equal(builder.summary(d,s).unknown_contributions,2);
 d.athletes[2].projections[0].conditional_mean_points=null;d.athletes[2].projections[0].unconditional_mean_points=50;
 const t=builder.edit(d,s,d.athletes[2].game_id,'fictional-sprint',.8);
 assert.equal(builder.summary(d,t).expected_points,null);
});
test('known DNS stays locked, including saved controls',()=>{
 const d=fresh(),s=builder.initial(d),a=d.athletes[4];
 assert.throws(()=>builder.edit(d,s,a.game_id,'fictional-sprint',.5),/locked/);
 s.overrides[JSON.stringify([a.game_id,'fictional-sprint'])]=1;
 assert.throws(()=>builder.checkedState(d,s),/nonstarter/);
});
test('valid roster, exact sexes, budget and over-budget invalidity',()=>{
 const d=fresh(),s=builder.initial(d);s.selected=[d.athletes[0].game_id,d.athletes[1].game_id,d.athletes[5].game_id,d.athletes[6].game_id];
 let r=builder.summary(d,s);assert.equal(r.cost,91000);assert.equal(r.valid,true);assert.equal(r.expected_points,2*(68+57+.75*(59+48)));
 d.rules.budget_price_units=90000;assert.equal(builder.summary(d,s).valid,false);
 s.selected.push(d.athletes[3].game_id);assert.equal(builder.summary(d,s).valid,false);
});
test('marginal SD cannot become summed team risk, edits do not change that',()=>{
 const d=fresh();d.athletes[0].projections[0].uncertainty={availability:'marginal',sd_points:999,interval:[0,10000],joint_ref:null};
 builder.validate(d);const s=builder.initial(d);s.selected=[d.athletes[0].game_id];assert.equal(builder.summary(d,s).uncertainty,'unavailable');
 d.joint_uncertainty.availability='genuine_joint_scenarios';assert.throws(()=>builder.validate(d),/cannot validate joint/);
});
test('unsupported stage contribution stays unknown while ordinary contribution works',()=>{
 const d=fresh();d.events[1].format='TdS overall';for(const a of d.athletes){a.projections[1].conditional_mean_points=null;a.projections[1].unconditional_mean_points=null;}builder.validate(d);const s=builder.initial(d);s.selected=[d.athletes[0].game_id];
 const r=builder.summary(d,s);assert.equal(r.expected_points,null);assert.equal(r.known_subtotal,68);
});
test('source refresh versions cannot reuse stale browser controls',()=>{
 const d=fresh(),old=builder.storageKey(d);d.dataset_id='fictional-weekend-2031-v2';assert.notEqual(builder.storageKey(d),old);
 const s=builder.initial(d);s.selected=['forged'];assert.throws(()=>builder.checkedState(d,s),/differs/);
});
test('invalid numeric or identity data fails closed',()=>{
 for(const v of [NaN,Infinity,true,-.1,1.1,'0.5']){const d=fresh();d.athletes[1].projections[0].p_start=v;assert.throws(()=>builder.validate(d));}
 for(const v of [true,1.1,-1]){const d=fresh();d.athletes[0].price_units=v;assert.throws(()=>builder.validate(d));}
 const d=fresh();d.athletes[0].projections[0].p_start=null;assert.throws(()=>builder.validate(d),/Confirmed/);
});
test('reset restores null unknowns and selection constraints without source mutation',()=>{
 const d=fresh();let s=builder.edit(d,builder.initial(d),d.athletes[2].game_id,'fictional-sprint',.7);s.selected=[d.athletes[2].game_id];
 s=builder.initial(d);assert.deepEqual(s,{selected:[],overrides:{}});assert.equal(builder.expectation(d,s,d.athletes[2]).mean,null);
});
// Minimal DOM exercises the actual mount and event callbacks without a library/install.
class Element {
 constructor(tag,doc){this.tagName=tag;this.ownerDocument=doc;this.children=[];this.events={};this.dataset={};this.classList={add(){}};this.value='';this.checked=false;this.textContent='';}
 append(...nodes){this.children.push(...nodes);} replaceChildren(...nodes){this.children=[...nodes];} setAttribute(k,v){this[k]=v;}
 addEventListener(k,f){this.events[k]=f;} setCustomValidity(v){this.error=v;} reportValidity(){} click(){this.events.click?.();}
}
function dom(){const doc={createElement(tag){return new Element(tag,doc);},createTextNode(text){return {textContent:text};}};return new Element('section',doc);}
function descendants(x){return [x,...(x.children||[]).flatMap(descendants)];}
test('actual mounted control path: choose, edit, reset, keyboard-native controls and labels',()=>{
 const d=fresh(),host=dom(),storage=new Map(),api=builder.mount(host,d,{getItem:k=>storage.get(k),setItem:(k,v)=>storage.set(k,v)});
 const nodes=descendants(host),checks=nodes.filter(x=>x.type==='checkbox');assert.equal(checks.length,10);
 checks[0].checked=true;checks[0].events.change();assert.deepEqual(api.getState().selected,[d.athletes[0].game_id]);
 const nums=nodes.filter(x=>x.type==='number');assert.equal(nums.length,20);nums[4].value='70';nums[4].events.change();
 assert.equal(api.getState().overrides[JSON.stringify([d.athletes[2].game_id,'fictional-sprint'])],.7);
 assert.equal(nums[8].disabled,true);assert.ok(nodes.some(x=>x.role==='status'&&x['aria-live']==='polite'));
 api.reset();assert.equal(nums[4].value,'');assert.deepEqual(api.getState(),{selected:[],overrides:{}});
});
test('storage denied and unsafe labels stay text, no HTML injection route',()=>{
 const d=fresh();d.athletes[0].label='<img src=x onerror=alert(1)>';const host=dom();
 builder.mount(host,d,{getItem(){throw Error('denied');},setItem(){throw Error('denied');}});
 assert.ok(descendants(host).some(x=>x.textContent?.includes('could not be restored')));
 assert.ok(descendants(host).some(x=>x.textContent?.includes('<img src=x')));
 assert.ok(!fs.readFileSync(path.join(__dirname,'../static/js/fantasy-team-builder.js'),'utf8').includes('innerHTML'));
});

function physical(){const d=fresh();d.schema_version='fantasy-team-builder/v2';for(let i=0;i<d.events.length;i++){Object.assign(d.events[i],{eligible_sexes:[i===0?'M':'L'],eligibility_authority_ref:'fictional-physical/v1',eligibility_mapping_version:'1'});}for(const a of d.athletes)for(const p of a.projections){const e=d.events.find(e=>e.event_id===p.event_id);p.applicability=e.eligible_sexes.includes(a.sex)?'applicable':'not_applicable';if(p.applicability==='not_applicable')Object.assign(p,{participation_state:null,p_start:null,conditional_mean_points:null,unconditional_mean_points:null,uncertainty:{availability:'unavailable',sd_points:null,interval:null,joint_ref:null}});}return d;}
test('v2 physical opposite-sex event excluded, locked and never DNS',()=>{const d=physical(),a=d.athletes[0],s=builder.initial(d);assert.equal(builder.expectation(d,s,a).mean,68);assert.throws(()=>builder.edit(d,s,a.game_id,d.events[1].event_id,.4),/locked/);const host=dom();builder.mount(host,d,null);const nums=descendants(host).filter(x=>x.type==='number');assert.equal(nums[1].disabled,true);d.athletes[0].projections[1].participation_state='confirmed_dns';assert.throws(()=>builder.validate(d),/null/);});
test('v2 unknown event eligibility stays unknown rather than outside-target zero',()=>{const d=physical();d.events[0].eligible_sexes=null;for(const a of d.athletes)Object.assign(a.projections[0],{applicability:'unknown',participation_state:null,p_start:null,conditional_mean_points:null,unconditional_mean_points:null,uncertainty:{availability:'unavailable',sd_points:null,interval:null,joint_ref:null}});const s=builder.initial(d);assert.equal(builder.expectation(d,s,d.athletes[0]).mean,null);assert.throws(()=>builder.edit(d,s,d.athletes[0].game_id,d.events[0].event_id,.5),/locked/);});

test('v1 cannot smuggle v2 scope semantics into legacy expectation',()=>{const d=fresh();d.athletes[0].projections[0].applicability='not_applicable';assert.throws(()=>builder.validate(d),/requires v2/);});
