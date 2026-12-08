// Actual offline UI module + bounded DOM; no browser/server/network.
const assert=require('node:assert/strict'),fs=require('node:fs');
const api=require('../internal/testing_zone/view.js');
const view=JSON.parse(fs.readFileSync(process.argv[2],'utf8'));
class Element {
 constructor(tag='div',doc){this.tagName=tag;this.doc=doc;this.children=[];this.attributes={};this.listeners={};this.style={};this.hidden=false;this.value='';this._text='';}
 set textContent(v){this._text=String(v);this.children=[];}
 get textContent(){return this._text+this.children.map(n=>n.textContent).join(' ');}
 set innerHTML(v){throw Error('HTML sink prohibited');}
 get innerHTML(){throw Error('HTML sink prohibited');}
 appendChild(node){this.children.push(node);return node;}
 replaceChildren(...nodes){this._text='';this.children=nodes;}
 setAttribute(k,v){this.attributes[k]=v;}
 addEventListener(k,fn){(this.listeners[k]??=[]).push(fn);}
 emit(k,event={}){for(const fn of this.listeners[k]||[])fn(event);}
 focus(){this.doc.activeElement=this;}
}
const doc={nodes:{},createElement(tag){return new Element(tag,this)},getElementById(id){return this.nodes[id]??=new Element('div',this)}};
for(const id of ['trackFilter','statusFilter'])doc.getElementById(id).value='all';doc.getElementById('metricScope').value='main';
let network=false;global.fetch=()=>{network=true;throw Error('No network allowed')};
api.mount(view,doc);const n=id=>doc.getElementById(id);
assert.equal(n('runRows').children.length,view.runs.length);
assert(n('reportNotice').textContent.includes('SYNTHETIC'));
assert.equal(n('metricRows').children.length,view.runs[0].metrics.filter(m=>!m.subgroup).length);
n('metricScope').value='subgroup';n('metricScope').emit('change');
assert.equal(n('metricRows').children.length,view.runs[0].metrics.filter(m=>m.subgroup).length);
n('trackFilter').value='fantasy_xc';n('trackFilter').emit('change');
assert.equal(n('runRows').children.length,view.runs.filter(r=>r.track==='fantasy_xc').length);
n('statusFilter').value='failed';n('statusFilter').emit('change');assert.equal(n('runRows').children.length,1);
assert(n('runEvidence').textContent.includes('FAILED'));assert(n('metricRows').textContent.includes('Unavailable'));
assert(n('attemptRows').textContent.includes('failed'));assert(n('comparisonFigure').hidden);
n('runRows').children[0].children[1].children[0].emit('click');assert.equal(doc.activeElement,n('runTitle'));
n('statusFilter').value='unavailable';n('statusFilter').emit('change');assert.equal(n('runRows').children.length,1);
assert(n('metricRows').textContent.includes('Unavailable'));assert(n('runLimits').textContent.length>0);
n('statusFilter').value='not_run';n('statusFilter').emit('change');assert.equal(n('runRows').children.length,1);assert(n('attemptRows').textContent.includes('not_run'));
n('searchFilter').value='no-such-run';n('searchFilter').emit('input');assert(n('runDetail').hidden);assert(!n('emptyRuns').hidden);
n('resetFilters').emit('click');assert.equal(n('runRows').children.length,view.runs.length);assert(!n('runDetail').hidden);
let prevented=false;n('filters').emit('submit',{preventDefault(){prevented=true}});assert(prevented);
// Hostile text stays a literal text node even if a future adapter admits it.
const attack=JSON.parse(JSON.stringify(view));attack.runs[0].label='<img src=x onerror=evil()> __SCRIPT__';attack.runs[0].evidence='</script><script>evil()</script>';
api.mount(attack,doc);assert.equal(n('runTitle').textContent,attack.runs[0].label);assert.equal(n('runEvidence').textContent,attack.runs[0].evidence);
assert.equal(n('runTitle').children.length,0);assert.equal(network,false);
assert.equal(api.number(null),'Unavailable');assert.equal(api.number(0),'0');assert.equal(api.number(Infinity),'Unavailable');
console.log('PASS actual UI filters, grouping, failed/unavailable/not-run, reset, focus, literal text and no network');
