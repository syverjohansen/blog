// Execute the actual page callback with synthetic source metadata; no browser/server.
const fs=require('fs'),path=require('path'),vm=require('vm'),assert=require('assert');
const partial=fs.readFileSync(path.join(__dirname,'../layouts/partials/alpine/race-results.html'),'utf8');
const code=partial.split('<script>')[1].split('</script>')[0];
const labels={city:'<img src=x onerror="globalThis.__injected=294">',country:'<svg onload="globalThis.__injected=294">',distance:'<script>globalThis.__injected=294</script>'};
let callback;const nodes={};
function element(tag='div') {return {tagName:tag,textContent:'',innerHTML:'',children:[],style:{},classList:{add(){},remove(){}},appendChild(child){this.children.push(child)},replaceChildren(...children){this.children=children}}}
const errors=[];
const context={URLSearchParams,Date,Number,console:{log(){},error(e){errors.push(e)}},window:{location:{search:'?year=2027&race=5&gender=L'}},
 document:{addEventListener(_,fn){callback=fn},getElementById(id){if(!nodes[id]){nodes[id]=element();if(id==='raceInfo')Object.defineProperty(nodes[id],'innerHTML',{set(){throw Error('metadata interpreted as HTML')},get(){return ''}})}return nodes[id]},querySelector(){return null},createElement:element},
 fetch:async url=>({ok:true,json:async()=>url.endsWith('summary.json')?[{race_number:5,date:'2026-11-29',event:'World Cup',...labels}]:[]}),
 AlpineDisplayNames:require('../static/js/alpine-display-names.js'),
 AlpineRaceResults:{visibleRows:x=>x,caption:()=>'',context:()=>'',render(){}}};
vm.createContext(context);vm.runInContext(code,context);
(async()=>{await callback();assert.equal(errors.length,0);const p=nodes.raceInfo.children;assert.equal(p.length,3);assert(p.every(n=>n.tagName==='p'));assert.equal(p[1].textContent,`${labels.city}, ${labels.country}`);assert.equal(p[2].textContent,labels.distance);assert.equal(context.__injected,undefined);assert(p.every(n=>n.children.length===0));console.log('PASS literal metadata city/country/discipline in actual page callback; no HTML sink or execution');})().catch(e=>{console.error(e);process.exitCode=1});
