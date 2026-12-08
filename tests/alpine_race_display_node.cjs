const assert=require('node:assert/strict');
const view=require('../static/js/alpine-race-results.js');
let input='';process.stdin.on('data',x=>input+=x);process.stdin.on('end',()=>{
 const rows=JSON.parse(input);
 class Element {
  constructor(tag){this.tag=tag;this.children=[];this.text='';}
  set textContent(value){this.text=String(value);this.children=[];}
  get textContent(){return this.text+this.children.map(c=>c.textContent).join('');}
  appendChild(child){this.children.push(child);}
  set innerHTML(value){throw new Error('Unsafe HTML interpolation');}
 }
 const doc={createElement:tag=>new Element(tag)};const body=new Element('tbody');
 rows[0].id=42;rows[0].skier='<script>literal source name</script>';
 const internalDns={...rows[0],result_status:'DNS1',elo_order:null};
 const visible=view.render(doc,body,[...rows,internalDns],'L');
 assert.equal(visible.length,61);assert.equal(body.children.length,61);
 assert.equal(body.children[0].children.length,10);assert.equal(body.children[27].children[0].textContent,'—');
 assert.equal(body.children[27].children[1].textContent,'DNF2');assert.equal(body.children[27].children[2].textContent,'28');
 assert.equal(body.children[27].children[7].textContent,'Not recorded');
 const anchors=(node)=>node.children.flatMap(child=>[...(child.tag==='a'?[child]:[]),...anchors(child)]);
 const links=anchors(body);assert.equal(links.filter(a=>a.href.startsWith('/alpine/')).length,1);
 assert.equal(links.filter(a=>a.href.startsWith('https://www.fis-ski.com/')).length,61);
 assert.equal(body.children[0].children[3].children[0].textContent,'<script>literal source name</script>');
 assert(view.caption(visible,false).includes('DNS2 remains visible'));
 assert.equal(visible.filter(r=>r.official_place!==null).length,27);assert.equal(visible.filter(r=>r.elo_order===50).length,12);
 const dns2=rows.map((r,i)=>i===27?{...r,result_status:'DNS2'}:r);assert.equal(view.visibleRows(dns2).length,61);
 const legacy=[{id:7,place:1,skier:'Legacy',nation:'NOR',previous_elo:1300,new_elo:1310,change:10}];
 view.render(doc,body,legacy,'L');assert.equal(body.children.length,1);assert.equal(body.children[0].children[7].textContent,'1300.0');
 assert(view.caption(legacy,false).includes('Classified archive only'));assert(view.caption(legacy,true).includes('not official'));
 console.log('PASS 61 participants; DNS1 hidden/DNS2 retained; 27 official places; native IDs; null ratings; legacy; safe DOM');
});
