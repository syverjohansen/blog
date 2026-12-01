/* Fitted component behavior. Synthetic cases are tests, never public forecasts. */
const { test } = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const math = require('../static/models/scenario-math.js');
const legacy = JSON.parse(fs.readFileSync('static/models/explorer.json')).scenarios[0];
const original = legacy.athletes.find(a => a.supported);
function fixture(parts) {
  return {...structuredClone(original), base_components: parts,
    base: Object.values(parts).reduce((sum, n) => sum + n, 0)};
}
test('retained fill, extra samples and fallback reconcile without being confused with adjustments', () => {
  const a = fixture({history: 30, gam_fill: 12, gam_variance: 3, fallback: 5});
  const baseline = math.score(a, legacy.target);
  assert.equal(baseline.base, 50);
  assert.deepEqual(baseline.base_components, a.base_components);
  const snapshot = JSON.stringify(a);
  math.score(a, {period: 5, altitude_band: 'low'});
  assert.equal(JSON.stringify(a), snapshot);
  assert.deepEqual(math.score(a, legacy.target), baseline);
});
test('unknown or missing retained terms never become zero', () => {
  for (const key of ['history', 'gam_fill', 'gam_variance', 'fallback']) {
    const a = fixture({history: 30, gam_fill: 12, gam_variance: 0, fallback: 0});
    a.base_components[key] = null;
    assert.throws(() => math.score(a, legacy.target), /reconcile/);
    delete a.base_components[key];
    assert.throws(() => math.score(a, legacy.target), /reconcile/);
  }
  const a = fixture({history: 30, gam_fill: 12, gam_variance: 0, fallback: 0});
  a.base++;
  assert.throws(() => math.score(a, legacy.target), /reconcile/);
});
test('identity-unresolved reference row stays withheld even if it contains numeric terms', () => {
  const a = {...fixture({history: 30, gam_fill: 12, gam_variance: 0, fallback: 0}),
    id: 'reference:340', canonical_id: null, supported: false};
  assert.equal(math.score(a, legacy.target), null);
  assert.equal(math.ranking([a], legacy.target)[0].rank, null);
});
test('production waterfall includes real fill and fallback addends with readable text', () => {
  const source = fs.readFileSync('static/models/zone.js', 'utf8');
  const c = math.score(fixture({history: 30, gam_fill: 12, gam_variance: 3, fallback: 5}), legacy.target);
  const helpers = source.slice(source.indexOf('  const svg ='), source.indexOf('  function target('));
  const renderer = source.slice(source.indexOf('  function waterfall('), source.indexOf('  function comparison('));
  const html = vm.runInNewContext(`${helpers}\n${renderer}\nwaterfall('Test athlete', c);`,
    {c, escape: String, number: n => n.toFixed(2), signed: n => n.toFixed(2), colors: ['#337ab7']});
  assert.match(html, />GAM fill</);
  assert.match(html, />GAM extra</);
  assert.match(html, />Fallback</);
  assert.match(html, /retained GAM fill 12.00/);
  assert.match(html, /font-size="14"/);
  assert.doesNotMatch(html, /undefined|NaN/);
});
test('actual retained-sample disclosure separates model fills from observed results', () => {
  const source = fs.readFileSync('static/models/zone.js', 'utf8');
  const renderer = source.slice(source.indexOf('  function retainedSamples('), source.indexOf('  function historyView('));
  const athlete = {supported:true, name:'Test athlete', fixed_samples:[
    {kind:'history', points:80, weight:3, normalized_weight:.75, contribution:60},
    {kind:'gam_fill', points:60, weight:1, normalized_weight:.25, contribution:15},
  ]};
  const context = {athlete, current:{fitted:true}, escape:String, number:n=>n.toFixed(2)};
  const html = vm.runInNewContext(`${renderer}\nretainedSamples(athlete);`, context);
  assert.match(html, /Observed history/);
  assert.match(html, /Retained GAM fill/);
  assert.match(html, /25.00%/);
  assert.match(html, /15.00/);
  context.athlete.supported=false;
  assert.equal(vm.runInNewContext(`${renderer}\nretainedSamples(athlete);`, context), '');
});
async function runLoader(fitted, earlier) {
  const source = fs.readFileSync('static/models/zone.js', 'utf8');
  const loader = source.slice(source.indexOf('  const dataSources ='), source.indexOf('  const cohort ='));
  const warning = {hidden:true,textContent:''};
  const context = vm.createContext({
    $:id => id==='model-zone-main' ? {dataset:{fittedUrl:'fit.json',scenarioUrl:'old.json'}} : warning,
    fetch:async url => {
      const data = url==='fit.json' ? fitted : earlier;
      return {ok:data!==null,json:async()=>({scenarios:data})};
    },
  });
  vm.runInContext('let scenarios=[], ready=false; let choices=0; function choose(){ choices++; }',context);
  await vm.runInContext(loader,context);
  return {result:JSON.parse(vm.runInContext('JSON.stringify({scenarios,ready,choices})',context)),warning};
}
test('fitted input failure retains only the loaded earlier snapshot with an explicit warning', async () => {
  const {result,warning}=await runLoader(null,[{id:'original-eight'}]);
  assert.deepEqual(result.scenarios,[{id:'original-eight'}]);
  assert.match(warning.textContent,/Retained fitted inputs could not load/);
  assert.equal(warning.hidden,false);
});
test('old data failure does not prevent a separately loaded fitted snapshot', async () => {
  const {result,warning}=await runLoader([{id:'derived-fitted'}],null);
  assert.deepEqual(result.scenarios,[{id:'derived-fitted'}]);
  assert.match(warning.textContent,/Earlier complete-history inputs could not load/);
});
test('snapshot identity collisions fail closed rather than joining by sport/date', async () => {
  const {result,warning}=await runLoader([{id:'duplicate'}],[{id:'duplicate'}]);
  assert.deepEqual(result.scenarios,[]);
  assert.match(warning.textContent,/could not load safely/);
});
const fitted = JSON.parse(fs.readFileSync('static/models/fitted-explorer.json')).scenarios[0];
const fittedParity = JSON.parse(fs.readFileSync('research/model-zone-fitted-20261201/source-parity-cases.json'));
const near = (a,b) => assert.ok(Math.abs(a-b)<1e-8, `${a} != ${b}`);
test('all 830 frozen fitted cells and supported ranks match actual browser arithmetic', () => {
  let cells=0;
  for(let period=1;period<=5;period++) for(const altitude_band of ['low','high']) {
    const rows=math.ranking(fitted.athletes,{period,altitude_band});
    assert.equal(rows.filter(r=>r.components).length,83);
    for(const row of rows) {
      if(!row.athlete.supported) {assert.equal(row.components,null);assert.equal(row.rank,null);continue;}
      const c=row.athlete.targets.find(c=>c.period===period&&c.altitude_band===altitude_band);
      near(row.components.mean,c.mean);near(row.components.raw_sd,c.raw_sd);
      near(row.components.simulation_sd,c.simulation_sd);
      assert.equal(row.rank,c.mean_rank_supported_subset);cells++;
    }
  }
  assert.equal(cells,830);
});
test('all 166 separately source-called baseline/changed cases are exactly bound to this snapshot', () => {
  assert.equal(fittedParity.scenario_id,fitted.id);
  assert.deepEqual(fittedParity.source_binding,fitted.source_binding);
  assert.equal(fittedParity.cases.length,83);
  for(const fixture of fittedParity.cases) {
    const athlete=fitted.athletes.find(a=>a.id===fixture.athlete_id);
    assert.deepEqual(athlete.base_components,fixture.base_components);
    for(const key of ['baseline','changed']) {
      const c=fixture[key], actual=math.score(athlete,c);
      for(const term of ['mean','raw_sd','simulation_sd'])near(actual[term],c[term]);
      near(actual.period,c.period_delta);near(actual.altitude,c.altitude_delta);
    }
  }
});
test('Amundsen has actual 16+2 inputs; fixed-fill reset leaves all 807 draws unchanged', () => {
  const athlete=fitted.athletes.find(a=>a.id==='5449');
  assert.equal(athlete.coverage.history_used,16);assert.equal(athlete.coverage.fill_count,2);
  near(athlete.base_components.history,82.3322550179202);
  near(athlete.base_components.gam_fill,.593931445712445);
  near(math.score(athlete,fitted.target).mean,94.8519435067678);
  const original=JSON.stringify(fitted), baseline=math.ranking(fitted.athletes,fitted.target);
  math.ranking(fitted.athletes,fitted.changed_target);
  assert.deepEqual(math.ranking(fitted.athletes,fitted.target),baseline);
  assert.equal(JSON.stringify(fitted),original);
  assert.equal(fitted.athletes.reduce((sum,a)=>sum+a.fixed_samples.filter(s=>s.kind==='gam_fill').length,0),807);
});
function domNodes() {
  const nodes=new Map();
  const $=id=>{if(!nodes.has(id))nodes.set(id,{value:'',innerHTML:'',textContent:'',hidden:false,replaceChildren(){this.innerHTML='';}});return nodes.get(id);};
  return $;
}
test('production context and input view retain 84 rows while labeling fitted 83 and failed provenance', () => {
  const source=fs.readFileSync('static/models/zone.js','utf8'), $=domNodes();
  const load=source.slice(source.indexOf('  function loadScenario('),source.indexOf('  function choose('));
  const ref=source.slice(source.indexOf('  function referenceTable('),source.indexOf('  function retainedSamples('));
  const context=vm.createContext({$,math,scenario:fitted,escape:String,number:n=>Number.isFinite(n)?n.toFixed(2):'—',historyView(){},updateScenario(){}});
  vm.runInContext(`let current, baseline;\n${ref}\n${load}\nloadScenario(scenario);`,context);
  assert.match($('explorer-context').innerHTML,/83 of 84/);
  assert.match($('explorer-context').innerHTML,/original producer job failed finalization/);
  assert.match($('explorer-context').innerHTML,/Input label November 30; capture generated December 1/);
  assert.match($('explorer-context').innerHTML,/not official Davos entries/);
  assert.equal(($('reference-field-body').innerHTML.match(/<tr>/g)||[]).length,84);
  assert.match($('reference-field-body').innerHTML,/Unresolved historical reference identity/);
  assert.match($('history-athlete').innerHTML,/reference:340/);
  assert.equal($('compare-a').value,'5449');
  assert.match($('scenario-provenance').innerHTML,/46666564506/);
});
test('production history uses observed-only shares while retaining true fill denominator in disclosure', () => {
  const source=fs.readFileSync('static/models/zone.js','utf8'), $=domNodes();
  $('history-athlete').value='5449';
  const helpers=source.slice(source.indexOf('  const svg ='),source.indexOf('  function target('));
  const history=source.slice(source.indexOf('  function retainedSamples('),source.indexOf('  function updateScenario('));
  vm.runInNewContext(`${helpers}\n${history}\nhistoryView();`,{$,current:fitted,escape:String,number:n=>n.toFixed(2)});
  assert.match($('athlete-history-chart').innerHTML,/normalized within observed history only/);
  assert.match($('athlete-history-table').innerHTML,/9.21%/);
  assert.match($('athlete-history-table').innerHTML,/9.14%/);
  assert.match($('athlete-history-table').innerHTML,/Retained GAM fill/);
  assert.doesNotMatch($('athlete-history-table').innerHTML,/NaN|undefined/);
  $('history-athlete').value='reference:340';
  vm.runInNewContext(`${helpers}\n${history}\nhistoryView();`,{$,current:fitted,escape:String,number:n=>n.toFixed(2)});
  assert.match($('athlete-history-chart').innerHTML,/withheld without name remapping/);
  assert.equal($('athlete-history-table').innerHTML,'');
});
