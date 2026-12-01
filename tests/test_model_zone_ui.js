/* Exercise the production renderer, independent of the scenario arithmetic. */
const { test } = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const source = fs.readFileSync('static/models/zone.js', 'utf8');
const registry = JSON.parse(fs.readFileSync('static/models/registry.json', 'utf8'));
function render(modelId) {
  const nodes = new Map();
  const $ = id => {
    if (!nodes.has(id)) nodes.set(id, { innerHTML: '', textContent: '', replaceChildren() {}, querySelector() { return {}; } });
    return nodes.get(id);
  };
  const method = source.slice(source.indexOf('  function method('), source.indexOf('  function waterfall('));
  const variant = registry.variants.find(v => v.model_id === modelId);
  vm.runInNewContext(`${method}\nmethod(variant, null);`, { $, registry, variant, escape: String, label: v => v.label, drawDecay() {} });
  return { weights: $('explorer-weight-maths').innerHTML, terms: $('explorer-terms').innerHTML };
}
test('each team GAM route teaches fitted means and residual SD, never complete-history base/fill mechanics', () => {
  for (const id of ['sj-team', 'nc-team', 'biathlon-team']) {
    const { weights, terms } = render(id);
    assert.match(weights, /μteam = GAM/);
    assert.match(weights, /residual standard deviation/);
    assert.match(weights, /fallback mean of 10 placing points/);
    assert.doesNotMatch(weights, /For complete histories|Sparse histories need/);
    assert.match(terms, /fitted team generalized additive model/);
    assert.doesNotMatch(terms, /mean from weighted history and fills/);
  }
});
test('individual history paths retain normalized history and unknown fills; classifiers retain leg probabilities', () => {
  for (const id of ['xc-individual', 'sj-individual', 'nc-individual', 'biathlon-individual', 'alpine-individual']) {
    assert.match(render(id).weights, /For complete histories/);
    assert.match(render(id).weights, /not assumed to be zero/);
  }
  for (const id of ['xc-relay-classifier', 'xc-team-sprint-classifier', 'xc-mixed-relay-classifier']) {
    assert.match(render(id).weights, /member probabilities/);
    assert.doesNotMatch(render(id).weights, /full base score|GAM-generated fills/);
  }
});
test('actual chart renderer preserves physical dimensions and 14px labels inside a focusable scroll region', () => {
  const helpers = source.slice(source.indexOf('  const svg ='), source.indexOf('  function target('));
  for (const width of [390, 760]) {
    const html = vm.runInNewContext(`${helpers}\nsvg(${width}, 230, 'Chart', text(52, 191, '2026-11-29'));`, { escape: String });
    assert.match(html, /class="chart-scroll" role="region"/);
    assert.match(html, /tabindex="0"/);
    assert.match(html, new RegExp(`width="${width}" height="230"`));
    assert.match(html, /font-size="14"/);
  }
  // Browser verification measures the resulting rendered size at 320 and 390px.
  const css = fs.readFileSync('static/models/zone.css', 'utf8');
  assert.match(css, /\.mz \.chart-scroll svg \{ max-width:none;/);
});
