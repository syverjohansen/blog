const assert = require('node:assert/strict');
const {findProfile, profileHref} = require('../static/js/cross-country/official-results.js');
const data = require('../static/python/cross-country/excel365/official_results.json');
assert.equal(findProfile(data, 'M', '20921', null).has_rated_individual_history, false);
assert.equal(findProfile(data, 'M', '20921', null).qualifications.length, 0);
assert.equal(findProfile(data, 'L', '20921', null), null);
assert.equal(findProfile(data, 'M', '20921x', null), null);
assert.equal(findProfile(data, 'M', null, '280142').fis_competitor_id, '280142');
assert.match(profileHref('M', {local_id: '20921', fis_competitor_id: '281546'}), /id=20921/);
assert.match(profileHref('M', {local_id: null, fis_competitor_id: '280142'}), /fis_id=280142/);
console.log('official result routing checks passed');
const fs = require('node:fs');
const vm = require('node:vm');
(async () => {
    const radarCard = {hidden: false};
    const nodes = {
        'loading-indicator': {textContent: ''},
        'toggle-buttons': {hidden: false},
        radarChart: {closest: () => radarCard}
    };
    const document = {getElementById: id => nodes[id], addEventListener: () => {}};
    const window = {document, location: {search: '?gender=M&id=20921'}};
    vm.runInNewContext(fs.readFileSync(require.resolve('../static/js/cross-country/official-results.js'), 'utf8'),
        {window, document, URLSearchParams, fetch: async () => ({ok: true, json: async () => data})});
    assert.equal(await window.xcOfficial.showUnratedProfile(), true);
    assert.match(nodes['loading-indicator'].textContent, /No rated individual history/);
    assert.equal(nodes['toggle-buttons'].hidden, true);
    assert.equal(radarCard.hidden, true);
    assert.equal(nodes['loading-indicator'].textContent.includes('1300'), false);
    console.log('team-only profile empty-state rendering passed');
})().catch(error => { console.error(error); process.exitCode = 1; });
