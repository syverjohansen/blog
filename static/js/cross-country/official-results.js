/* Separate official qualification results; never synthesize ratings or local IDs. */
(function (root) {
    'use strict';
    function profileHref(sex, result) {
        const query = new URLSearchParams({ gender: sex });
        query.set(result.local_id ? 'id' : 'fis_id', result.local_id || result.fis_competitor_id);
        return `/cross-country/skiers/skier/?${query}`;
    }
    function findProfile(data, sex, id, fisId) {
        if (!['M', 'L'].includes(sex)) return null;
        if (id && /^-?[1-9]\d*$/.test(id)) return data.profiles[`${sex}:${id}`] || null;
        if (fisId && /^\d+$/.test(fisId)) {
            return Object.values(data.profiles).find(p => p.sex === sex && p.fis_competitor_id === fisId) || null;
        }
        return null;
    }
    const api = { profileHref, findProfile };
    if (typeof module !== 'undefined') module.exports = api;
    if (!root.document) return;
    root.xcOfficial = api;
    const params = new URLSearchParams(root.location.search);
    api.data = fetch('/python/cross-country/excel365/official_results.json')
        .then(r => { if (!r.ok) throw new Error('Official results unavailable'); return r.json(); });
    api.profile = api.data.then(data => findProfile(data, params.get('gender')?.toUpperCase(), params.get('id'), params.get('fis_id'))).catch(() => null);
    function element(tag, text, parent) {
        const el = document.createElement(tag);
        if (text !== undefined) el.textContent = text;
        if (parent) parent.appendChild(el);
        return el;
    }
    function link(parent, text, href) {
        const a = element('a', text, parent); a.href = href; return a;
    }
    function raceTitle(race) {
        return `${race.date} · ${race.city} · ${race.sex === 'L' ? 'Women' : 'Men'} · ${race.distance_km} km ${race.technique} · Qualification (${race.category})`;
    }
    function raceHref(race) {
        return `/cross-country/races/season/?year=${race.season}#qualification-${race.fis_race_id}`;
    }
    function renderRace(parent, race) {
        const details = element('details', undefined, parent);
        details.id = `qualification-${race.fis_race_id}`;
        element('summary', raceTitle(race), details);
        link(details, 'Official FIS results', race.source_url);
        const table = element('table', undefined, details); table.className = 'table table-striped';
        const head = element('tr', undefined, element('thead', undefined, table));
        ['Place', 'Athlete', 'Nation'].forEach(h => element('th', h, head));
        const body = element('tbody', undefined, table);
        race.results.forEach(result => {
            const row = element('tr', undefined, body);
            element('td', result.place, row);
            link(element('td', undefined, row), result.name, profileHref(race.sex, result));
            element('td', result.nation, row);
        });
        if (root.location.hash === `#${details.id}`) {
            details.open = true; details.scrollIntoView();
        }
    }
    api.showUnratedProfile = async function () {
        const profile = await api.profile;
        if (!profile || profile.has_rated_individual_history) return false;
        document.getElementById('loading-indicator').textContent = 'No rated individual history is linked to this profile. Qualification results and team appearances are listed separately.';
        document.getElementById('toggle-buttons').hidden = true;
        const radar = document.getElementById('radarChart')?.closest('.card');
        if (radar) radar.hidden = true;
        return true;
    };
    document.addEventListener('DOMContentLoaded', async () => {
        const archive = document.getElementById('xc-qualifications');
        const profileBox = document.getElementById('xc-profile-official-results');
        if (!archive && !profileBox) return;
        try {
            const data = await api.data;
            if (archive) {
                const races = data.races.filter(r => String(r.season) === params.get('year'));
                if (races.length) {
                    element('h2', 'World Championship qualification results', archive);
                    races.forEach(r => renderRace(archive, r));
                }
            }
            const profile = await api.profile;
            if (profileBox && profile) {
                element('h2', profile.skier, profileBox);
                if (profile.qualifications.length) {
                    element('h3', 'Qualification results', profileBox);
                    const list = element('ul', undefined, profileBox);
                    profile.qualifications.forEach(result => {
                        const race = data.races.find(r => r.fis_race_id === result.fis_race_id && r.sex === profile.sex);
                        link(element('li', undefined, list), `${raceTitle(race)} · Place ${result.place}`, raceHref(race));
                    });
                }
                if (profile.team_appearances.length) {
                    element('h3', 'Team appearances', profileBox);
                    const list = element('ul', undefined, profileBox);
                    profile.team_appearances.forEach(row => {
                        link(element('li', undefined, list), `${row.Date} · ${row.Distance} · ${row.Nation} · Team place ${row.Place}`,
                            `/cross-country/races/season/?year=${row.Season}`);
                    });
                }
            }
        } catch (error) {
            if (archive) element('p', 'Qualification results are temporarily unavailable.', archive);
        }
    });
})(typeof window === 'undefined' ? globalThis : window);
