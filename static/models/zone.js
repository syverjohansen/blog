/* Filters enhance a complete server-rendered page; details work without JavaScript. */
(() => {
  const sport = document.getElementById('model-sport');
  const event = document.getElementById('model-event');
  if (!sport || !event) return;
  const cards = [...document.querySelectorAll('[data-model-variant]')];
  const sections = [...document.querySelectorAll('[data-model-sport]')];
  const update = () => {
    for (const option of event.options) {
      option.hidden = !!option.dataset.sport && sport.value !== 'all' && option.dataset.sport !== sport.value;
      option.disabled = option.hidden;
    }
    const selected = event.selectedOptions[0];
    if (selected?.hidden) event.value = 'all';
    for (const card of cards) {
      card.hidden = !(sport.value === 'all' || card.dataset.sport === sport.value) || !(event.value === 'all' || card.dataset.modelVariant === event.value);
    }
    for (const section of sections) section.hidden = !cards.some(card => section.contains(card) && !card.hidden);
    const count = cards.filter(card => !card.hidden).length;
    document.getElementById('model-filter-status').textContent = `${count} event ${count === 1 ? 'model' : 'models'} shown`;
    const url = new URL(location.href);
    if (sport.value === 'all') url.searchParams.delete('sport'); else url.searchParams.set('sport', sport.value);
    if (event.value === 'all') url.searchParams.delete('event'); else url.searchParams.set('event', event.value);
    history.replaceState(null, '', url);
  };
  const params = new URL(location.href).searchParams;
  if ([...sport.options].some(o => o.value === params.get('sport'))) sport.value = params.get('sport');
  if ([...event.options].some(o => o.value === params.get('event'))) event.value = params.get('event');
  sport.addEventListener('change', update);
  event.addEventListener('change', update);
  document.getElementById('model-filter-reset').addEventListener('click', () => { sport.value = 'all'; event.value = 'all'; update(); sport.focus(); });
  document.querySelector('.mz-filters').hidden = false;
  update();
  const cohort = document.getElementById('evaluation-cohort');
  const updateCohort = () => {
    for (const panel of document.querySelectorAll('[data-evaluation-cohort]')) {
      panel.hidden = panel.id !== cohort.value;
      if (!panel.hidden) panel.open = true;
    }
  };
  document.getElementById('evaluation-filter').hidden = false;
  cohort.addEventListener('change', updateCohort);
  updateCohort();
})();
