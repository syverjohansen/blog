/* Native article enhancements. Scenario outputs are score sensitivity only. */
(() => {
  "use strict";
  const $ = (id) => document.getElementById(id);
  const escape = (value) =>
    String(value ?? "").replace(
      /[&<>"']/g,
      (char) =>
        ({
          "&": "&amp;",
          "<": "&lt;",
          ">": "&gt;",
          '"': "&quot;",
          "'": "&#39;",
        })[char],
    );
  const number = (value) => (Number.isFinite(value) ? value.toFixed(2) : "—");
  const signed = (value) => `${value > 0 ? "+" : ""}${number(value)}`;
  const registry = JSON.parse($("model-registry-data").textContent);
  const math = window.ModelScenarioMath;
  const colors = ["#337ab7", "#a07828", "#777777", "#aaaaaa", "#333333"];
  let scenarios = [],
    current = null,
    baseline = [],
    rows = [],
    ready = false;
  const label = (variant) =>
    ({
      "sj-individual:normal": "Normal hill",
      "sj-individual:large": "Large hill",
      "sj-individual:flying": "Ski flying",
      "xc-individual:distance-f-ms": "Freestyle mass start",
      "xc-individual:distance-c-ms": "Classic mass start",
      "xc-individual:distance-f-ind": "Freestyle individual start",
      "xc-individual:distance-c-ind": "Classic individual start",
      "xc-individual:sprint-c": "Sprint · classic",
      "xc-individual:sprint-f": "Sprint · freestyle",
    })[variant.variant_id] || variant.label;
  const svg = (width, height, description, content) =>
    `<div class="chart-scroll" role="region" aria-label="${escape(description)} · scroll horizontally if needed" tabindex="0"><svg width="${width}" height="${height}" viewBox="0 0 ${width} ${height}" role="img" aria-label="${escape(description)}" xmlns="http://www.w3.org/2000/svg">${content}</svg></div>`;
  const text = (x, y, value, extra = "") =>
    `<text x="${x}" y="${y}" font-size="14" fill="#555" ${extra}>${escape(value)}</text>`;
  function target() {
    return {
      period: Number($("scenario-period").value),
      altitude_band:
        Number($("scenario-elevation").value) >= 1300 ? "high" : "low",
    };
  }
  function gates(test) {
    if (!test) return "Test evidence unavailable";
    return `${test.same_count} matching / ${test.other_count} other results; ${test.p_value === null ? "too few results to test" : `Welch p = ${test.p_value.toPrecision(3)}`}; ${test.applied ? "adjustment applied" : "no adjustment"}.`;
  }
  function drawDecay(lambda) {
    const width = 760,
      height = 210,
      left = 58,
      right = 20,
      top = 15,
      bottom = 40,
      maxDays = 730;
    const x = (d) => left + (d / maxDays) * (width - left - right),
      y = (w) => top + (1 - w) * (height - top - bottom);
    let content = "";
    for (const weight of [0, 0.25, 0.5, 0.75, 1])
      content +=
        `<line x1="${left}" x2="${width - right}" y1="${y(weight)}" y2="${y(weight)}" stroke="#eee"/>` +
        text(left - 8, y(weight) + 4, weight, 'text-anchor="end"');
    for (const days of [0, 180, 365, 730])
      content += text(x(days), height - 21, days, 'text-anchor="middle"');
    const points = Array.from({ length: 74 }, (_, i) => {
      let d = i * 10;
      return `${x(d)},${y(Math.exp(-lambda * d))}`;
    }).join(" ");
    content +=
      `<polyline points="${points}" fill="none" stroke="#337ab7" stroke-width="2"/>` +
      text(
        width / 2,
        height - 3,
        "Days before the assumed event",
        'text-anchor="middle"',
      ) +
      text(left, 14, "Relative weight");
    $("explorer-decay-chart").innerHTML =
      svg(
        width,
        height,
        `Exponential recency weights: weight equals exp(-${lambda} times days before event)`,
        content,
      ) +
      `<p class="chart-caption">Recency weight w = exp(−λd), before normalization. λ = ${escape(lambda)} per day; half-life ${Math.round(Math.log(2) / lambda)} days.</p>`;
  }
  function method(variant, scenario) {
    const route = registry.routes.find((r) => r.model_id === variant.model_id);
    let equation, definitions;
    if (route.model_id === "xc-individual") {
      $("equation-heading").textContent =
        "Recent form, with conditional adjustments";
      equation = "μ = min(100, max(0, H + Δperiod + Δaltitude))";
      definitions = [
        [
          scenario?.fitted ? "H · weighted base" : "H · weighted history",
          scenario?.fitted
            ? "Observed placing points and the retained fitted model’s actual fill samples, combined with their fixed weights. These fills stay unchanged under the controls."
            : "A recency-weighted mean of matching past placing points. Missing history slots require retained GAM fills.",
        ],
        [
          "Δperiod · season adjustment",
          "A weighted subgroup difference, applied only when the period comparison passes its test.",
        ],
        [
          "Δaltitude · altitude adjustment",
          "A weighted subgroup difference for low or high altitude, using the same test gate.",
        ],
      ];
    } else if (route.model_id.includes("classifier")) {
      $("equation-heading").textContent =
        "Member probabilities, combined by leg";
      equation = "pteam,k = normalizeₖ( Σₗ aₗ · pₗ,k )";
      definitions = [
        [
          "pₗ,k · member probability",
          "A leg-specific classifier estimates a finishing-threshold probability.",
        ],
        [
          "aₗ · leg importance",
          "Learned or fallback importance combines the member predictions.",
        ],
        [
          "normalizeₖ · probability adjustment",
          "Caps and threshold-specific normalization are applied to the team probabilities. This path does not draw joint race outcomes.",
        ],
      ];
    } else {
      $("equation-heading").textContent =
        "Scores first, finishing probabilities second";
      const upper = route.model_id.startsWith("biathlon") ? 90 : 100;
      equation = `Xᵢ = clamp₀…${upper}( μᵢ + σᵢεᵢ ),  εᵢ ∼ N(0,1)`;
      definitions = [
        [
          "μᵢ · athlete/team mean",
          route.model_id.endsWith("-team")
            ? "The fitted team generalized additive model (GAM) predicts the mean from member-point and team-rating features. The documented fallback mean is 10 placing points."
            : "Matching placing-point histories and GAM-generated fills supply the mean. A generalized additive model (GAM) fits smooth relationships between input features and points.",
        ],
        [
          "σᵢ · simulation spread",
          "The path’s standard deviation controls variation around the mean. It is distinct from a feature weight.",
        ],
        [
          "P(win) · fraction of draws",
          "The fraction of simulated races in which this entrant ranks first. The explorer does not rerun those simulations.",
        ],
      ];
    }
    $("explorer-equation").innerHTML =
      `${escape(equation)}<span class="equation-note">μ, H and score adjustments are in placing points. The outer min/max keeps the mean between 0 and 100; a higher mean is not a guaranteed finish.</span>`;
    if (route.model_id.includes("classifier"))
      $("explorer-equation").querySelector(".equation-note").textContent =
        "Team and member probabilities use the model’s threshold-specific scales and normalization.";
    else if (route.model_id !== "xc-individual")
      $("explorer-equation").querySelector(".equation-note").textContent =
        `Xᵢ is a simulated placing-point score, μᵢ its mean and σᵢ its spread. This path clips simulated scores between 0 and ${route.model_id.startsWith("biathlon") ? 90 : 100}.`;
    $("explorer-terms").innerHTML = definitions
      .map(
        ([term, definition]) =>
          `<dl><dt>${escape(term)}</dt><dd>${escape(definition)}</dd></dl>`,
      )
      .join("");
    const parameterRows = variant.parameters
      .filter((p) => p.value !== null)
      .map(
        (p) =>
          `<tr><th scope="row">${escape(p.label)}</th><td>${escape(p.value)}</td><td>${escape(p.unit.replaceAll("_", " "))}</td></tr>`,
      )
      .join("");
    $("explorer-method-details").innerHTML =
      `${variant.mechanics.map((m) => `<h4>${escape(m.label)}</h4><p>${escape(m.description)}</p>`).join("")}<h4>Training/history cohort</h4><p>${escape(variant.cohort.description)}</p><div class="mz-table" role="region" aria-label="Selected event parameters" tabindex="0"><table><caption>Parameter settings · ${escape(label(variant))}</caption><thead><tr><th scope="col">Parameter</th><th scope="col">Value</th><th scope="col">Unit</th></tr></thead><tbody>${parameterRows}</tbody></table></div><p>Fitted GAM smooths depend on feature basis functions, not one universal weight per variable. Run-specific fitted terms and coefficients require a retained fitted model.</p>`;
    const lambda =
      scenario?.parameters.decay_lambda ??
      variant.parameters.find((p) => p.key === "decay_lambda")?.value;
    if (route.model_id.includes("classifier")) {
      $("explorer-weight-maths").innerHTML =
        "<p>This classifier path combines member probabilities using learned or fallback leg importance, then applies threshold-specific normalization. These are not history-decay weights or additive score bumps.</p>";
    } else if (route.model_id.endsWith("-team")) {
      $("explorer-weight-maths").innerHTML =
        "<p><span class=\"explorer-equation\">μteam = GAM(member-point features, team-rating features)</span></p><p>A generalized additive model (GAM) fits smooth relationships between these inputs and team placing points. Recency weighting can contribute to the input history features; a weighted history average is not the predicted team mean. The simulation uses the fitted team GAM mean and residual standard deviation, with the documented fallback mean of 10 placing points. This path does not build its mean by filling missing individual history slots.</p>";
    } else {
      $("explorer-weight-maths").innerHTML =
        `<p><span class="explorer-equation">H = Σᵣ wᵣqᵣ / Σᵣ wᵣ, &nbsp; wᵣ = exp(−λdᵣ)</span></p><p>qᵣ is a past race’s placing points; dᵣ is its age in days at the assumed event. Normalize the weights so they sum to one. For complete histories, this is the full base score. Sparse histories need GAM-generated fills; they are not assumed to be zero. A generalized additive model (GAM) fits smooth relationships between input features and placing points.</p>`;
    }
    if (scenario?.fitted)
      $("explorer-weight-maths").innerHTML =
        '<p><span class="explorer-equation">H = Hhistory + Hfill + Hextra + Hfallback</span></p><p>Observed-history and retained model-sample contributions use the same total weight denominator. Each contribution is a sum of points × weight / total weight. A fill is an actual retained sample from the fitted generalized additive model, not a new draw made by this page. Any additional-sample or fallback contribution is recorded separately, including explicit zeros.</p>';
    if (scenario)
      $("explorer-weight-maths").innerHTML +=
        `<p>For these fixed inputs, the simulation spread is σsim = min(${scenario.parameters.sd_max}, max(${scenario.parameters.sd_min}, ${scenario.parameters.sd_scale_factor} × σraw)), where σraw is the weighted population SD with a 5-point floor. This spread stays fixed when only period/elevation changes.</p>`;
    if (lambda) drawDecay(lambda);
    else $("explorer-decay-chart").replaceChildren();
  }
  function waterfall(name, c) {
    const baseTerms = c.base_components
      ? [["History", c.base_components.history], ["GAM fill", c.base_components.gam_fill],
         ["GAM extra", c.base_components.gam_variance], ["Fallback", c.base_components.fallback]]
          .filter(([name, value]) => name === "History" || name === "GAM fill" || Math.abs(value) > 1e-8)
      : [["History", c.base]];
    const terms = [...baseTerms, ["Period", c.period], ["Altitude", c.altitude], ["Bounds", c.clamp]];
    const starts = [], ends = [], names = [];
    let cumulative = 0;
    for (const [name, value] of terms) {
      starts.push(cumulative); cumulative += value; ends.push(cumulative); names.push(name);
    }
    starts.push(0); ends.push(c.mean); names.push("Mean");
    const lo = Math.min(0, ...starts, ...ends),
      hi = Math.max(100, ...starts, ...ends);
    const width = Math.max(390, names.length * 65 + 65),
      height = 235,
      left = 45,
      top = 20,
      plotHeight = 150;
    const y = (value) => top + ((hi - value) / (hi - lo)) * plotHeight;
    let content = "";
    for (let i = 0; i <= 4; i++) {
      let v = lo + ((hi - lo) * i) / 4;
      content +=
        `<line x1="${left}" x2="${width - 10}" y1="${y(v)}" y2="${y(v)}" stroke="#eee"/>` +
        text(left - 7, y(v) + 4, Math.round(v), 'text-anchor="end"');
    }
    ends.forEach((end, i) => {
      const x = 53 + i * 65,
        a = y(starts[i]),
        b = y(end);
      content +=
        `<rect x="${x}" y="${Math.min(a, b)}" width="45" height="${Math.max(1, Math.abs(a - b))}" fill="${colors[i % colors.length]}"/>` +
        text(x + 22, 193, names[i], 'text-anchor="middle"');
    });
    content +=
      text(left, 14, "Placing points") +
      text(
        width / 2,
        222,
        "Additions change the cumulative mean",
        'text-anchor="middle"',
      );
    return svg(
      width,
      height,
      `${name}: ${c.base_components ? `observed history ${number(c.base_components.history)}, retained GAM fill ${number(c.base_components.gam_fill)}, base ${number(c.base)}` : `weighted history ${number(c.base)}`}, period ${signed(c.period)}, altitude ${signed(c.altitude)}, bounds ${signed(c.clamp)}, mean ${number(c.mean)} placing points`,
      content,
    );
  }
  function comparison() {
    $("athlete-decompositions").innerHTML = [
      $("compare-a").value,
      $("compare-b").value,
    ]
      .map((id) => {
        const row = rows.find((r) => r.athlete.id === id),
          before = baseline.find((r) => r.athlete.id === id);
        if (!row?.components) return "";
        const c = row.components;
        const baseRows = c.base_components
          ? [["Observed-history contribution", "history"], ["Retained GAM fill contribution", "gam_fill"],
             ["Additional GAM samples", "gam_variance"], ["Recorded fallback / remainder", "fallback"]]
              .map(([label, key]) => `<tr><th scope="row">${label}</th><td>${number(before.components.base_components[key])}</td><td>${number(c.base_components[key])}</td></tr>`).join("") +
            `<tr><th scope="row">Base total H</th><td>${number(before.components.base)}</td><td>${number(c.base)}</td></tr>`
          : `<tr><th scope="row">Weighted history H</th><td>${number(before.components.base)}</td><td>${number(c.base)}</td></tr>`;
        return `<section class="athlete-decomposition"><h4>${escape(row.athlete.name)}</h4><div class="score-numbers"><span>Baseline<strong>${number(before.components.mean)}</strong></span><span>Scenario<strong>${number(c.mean)}</strong></span><span>Change<strong>${signed(c.mean - before.components.mean)}</strong></span></div>${waterfall(row.athlete.name, c)}<table class="component-table"><caption>Components in placing points${current.fitted ? " · rounded to two decimals" : ""}</caption><thead><tr><th scope="col">Component</th><th scope="col">Baseline</th><th scope="col">Scenario</th></tr></thead><tbody>${baseRows}<tr><th scope="row">Period addition</th><td>${signed(before.components.period)}</td><td>${signed(c.period)}</td></tr><tr><th scope="row">Altitude addition</th><td>${signed(before.components.altitude)}</td><td>${signed(c.altitude)}</td></tr><tr><th scope="row">Mean bounds adjustment</th><td>${signed(before.components.clamp)}</td><td>${signed(c.clamp)}</td></tr><tr><th scope="row">Mean</th><td>${number(before.components.mean)}</td><td>${number(c.mean)}</td></tr></tbody></table><details><summary>Why did the adjustments apply?</summary><p><strong>Baseline period:</strong> ${escape(gates(before.components.period_test))}</p><p><strong>Scenario period:</strong> ${escape(gates(c.period_test))}</p><p><strong>Altitude:</strong> ${escape(gates(c.altitude_test))}</p><p>Fixed-history raw SD: ${number(c.raw_sd)} points. Simulation SD: ${number(c.simulation_sd)} points. These controls change the mean, not this fixed-history spread.</p></details></section>`;
      })
      .join("");
  }
  function rankingTable() {
    const query = $("athlete-search").value.trim().toLocaleLowerCase();
    const supported = rows.filter((r) => r.components !== null);
    $("ranking-cohort").textContent =
      `Ranks among ${supported.length} ${current.fitted ? "scored, resolved" : "complete-history"} athletes only. ${current.athletes.length - supported.length} other reference-field athletes remain in the input view below; they have no score or rank here. These are mean-score ranks, not forecast finishing positions.`;
    $("scenario-ranking-body").innerHTML = supported
      .filter((r) => r.athlete.name.toLocaleLowerCase().includes(query))
      .map((row) => {
        const old = baseline.find((r) => r.athlete.id === row.athlete.id);
        return `<tr><th scope="row">${escape(row.athlete.name)}<br><small>${escape(row.athlete.nation)}</small></th><td>${number(old.components.mean)}</td><td>${number(row.components.mean)}</td><td>${signed(row.components.mean - old.components.mean)}</td><td>${old.rank}</td><td>${row.rank}${old.rank !== row.rank ? ` (${old.rank > row.rank ? "↑" : "↓"}${Math.abs(old.rank - row.rank)})` : ""}</td></tr>`;
      })
      .join("");
  }
  function referenceTable() {
    const query = $("reference-search").value.trim().toLocaleLowerCase();
    $("reference-field-body").innerHTML = current.athletes
      .filter((a) => a.name.toLocaleLowerCase().includes(query))
      .map(
        (a) =>
          `<tr><th scope="row">${escape(a.name)}</th><td>${escape(a.rating_source?.date || a.history[0]?.date || "Unknown")}</td><td>${a.coverage.history_used ?? "Not recorded"} / ${a.coverage.history_required}</td><td>${number(a.ratings?.Elo)}</td><td>${a.supported ? (current.fitted ? `${a.coverage.history_used} observed histories; ${a.coverage.fill_count} retained fills` : "Complete history") : escape(a.unsupported_reason)}</td></tr>`,
      )
      .join("");
  }
  function retainedSamples(athlete) {
    if (!current.fitted || !athlete.supported) return "";
    const samples = athlete.fixed_samples;
    if (!samples?.length) return "<p>No weighted samples are recorded. Any retained fallback is shown separately in the base decomposition.</p>";
    const kindLabel = {history: "Observed history", gam_fill: "Retained GAM fill", gam_variance: "Additional GAM sample"};
    return `<details><summary>Retained points and weights used in the base</summary><p>These are the actual fixed samples retained from the fitted calculation. Model-generated fills are distinct from observed results. Their weights share one total denominator; controls do not generate new fills.</p><div class="mz-table" role="region" aria-label="${escape(athlete.name)} retained weighted samples" tabindex="0"><table class="retained-sample-table"><caption>Fixed sample contributions · placing points</caption><thead><tr><th scope="col">Sample</th><th scope="col">Kind</th><th scope="col">Points</th><th scope="col">Raw weight</th><th scope="col">Share of total weight</th><th scope="col">Base contribution</th></tr></thead><tbody>${samples.map((sample, index) => `<tr><th scope="row">${index + 1}</th><td>${escape(kindLabel[sample.kind])}</td><td>${number(sample.points)}</td><td>${Number.isFinite(sample.weight) ? sample.weight.toPrecision(4) : "—"}</td><td>${number(sample.normalized_weight * 100)}%</td><td>${number(sample.contribution)}</td></tr>`).join("")}</tbody></table></div></details>`;
  }
  function historyView() {
    const athlete = current.athletes.find(
      (a) => a.id === $("history-athlete").value,
    );
    if (!athlete) return;
    const hist = athlete.history;
    if (!hist.length) {
      $("athlete-history-chart").innerHTML =
        `<h4>${escape(athlete.name)}</h4><p>${athlete.supported ? "No observed matching histories are recorded. See the retained samples and base decomposition; no historical results are inferred." : `${escape(athlete.unsupported_reason)}. No identified matching history is shown for this reference row.`}</p>`;
      $("athlete-history-table").innerHTML = retainedSamples(athlete);
      return;
    }
    const width = 760,
      height = 230,
      left = 52,
      top = 20,
      plotHeight = 150;
    const observedWeight = (h) => current.fitted ? h.observed_normalized_weight : h.normalized_weight;
    const max = Math.max(...hist.map(observedWeight), 0.01),
      barWidth = (width - left - 15) / Math.max(1, hist.length);
    let content = "";
    for (let tick = 0; tick <= 4; tick++) {
      let v = (max * tick) / 4,
        y = top + plotHeight - (v / max) * plotHeight;
      content +=
        `<line x1="${left}" x2="745" y1="${y}" y2="${y}" stroke="#eee"/>` +
        text(left - 5, y + 4, `${(v * 100).toFixed(0)}%`, 'text-anchor="end"');
    }
    hist.forEach((h, i) => {
      let x = left + i * barWidth,
        y = top + plotHeight - (observedWeight(h) / max) * plotHeight;
      content += `<rect x="${x + 2}" y="${y}" width="${Math.max(1, barWidth - 4)}" height="${top + plotHeight - y}" fill="#337ab7"><title>${escape(h.date)}: ${(observedWeight(h) * 100).toFixed(2)}% of observed-history weight, ${h.points} points</title></rect>`;
      if (i === 0 || i === hist.length - 1 || i === Math.floor(hist.length / 2))
        content += text(
          i === 0 ? left : i === hist.length - 1 ? width - 15 : x + barWidth / 2,
          191, h.date,
          `text-anchor="${i === 0 ? "start" : i === hist.length - 1 ? "end" : "middle"}"`,
        );
    });
    content +=
      text(left, 14, "Observed-history weight") +
      text(
        400,
        220,
        "Matching past races · newest to oldest",
        'text-anchor="middle"',
      );
    $("athlete-history-chart").innerHTML =
      `<h4>${escape(athlete.name)}</h4>${current.fitted && athlete.supported ? "<p>Weights below are normalized within observed history only. The retained sample table shows the shares of total base weight, including model fills.</p>" : athlete.supported ? "" : `<p>${escape(athlete.unsupported_reason)}. These weights describe the observed history only, not the missing fills or a full model score.</p>`}${svg(width, height, `${athlete.name}: recency weights of ${hist.length} observed matching histories, newest to oldest`, content)}`;
    $("athlete-history-table").innerHTML =
      `<div class="mz-table" role="region" aria-label="${escape(athlete.name)} observed history" tabindex="0"><table><caption>Observed matching history · ${escape(athlete.name)}</caption><thead><tr><th scope="col">Date / venue</th><th scope="col">Placing points</th><th scope="col">Days old at event</th><th scope="col">Observed-history weight</th><th scope="col">Period</th><th scope="col">Elevation (m)</th></tr></thead><tbody>${hist.map((h) => `<tr><th scope="row">${escape(h.date)}<br>${escape(h.city)}</th><td>${escape(h.points)}</td><td>${h.days_ago ?? Math.round((Date.parse(current.event_date) - Date.parse(h.date)) / 86400000)}</td><td>${number(observedWeight(h) * 100)}%</td><td>${h.period}</td><td>${h.elevation_m ?? "Not recorded"}</td></tr>`).join("")}</tbody></table></div>${retainedSamples(athlete)}`;
  }
  function updateScenario() {
    if (!current) return;
    const t = target(),
      unchanged =
        t.period === current.target.period &&
        t.altitude_band === current.target.altitude_band;
    rows = math.ranking(current.athletes, t);
    $("scenario-elevation-value").textContent =
      `${$("scenario-elevation").value} m`;
    $("scenario-altitude-band").textContent =
      t.altitude_band === "high"
        ? "High altitude: 1,300 m or above"
        : "Low altitude: below 1,300 m";
    $("scenario-status").textContent =
      `${unchanged ? "Baseline conditions" : "Scenario conditions"} · period ${t.period}, ${t.altitude_band} altitude. Scores in placing points.`;
    $("scenario-altitude-effect").textContent = current.athletes
      .filter((a) => a.supported)
      .every((a) => a.targets.every((t) => t.altitude_delta === 0))
      ? "In these fixed histories, none of the supported altitude comparisons passes the test. Changing elevation alone leaves the mean scores unchanged."
      : "";
    rankingTable();
    comparison();
  }
  function loadScenario(scenario) {
    current = scenario;
    $("scenario-workspace").hidden = !scenario;
    if (!scenario) return;
    baseline = math.ranking(scenario.athletes, scenario.target);
    const supported = baseline.filter((r) => r.components !== null);
    $("explorer-context").innerHTML =
      `<strong>${scenario.fitted ? "Retained fitted score explorer" : "Partial score explorer"}: ${supported.length} of ${scenario.athletes.length} athletes.</strong> ${scenario.fitted ? "The unresolved reference row is visible below without a score. The original producer job failed finalization; this is a separately derived post-hoc export. Fixed retained fills, not a new forecast." : "The remaining athletes need unavailable fitted-model fills or resolved inputs."} <br>${scenario.fitted ? escape(scenario.as_of_label) : `Information as of ${escape(scenario.as_of)}`}; results through ${escape(scenario.source_max_event_date)}. Assumed event: ${escape(scenario.event_label)}, ${escape(scenario.event_date)}. <strong>Frozen Ruka reference field, not official Davos entries.</strong>`;
    $("scenario-period").value = scenario.target.period;
    $("scenario-elevation").value = scenario.target.elevation_m;
    const options = supported
      .map(
        (r) =>
          `<option value="${escape(r.athlete.id)}">${escape(r.athlete.name)}</option>`,
      )
      .join("");
    $("compare-a").innerHTML = options;
    $("compare-b").innerHTML = options;
    $("compare-a").value = supported[0]?.athlete.id || "";
    $("compare-b").value =
      supported.find((r) => r.athlete.name === "Hugo Lapalus")?.athlete.id ||
      supported[1]?.athlete.id ||
      supported[0]?.athlete.id ||
      "";
    $("history-athlete").innerHTML = scenario.athletes
      .map(
        (a) =>
          `<option value="${escape(a.id)}">${escape(a.name)} · ${a.coverage.history_used ?? "Not recorded"}/${a.coverage.history_required} histories</option>`,
      )
      .join("");
    $("history-athlete").value = $("compare-a").value;
    $("scenario-input-notes").innerHTML =
      `<ul>${scenario.assumptions.map((a) => `<li>${escape(a)}</li>`).join("")}</ul><p>The season period is assigned from the full supplied season’s race count, not a calendar month. The two-sided unweighted Welch test needs at least three histories in each group and six overall; a p-value below 0.05 gates the weighted mean addition.</p><p>Source-generated target adjustments are retained for all five periods and both altitude bands. Fixed histories, any retained fill samples, recency weights and SD remain the same under these controls. These are mean-score changes, not new win probabilities.</p>`;
    $("scenario-provenance").innerHTML =
      `<details><summary>Dated input source bindings</summary><pre>${escape(JSON.stringify(scenario.source_binding ?? scenario.provenance, null, 2))}</pre></details>`;
    referenceTable();
    historyView();
    updateScenario();
  }
  function choose() {
    const sport = $("explorer-sport").value;
    for (const option of $("explorer-event").options) {
      option.hidden = option.dataset.sport !== sport;
      option.disabled = option.hidden;
    }
    if (
      !$("explorer-event").selectedOptions.length ||
      $("explorer-event").selectedOptions[0]?.hidden
    )
      $("explorer-event").value = [...$("explorer-event").options].find(
        (o) => !o.hidden,
      ).value;
    const variant = registry.variants.find(
      (v) => v.variant_id === $("explorer-event").value,
    );
    const matches = scenarios.filter(
      (s) => s.sport_id === sport && s.variant_id === variant.variant_id,
    );
    $("explorer-snapshot").innerHTML = matches.length
      ? matches
          .map(
            (s) =>
              `<option value="${escape(s.id)}">${escape(s.as_of)} · ${s.fitted ? "retained fitted inputs (post-hoc)" : "complete-history prototype"}</option>`,
          )
          .join("")
      : '<option value="">Method only · no dated scenario available</option>';
    const selected =
      matches.find((s) => s.id === current?.id) ||
      matches.find((s) => s.id === params.get("snapshot")) ||
      matches[0];
    if (selected) $("explorer-snapshot").value = selected.id;
    method(variant, selected);
    loadScenario(selected || null);
    if (!selected)
      $("explorer-context").textContent = ready
        ? "Explore this event’s method below. The interactive athlete prototype currently covers the dated cross-country freestyle mass-start snapshot."
        : "Loading the dated athlete inputs…";
    const url = new URL(location.href);
    url.searchParams.set("sport", sport);
    url.searchParams.set("event", variant.variant_id);
    if (selected) url.searchParams.set("snapshot", selected.id);
    else url.searchParams.delete("snapshot");
    history.replaceState(null, "", url);
  }
  $("explorer-sport").addEventListener("change", choose);
  $("explorer-event").addEventListener("change", choose);
  $("explorer-snapshot").addEventListener("change", () => {
    const s = scenarios.find((s) => s.id === $("explorer-snapshot").value);
    loadScenario(s);
    params.set("snapshot", s.id);
    const url = new URL(location.href);
    url.searchParams.set("snapshot", s.id);
    history.replaceState(null, "", url);
    method(
      registry.variants.find((v) => v.variant_id === s.variant_id),
      s,
    );
  });
  $("scenario-period").addEventListener("change", updateScenario);
  $("scenario-elevation").addEventListener("input", updateScenario);
  $("scenario-reset").addEventListener("click", () => {
    if (current) {
      $("scenario-period").value = current.target.period;
      $("scenario-elevation").value = current.target.elevation_m;
      updateScenario();
    }
  });
  $("compare-a").addEventListener("change", () => {
    comparison();
    $("history-athlete").value = $("compare-a").value;
    historyView();
  });
  $("compare-b").addEventListener("change", comparison);
  $("athlete-search").addEventListener("input", rankingTable);
  $("reference-search").addEventListener("input", referenceTable);
  $("history-athlete").addEventListener("change", historyView);
  const params = new URL(location.href).searchParams;
  if (
    [...$("explorer-sport").options].some(
      (o) => o.value === params.get("sport"),
    )
  )
    $("explorer-sport").value = params.get("sport");
  $("explorer-event").value =
    params.get("event") || "xc-individual:distance-f-ms";
  choose();
  const dataSources = [
    {url: $("model-zone-main").dataset.fittedUrl, label: "Retained fitted inputs"},
    {url: $("model-zone-main").dataset.scenarioUrl, label: "Earlier complete-history inputs"},
  ].filter((source) => source.url);
  Promise.allSettled(dataSources.map(async (source) => {
    const response = await fetch(source.url);
    if (!response.ok) throw new Error(`${source.label} could not load.`);
    const data = await response.json();
    if (!Array.isArray(data.scenarios) || !data.scenarios.length)
      throw new Error(`${source.label} are malformed.`);
    return data.scenarios;
  })).then((results) => {
    scenarios = results.flatMap((result) => result.status === "fulfilled" ? result.value : []);
    if (new Set(scenarios.map((scenario) => scenario.id)).size !== scenarios.length)
      throw new Error("Snapshot identities collide.");
    ready = true;
    choose();
    const failures = results.flatMap((result, index) => result.status === "rejected" ? [dataSources[index].label] : []);
    const warning = $("scenario-load-warning");
    warning.hidden = failures.length === 0;
    warning.textContent = failures.length ? `${failures.join(" and ")} could not load. Only successfully loaded dated snapshots are available; reload to try again.` : "";
  }).catch(() => {
    scenarios = [];
    ready = true;
    choose();
    $("scenario-load-warning").hidden = false;
    $("scenario-load-warning").textContent =
      "Dated athlete inputs could not load safely. The event methods remain available; reload to try again.";
  });
  const cohort = $("evaluation-cohort");
  if (cohort) {
    const update = () => {
      document.querySelectorAll("[data-evaluation-cohort]").forEach((panel) => {
        panel.hidden = panel.id !== cohort.value;
        if (!panel.hidden) panel.open = true;
      });
    };
    $("evaluation-filter").hidden = false;
    cohort.addEventListener("change", update);
    update();
  }
})();
