/* Pure score sensitivity: fixed input history, source-computed gated adjustments.
   This module does not simulate races or calculate win probabilities. */
(function (root, factory) {
  const math = factory();
  if (typeof module === "object" && module.exports) module.exports = math;
  else root.ModelScenarioMath = math;
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";
  function clamp(value, min, max) {
    return Math.max(min, Math.min(max, value));
  }
  function score(athlete, target) {
    if (athlete.supported !== true) return null;
    const cell = athlete.targets.find(
      (cell) =>
        cell.period === Number(target.period) &&
        cell.altitude_band === target.altitude_band,
    );
    if (!cell)
      throw new Error("Target adjustment is absent from this dated snapshot.");
    for (const value of [
      athlete.base,
      cell.period_delta,
      cell.altitude_delta,
    ]) {
      if (!Number.isFinite(value))
        throw new Error("An unknown component cannot be treated as zero.");
    }
    // Only a separately bound fitted receipt may supply this decomposition.
    // Missing component evidence stays unknown rather than becoming zero.
    let baseComponents = null;
    if (athlete.base_components !== undefined) {
      baseComponents = athlete.base_components;
      const values = ["history", "gam_fill", "gam_variance", "fallback"].map(
        (key) => baseComponents[key],
      );
      if (values.some((value) => !Number.isFinite(value)) ||
          Math.abs(values.reduce((sum, value) => sum + value, 0) - athlete.base) > 1e-8)
        throw new Error("Retained base contributions do not reconcile.");
    }
    const beforeClamp = athlete.base + cell.period_delta + cell.altitude_delta;
    const mean = clamp(beforeClamp, 0, 100);
    return {
      base: athlete.base,
      base_components: baseComponents,
      period: cell.period_delta,
      altitude: cell.altitude_delta,
      clamp: mean - beforeClamp,
      mean,
      raw_sd: athlete.raw_sd,
      simulation_sd: athlete.simulation_sd,
      period_test: cell.period_test,
      altitude_test: cell.altitude_test,
    };
  }
  function ranking(athletes, target) {
    const rows = athletes.map((athlete) => ({
      athlete,
      components: score(athlete, target),
    }));
    rows.sort((a, b) =>
      a.components === null
        ? b.components === null
          ? a.athlete.id.localeCompare(b.athlete.id)
          : 1
        : b.components === null
          ? -1
          : b.components.mean - a.components.mean ||
            a.athlete.id.localeCompare(b.athlete.id),
    );
    let previous = null,
      rank = 0;
    rows.forEach((row, index) => {
      if (row.components === null) {
        row.rank = null;
        return;
      }
      if (previous === null || Math.abs(row.components.mean - previous) > 1e-10)
        rank = index + 1;
      row.rank = rank;
      previous = row.components.mean;
    });
    return rows;
  }
  return { clamp, score, ranking };
});
