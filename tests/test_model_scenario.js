/* Run with node --test tests/test_model_scenario.js; no model jobs. */
const { test } = require("node:test");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const model = require("../static/models/scenario-math.js");
const payload = JSON.parse(
  fs.readFileSync(
    path.join(__dirname, "../static/models/explorer.json"),
    "utf8",
  ),
);
const parity = JSON.parse(
  fs.readFileSync(
    path.join(
      __dirname,
      "../research/model-zone-ux-20261130/scenario-parity-cases.json",
    ),
    "utf8",
  ),
);
const scenario = payload.scenarios.find((s) => s.id === parity.scenario_id);
const near = (a, b) => assert.ok(Math.abs(a - b) < 1e-8, `${a} != ${b}`);
test("all 80 source-called cells match browser score arithmetic and ranks", () => {
  let checked = 0;
  for (let period = 1; period <= 5; period++)
    for (const altitude_band of ["low", "high"]) {
      const rows = model.ranking(scenario.athletes, { period, altitude_band });
      for (const row of rows) {
        if (!row.athlete.supported) {
          assert.equal(row.components, null);
          assert.equal(row.rank, null);
          continue;
        }
        const expected = row.athlete.targets.find(
          (t) => t.period === period && t.altitude_band === altitude_band,
        );
        near(row.components.mean, expected.mean);
        near(row.components.period, expected.period_delta);
        near(row.components.altitude, expected.altitude_delta);
        near(row.components.simulation_sd, expected.simulation_sd);
        assert.equal(row.rank, expected.mean_rank_supported_subset);
        checked++;
      }
    }
  assert.equal(checked, 80);
  assert.equal(scenario.athletes.length, 84);
});
test("independent production baseline/changed cases match all eight athletes", () => {
  assert.equal(parity.source_called, true);
  for (const key of ["baseline", "changed"]) {
    for (const fixture of parity.cases) {
      const expected = fixture[key],
        athlete = scenario.athletes.find((a) => a.id === fixture.athlete_id);
      const result = model.score(athlete, {
        period: expected.period,
        altitude_band: expected.elevation_m >= 1300 ? "high" : "low",
      });
      near(result.mean, expected.mean);
      near(result.raw_sd, expected.raw_sd);
      near(result.simulation_sd, expected.simulation_sd);
    }
  }
});
test("reset is exact and leaves the frozen snapshot untouched", () => {
  const original = JSON.stringify(scenario);
  const baseline = model.ranking(scenario.athletes, scenario.target);
  model.ranking(scenario.athletes, { period: 5, altitude_band: "low" });
  assert.deepEqual(model.ranking(scenario.athletes, scenario.target), baseline);
  assert.equal(JSON.stringify(scenario), original);
});
test("period sensitivity changes the supported cohort order", () => {
  const before = model.ranking(scenario.athletes, scenario.target),
    after = model.ranking(scenario.athletes, {
      period: 5,
      altitude_band: "low",
    });
  assert.ok(
    before.some(
      (r) => r.rank !== after.find((n) => n.athlete.id === r.athlete.id).rank,
    ),
  );
});
test("unsupported and unresolved athletes never get totals or ranks", () => {
  const rows = model.ranking(scenario.athletes, scenario.target);
  assert.equal(rows.filter((r) => r.components === null).length, 76);
  const unresolved = rows.find((r) => r.athlete.id === "reference:340");
  assert.equal(unresolved.components, null);
  assert.equal(unresolved.rank, null);
});
test("verified no altitude effect is preserved rather than manufactured", () => {
  for (const athlete of scenario.athletes.filter((a) => a.supported))
    for (let period = 1; period <= 5; period++)
      near(
        model.score(athlete, { period, altitude_band: "low" }).mean,
        model.score(athlete, { period, altitude_band: "high" }).mean,
      );
});
test("missing target or null contribution fails instead of becoming zero", () => {
  const athlete = structuredClone(scenario.athletes.find((a) => a.supported));
  assert.throws(() =>
    model.score(athlete, { period: 6, altitude_band: "low" }),
  );
  athlete.targets[0].period_delta = null;
  assert.throws(() =>
    model.score(athlete, { period: 1, altitude_band: "low" }),
  );
});
test("equal means use minimum tied rank only among supported athletes", () => {
  const athlete = structuredClone(scenario.athletes.find((a) => a.supported));
  const other = { ...structuredClone(athlete), id: "test-only" };
  assert.deepEqual(
    model.ranking([athlete, other], scenario.target).map((r) => r.rank),
    [1, 1],
  );
});
