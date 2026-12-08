const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");

const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-metric-headers-01.psv"));
const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const sha256 = crypto.createHash("sha256").update(catalog).digest("hex");
const reviewed = new Map(entries.map(row => [row[0], row]));
const textHeaders = new Set(["Generating structure", "Template alignment", "Prediction note"]);
const order = {
  simulation: {
    univ_status_table: ["Generating structure", "Template alignment", "Package-native simulation"],
    univ_compare_table: ["Generating structure", "Template alignment", "Package-native simulation",
      "Prediction RMSE against simulated truth", "Calibration intercept", "Calibration slope",
      "Pearson correlation coefficient", "Spearman rank correlation", "Evaluated predictions", "Agreement in effect direction"]
  },
  observed: {
    univ_status_table: ["Effects", "Association estimates", "Training predictions", "New-site predictions",
      "Runtime (seconds)", "Prediction note"],
    univ_compare_table: ["Held-out Brier score", "Mean species AUC", "Species with an AUC estimate", "Evaluated site–species pairs"]
  }
};

function metricHeaders(mode) {
  const checked = [];
  const baseline = {};
  const specs = order[mode];
  return {
    async check(page, locale, index, pack) {
      const found = new Set();
      const count = {};
      for (const [id, keys] of Object.entries(specs)) {
        const labels = keys.map(key => {
          if (index) assert(Object.hasOwn(pack, key), locale + ": " + key);
          const value = pack[key] ?? key;
          if (reviewed.has(key)) {
            assert.equal(value, reviewed.get(key)[index], locale + ": " + key);
            found.add(key);
          }
          return value;
        });
        const table = page.locator("#" + id + " table.studio-table-lang-" + locale + ":has(tbody)");
        await table.waitFor();
        const result = await table.evaluate((el, keys) => {
          const dt = window.jQuery(el).DataTable();
          const headers = dt.columns().header().toArray().map(node => node.textContent);
          const columns = keys.map(key => headers.indexOf(key));
          return { headers, columns, values: dt.rows().data().toArray().map(row => columns.map(column => row[column])) };
        }, labels);
        assert(result.columns.every(column => column >= 0), locale + " " + id + ": " + JSON.stringify(result.headers));
        const numeric = result.values.map(row => row.filter((_, position) =>
          !textHeaders.has(keys[position]) && keys[position] !== "Package-native simulation"));
        if (!index) {
          baseline[id] = numeric;
          if (numeric.some(row => row.length))
            assert(numeric.flat().some(value => typeof value === "number" && Number.isFinite(value)), id);
        } else assert.deepEqual(numeric, baseline[id], locale + " " + id + ": numeric results");
        count[id] = result.values.length;
      }
      checked.push({ locale, keys: [...found], count });
    },
    write(filename) {
      fs.writeFileSync(filename, JSON.stringify({ mode, sha256, checked }, null, 2) + "\n");
    }
  };
}

module.exports = metricHeaders;

if (require.main === module) {
  const [simulation, observed, output] = process.argv.slice(2);
  assert(simulation && observed && output, "Usage: node tests/localization_benchmark_metric_headers.cjs SIM_JSON OBS_JSON REPORT");
  const [sim, obs] = [simulation, observed].map(filename => JSON.parse(fs.readFileSync(filename, "utf8")));
  assert.equal(sim.mode, "simulation");
  assert.equal(obs.mode, "observed");
  assert.equal(sim.sha256, sha256);
  assert.equal(obs.sha256, sha256);
  assert.equal(sim.checked.length, 15);
  assert.equal(obs.checked.length, 15);
  const checked = sim.checked.map(({ locale, count, keys }, index) => {
    const branch = obs.checked[index];
    assert.equal(branch.locale, locale);
    const coverage = [...keys, ...branch.keys].sort();
    assert.deepEqual(coverage, [...reviewed.keys()].sort(), locale);
    return { locale, displayed: coverage.length, simulation: count, observed: branch.count };
  });
  fs.writeFileSync(output, JSON.stringify({ sha256, sourceMessages: [...reviewed.keys()], checked, errors: [] }, null, 2) + "\n");
}
