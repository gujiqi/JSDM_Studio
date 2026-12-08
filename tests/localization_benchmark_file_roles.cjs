const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
assert(url && report && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_file_roles.cjs QA_URL REPORT");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-file-roles-01.psv"));
const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const audited = new Map(entries.map(entry => [entry[0], entry]));
const inventory = [
  ["Y_occurrence.csv", "Presence/absence response matrix"],
  ["Y_count.csv", "Count response matrix"],
  ["Y_normal.csv", "Continuous response matrix"],
  ["XData.csv", "Environmental predictors"],
  ["traits.csv", "Species traits"],
  ["studyDesign.csv", "Training design for random effects"],
  ["coordinates.csv", "Spatial coordinates"],
  ["phylogeny.nwk", "Newick phylogenetic tree"],
  ["taxonomy.csv", "Taxonomic rank table"],
  ["newdata.csv", "Prediction covariates"],
  ["newcoords.csv", "Coordinates for prediction"],
  ["folds.csv", "Cross-validation fold assignments"],
  ["trial.size.csv", "Number of binomial trials"],
  ["offset.csv", "Offset matrix"],
  ["row.ids.csv", "Row-effect grouping identifiers"],
  ["ranef.ids.csv", "Grouping identifiers for response-specific random intercepts"],
  ["distmat.csv", "Distance matrix"],
  ["spOccupancy_y_detection.csv", "Repeated detection and non-detection records"],
  ["occ.covs.csv", "Occupancy covariates"],
  ["det.covs.csv", "Detection covariates"],
  ["truth/latent_occurrence.csv", "Simulated latent occurrence states"],
  ["truth/occurrence_probability.csv", "Simulated occurrence probabilities"],
  ["truth/true_environment_effects.csv", "True environmental effects"],
  ["truth/true_species_associations.csv", "True residual associations between species"],
  ["truth/true_predictions.csv", "True occurrence probabilities at prediction sites"],
  ["truth/derived_phylogeny_correlation_reference.csv", "Derived phylogenetic correlation reference"],
  ["truth/data_generation_config.yml", "Simulation generation metadata"],
  ["truth/data_generation_script.R", "Simulation data generation script"]
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const widths = [1180, 390];
  const checked = [];
  const errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: widths[0], height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert(entries.every(entry => entry.length === locales.length));
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    const mode = page.locator('input[name="univ_data_source"][value="upload"]');
    await mode.check();
    for (const [index, locale] of locales.entries()) {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
      assert(await mode.isChecked(), locale);
      const pack = index === 0 ? {} :
        JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8"));
      const keys = new Set();
      const expected = new Map(inventory.map(([file, role]) => {
        if (index) assert(Object.hasOwn(pack, role), locale + ": missing " + role);
        const translation = pack[role] ?? role;
        if (audited.has(role)) {
          assert.equal(translation, audited.get(role)[index], locale + ": " + role);
          keys.add(role);
        }
        return [file, translation];
      }));
      assert.equal(keys.size, audited.size);
      const selector = "#univ_required_files table.studio-table-lang-" + locale + ":has(tbody)";
      const table = page.locator(selector);
      await table.waitFor();
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(50).draw());
      await page.waitForFunction(s => document.querySelectorAll(s + " tbody tr").length === 28, selector);
      const rendered = await table.locator("tbody tr").evaluateAll(rows => rows.map(row => [
        row.cells[0].textContent, row.cells[1].textContent
      ]));
      assert.deepEqual(new Map(rendered), expected, locale + ": rendered names and roles");
      for (const width of widths) {
        await page.setViewportSize({ width, height: 800 });
        await page.waitForFunction(() => {
          const bound = document.querySelector("#univ_required_files .dataTables_scrollBody")?.getBoundingClientRect();
          return bound && bound.width > 0 && bound.left >= -1 && bound.right <= innerWidth + 1;
        });
      }
      await page.setViewportSize({ width: widths[0], height: 800 });
      checked.push({ locale, displayed: keys.size, fileRows: rendered.length, widths });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages: [...audited.keys()], checked, errors, fileNames: inventory.map(([file]) => file)
    }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
