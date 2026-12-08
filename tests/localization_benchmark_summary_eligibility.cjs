const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, rulesReport, metricReport] = process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_summary_eligibility.cjs QA_URL REPORT STAGE [RULES_REPORT] [METRIC_REPORT]");
const metrics = metricReport && require("./localization_benchmark_metric_headers.cjs")("simulation");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-summary-eligibility-01.psv"));
const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const [header, notice] = entries.map(entry => entry[0]);
const rulesCatalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-simulation-rules-01.psv"));
const rulesEntries = rulesCatalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const ruleNames = ["Status", ...rulesEntries.slice(0, 5).map(row => row[0])];
const ruleNotes = rulesEntries.slice(5).map(row => row[0]);
const hash = filename => crypto.createHash("sha256").update(fs.readFileSync(filename)).digest("hex");
const specs = {
  univ_effects_table: ["04_unified_standard_results/effects_all_models_long.csv", [0, 1, 2, 3], true],
  univ_associations_table: ["04_unified_standard_results/associations_all_models_long.csv", [0, 1, 2, 3], true],
  univ_comparable_table: ["06_compare_models/comparable_results_matrix.csv", [], false]
};

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [];
  const rulesChecked = [];
  const errors = [];
  const baseline = {};
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert(entries.every(row => row.length === locales.length));
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    await page.locator('input[name="univ_data_source"][value="synthetic"]').check();
    await page.locator("#univ_engines input").evaluateAll(inputs => inputs.forEach(input => {
      if (input.checked !== ["Hmsc", "jSDM"].includes(input.value)) input.click();
    }));
    for (const [key, value] of Object.entries({
      n_sites: 30, n_species: 5, hmsc_samples: 12, hmsc_transient: 20, jsdm_mcmc: 100, jsdm_burnin: 40
    })) {
      await page.locator("#univ_" + key).fill(String(value));
      await page.locator("#univ_" + key).press("Tab");
    }
    await page.locator("#univ_run_all").click();
    const output = await page.waitForFunction(() => {
      const lines = document.getElementById("univ_run_summary")?.textContent.trim().split(/\r?\n/u) ?? [];
      const paths = ["Master folder: ", "Master ZIP: "].map(prefix =>
        lines.find(line => line.startsWith(prefix))?.slice(prefix.length));
      return paths.every(value => value && value !== "None yet") && paths;
    }, null, { timeout: 240000 }).then(handle => handle.jsonValue()).catch(async cause => {
      throw Error((await page.locator("#univ_run_summary").textContent()) + "\n" + (await page.locator("#univ_log").textContent()), { cause });
    });
    const [master, zip] = output.map(filename => fs.realpathSync(filename));
    const rel = path.relative(fs.realpathSync(stage), master);
    assert(!path.isAbsolute(rel) && rel.startsWith("output" + path.sep), rel);
    const hashes = Object.fromEntries(Object.values(specs).map(([filename]) => {
      const csv = path.join(master, filename);
      assert.match(fs.readFileSync(csv, "utf8").split(/\r?\n/u, 1)[0], /(?:^|,)"?comparable"?(?:,|$)/u, csv);
      return [csv, hash(csv)];
    }));
    hashes[zip] = hash(zip);
    const overview = path.join(master, "06_compare_models", "compare_models_summary.csv");
    hashes[overview] = hash(overview);
    console.log("Real Hmsc/jSDM benchmark built:", rel);
    const status = page.locator("#univ_status_table table.studio-table-lang-en:has(tbody)");
    await status.getByText("jSDM", { exact: true }).waitFor();
    const fitted = (await status.locator("tbody tr").evaluateAll(rows => rows.map(row => [row.cells[0].textContent, row.cells[1].textContent])));
    assert.deepEqual(new Map(fitted), new Map([["Hmsc", "fitted"], ["jSDM", "fitted"]]));
    for (const [index, locale] of locales.entries()) {
      const pack = index ? JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8")) : {};
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
      const heading = pack[header] ?? header;
      assert.equal(heading, entries[0][index]);
      assert.equal(pack[notice] ?? notice, entries[1][index]);
      const description = page.locator('.tab-pane[data-value="Universal Benchmark"] .note').getByText(entries[1][index], { exact: true });
      await description.waitFor();
      if (metrics) {
        await page.locator("#univ_simulation_eligibility_note").getByText(entries[1][index], { exact: true }).waitFor();
        await metrics.check(page, locale, index, pack);
      }
      const cases = {};
      for (const [id, [, columns, summary]] of Object.entries(specs)) {
        const table = page.locator("#" + id + " table.studio-table-lang-" + locale + ":has(tbody)");
        await table.waitFor();
        const name = summary ? heading : pack.Comparable ?? "Comparable";
        const result = await table.evaluate((el, name) => {
          const dt = window.jQuery(el).DataTable();
          const headers = dt.columns().header().toArray().map(node => node.textContent);
          const index = headers.indexOf(name);
          const values = index >= 0 ? dt.column(index).data().toArray() : [];
          return { index, headers, values, data: dt.rows().data().toArray() };
        }, name);
        assert(result.index >= 0, locale + " " + id + ": " + JSON.stringify(result.headers));
        if (summary) {
          assert(result.values.length > 0 && result.values.every(value => value === (pack.Yes ?? "Yes")), locale + " " + id);
          const data = result.data.map(row => columns.map(column => row[column]));
          if (!index) baseline[id] = data;
          else assert.deepEqual(data, baseline[id], locale + " " + id + ": model values or IDs");
        } else {
          assert.notEqual(name, heading);
          assert.equal(result.values.length, 6);
          assert(result.values.includes(pack.No ?? "No"));
          if (rulesReport) {
            assert.deepEqual(result.headers, ["Comparison", "Comparable", "Note"].map(key => pack[key] ?? key), locale);
            const reviewed = new Map(rulesEntries.map(row => [row[0], row[index]]));
            const display = key => {
              if (reviewed.has(key)) assert.equal(pack[key] ?? key, reviewed.get(key), locale + ": " + key);
              return pack[key] ?? key;
            };
            const expected = ruleNames.map((key, i) => [
              display(key), display(i < 5 ? "Yes" : "No"), display(ruleNotes[i])
            ]);
            const rendered = await table.locator("tbody tr").evaluateAll(rows => rows.map(row =>
              [...row.cells].map(cell => cell.textContent)));
            assert.deepEqual(rendered, expected, locale + ": simulated comparability rules");
            rulesChecked.push({ locale, displayed: reviewed.size, rows: rendered.length });
          }
        }
        cases[id] = result.values.length;
      }
      await page.setViewportSize({ width: 390, height: 800 });
      await page.waitForFunction(text => [...document.querySelectorAll(".note")]
        .some(el => el.textContent === text && el.clientWidth > 0 && el.scrollWidth <= el.clientWidth + 1), entries[1][index]);
      await page.setViewportSize({ width: 1180, height: 800 });
      checked.push({ locale, displayed: entries.length, cases, widths: [1180, 390] });
    }
    for (const [filename, before] of Object.entries(hashes)) assert.equal(hash(filename), before, filename);
    assert.deepEqual(errors, []);
    if (metrics) metrics.write(metricReport);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages: [header, notice], checked, errors, fitted, master, archiveHashes: hashes
    }, null, 2) + "\n");
    if (rulesReport) fs.writeFileSync(rulesReport, JSON.stringify({
      sha256: crypto.createHash("sha256").update(rulesCatalog).digest("hex"),
      sourceMessages: rulesEntries.map(row => row[0]),
      checked: rulesChecked, errors, fitted, master, archiveHashes: hashes
    }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
