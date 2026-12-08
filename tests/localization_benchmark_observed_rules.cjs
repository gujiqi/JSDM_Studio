const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, metricReport] = process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_observed_rules.cjs QA_URL REPORT STAGE [METRIC_REPORT]");
const metrics = metricReport && require("./localization_benchmark_metric_headers.cjs")("observed");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-observed-rules-01.psv"));
const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const reviewed = new Map(entries.map(row => [row[0], row]));
const outputs = ["Environmental effects", "Predictions", "Occupancy", "Associations", "Runtime"];
const rules = entries.slice(5).map(row => row[0]);
const relFile = "06_compare_models/comparability_rules.csv";
const species = ["Runtime", "Associations", "observed_sp"];
const stages = Array.from({ length: 24 }, (_, i) => {
  const x = (i * 11 % 25) - 12;
  const values = [Number((i * 5 + 3) % 11 < 4), Number((i * 4 + 2) % 13 < 6), Number((i * 7 + 6) % 17 < 8)];
  return { id: "site_" + (i + 1), x, values };
});
const toCsv = (header, rows) => [header, ...rows].map(row => row.join(",")).join("\n") + "\n";
const samples = {
  y: toCsv(["site_id", ...species], stages.map(({ id, values }) => [id, ...values])),
  x: toCsv(["site_id", "Predictions"], stages.map(({ id, x }) => [id, x])),
  visits: toCsv(["site_id", "visit_id", ...species], stages.flatMap(({ id, values }, i) => [0, 1, 2].map(visit =>
    [id, "visit" + (visit + 1), ...values.map((value, j) => Number(value && (i + j + visit) % 3 !== 2))]))),
  new_x: toCsv(["site_id", "Predictions"], [-8, -6, -3, 2, 5, 8].map((x, i) => ["new_" + (i + 1), x])),
  test_y: toCsv(["site_id", ...species], [0, 1, 2, 3, 4, 5].map(i =>
    ["new_" + (i + 1), i % 2, Number(i % 3 === 0), Number(i > 2)]))
};
const hash = filename => crypto.createHash("sha256").update(fs.readFileSync(filename)).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [];
  const checked = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert(entries.every(row => row.length === locales.length));
    const packs = Object.fromEntries(locales.slice(1).map(code => [code,
      JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + code + ".json"), "utf8"))]));
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    await page.locator('input[name="univ_data_source"][value="empirical"]').check();
    const table = (id, locale) => page.locator("#" + id + " table.studio-table-lang-" + locale + ":has(tbody)");
    const body = selected => selected.locator("tbody tr").evaluateAll(rows => rows.map(row =>
      [...row.cells].map(cell => cell.textContent)));
    const translate = (index, key) => packs[locales[index]]?.[key] ?? key;
    const each = async (state, fn) => {
      for (const [index, locale] of locales.entries()) {
        checked[index] ??= { locale, displayed: 0, cases: [] };
        await page.selectOption("#studio-language", locale);
        await page.waitForFunction(code => document.documentElement.lang === code, locale);
        await fn(index, locale, checked[index]);
        checked[index].cases.push(state);
      }
      await page.selectOption("#studio-language", "en");
      await page.waitForFunction(() => document.documentElement.lang === "en");
      console.log("Observed benchmark:", state);
    };
    await each("idle", async (index, locale) => {
      await table("univ_comparable_table", locale).getByText(translate(index, "No universal benchmark output has been generated yet."),
        { exact: true }).waitFor();
      await table("univ_detection_table", locale).getByText(translate(index, "No observed-data detection model has been fitted."),
        { exact: true }).waitFor();
    });
    await page.locator("#univ_empirical_profile").evaluate(el => el.selectize.setValue("quick"));
    assert.equal(await page.locator("#univ_empirical_profile").inputValue(), "quick");
    for (const [key, data] of Object.entries(samples)) {
      const id = "univ_empirical_" + key;
      await page.locator("#" + id).setInputFiles({ name: key + ".csv", mimeType: "text/csv", buffer: Buffer.from(data) });
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true }).waitFor();
    }
    await page.locator("#univ_run_all").click();
    const [master, archive] = await page.waitForFunction(() => {
      const elements = document.getElementById("univ_run_summary")?.textContent.trim().split(/\r?\n/u) ?? [];
      const paths = ["Master folder: ", "Master ZIP: "].map(prefix =>
        elements.find(line => line.startsWith(prefix))?.slice(prefix.length));
      return paths.every(value => value && value !== "None yet") && paths;
    }, null, { timeout: 420000 }).then(handle => handle.jsonValue()).catch(async cause => {
      throw Error((await page.locator("#univ_run_summary").textContent()) + "\n" + (await page.locator("#univ_log").textContent()), { cause });
    });
    const base = fs.realpathSync(master);
    const relative = path.relative(fs.realpathSync(stage), base);
    assert(!path.isAbsolute(relative) && relative.startsWith("output" + path.sep + "empirical_benchmark_"), relative);
    const file = path.join(base, relFile);
    const outputsToCheck = [file, archive, path.join(base, "04_unified_standard_results", "predictions_all_models_long.csv"),
      path.join(base, "06_compare_models", "universal_benchmark_comparison.csv")];
    const hashes = Object.fromEntries(outputsToCheck.map(filename => [filename, hash(filename)]));
    assert.match(fs.readFileSync(file, "utf8"), /^"output","comparison_rule"/u);
    const states = table("univ_status_table", "en");
    await states.getByText("spOccupancy", { exact: true }).waitFor();
    const outcomes = (await body(states)).map(row => [row[0], row[1]]);
    assert.equal(outcomes.length, 7);
    assert.deepEqual(outcomes.map(row => row[0]), ["Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "sjSDM", "boral"]);
    assert(outcomes.every(row => row[1] === "fitted"), JSON.stringify(outcomes));
    await each("completed rules and unchanged species identifiers", async (index, locale, record) => {
      const display = key => {
        const value = translate(index, key);
        if (reviewed.has(key)) assert.equal(value, reviewed.get(key)[index], locale + ": " + key);
        return value;
      };
      const current = table("univ_comparable_table", locale);
      await current.getByText(display(rules[0]), { exact: true }).waitFor();
      const headers = await current.evaluate(el => window.jQuery(el).DataTable().columns().header().toArray().map(node => node.textContent));
      assert.deepEqual(headers, ["Output", "Comparison rule"].map(display), locale);
      assert.deepEqual(await body(current), outputs.map((key, row) => [display(key), display(rules[row])]), locale);
      if (metrics) {
        assert.equal(await page.locator("#univ_simulation_eligibility_note .note").count(), 0, locale);
        await metrics.check(page, locale, index, packs[locale] ?? {});
      }
      const detection = table("univ_detection_table", locale);
      await detection.getByText("spOccupancy", { exact: true }).first().waitFor();
      const predictions = table("univ_predictions_table", locale);
      const search = page.locator("#univ_predictions_table .dataTables_filter input");
      for (const name of species) {
        await search.fill(name);
        await predictions.locator("tbody td:nth-child(3)").getByText(name, { exact: true }).first().waitFor();
      }
      await search.fill("missing-species-qa");
      await predictions.getByText(display("No matching records found"), { exact: true }).waitFor();
      await search.fill("");
      await page.setViewportSize({ width: 390, height: 800 });
      await page.waitForFunction(() => {
        const scroller = document.querySelector("#univ_comparable_table .dataTables_scrollBody")?.getBoundingClientRect();
        return scroller?.width > 0 && scroller.x >= -1 && scroller.right <= innerWidth + 1;
      });
      await page.setViewportSize({ width: 1180, height: 800 });
      record.displayed = entries.length;
    });

    // Preserve the actual run and add the two failure states in the isolated stage.
    const saved = file + ".qa-copy";
    assert(!fs.existsSync(saved));
    fs.renameSync(file, saved);
    try {
      await page.selectOption("#studio-language", "zh-CN");
      await each("missing result file", async (index, locale) => {
        const row = table("univ_comparable_table", locale).locator("tbody tr");
        await row.getByText(translate(index, "Output file is missing."), { exact: true }).waitFor();
        await row.getByText(relFile, { exact: true }).waitFor();
      });
      fs.mkdirSync(file);
      try {
        await page.selectOption("#studio-language", "zh-CN");
        let diagnostic;
        await each("unreadable result file", async (index, locale) => {
          const current = table("univ_comparable_table", locale);
          await current.getByText(translate(index, "Output file could not be read."), { exact: true }).waitFor();
          const [row] = await body(current);
          assert.equal(row[1], relFile);
          assert(row[2]?.length > 0);
          diagnostic ??= row[2];
          assert.equal(row[2], diagnostic, locale + ": native diagnostic");
        });
      } finally {
        fs.rmdirSync(file);
      }
    } finally {
      fs.renameSync(saved, file);
    }
    for (const [filename, before] of Object.entries(hashes)) assert.equal(hash(filename), before, filename);
    assert.deepEqual(errors, []);
    if (metrics) metrics.write(metricReport);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages: [...reviewed.keys()], checked, errors, outcomes, archiveHashes: hashes
    }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
