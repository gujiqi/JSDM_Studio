const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-prediction-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["do_predict"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(tab => studioNavigate(tab), tab);
      await page.locator('.tab-pane[data-value="' + tab + '"]').waitFor();
    };
    const reveal = async target => {
      if (await target.isVisible()) return;
      const accordion = target.locator("xpath=ancestor::*[contains(concat(' ',normalize-space(@class),' '),' accordion-item ')][1]");
      const button = accordion.locator(".accordion-button").first();
      if (await button.count() && await button.getAttribute("aria-expanded") === "false") await button.click();
      await target.waitFor();
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#sjsdm_" + id);
    const fill = async (id, value) => { await reveal(field(id)); await field(id).fill(value); await field(id).press("Tab"); };
    const set = async (id, value) => { await reveal(field(id)); await field(id).setChecked(value); };
    const select = async (id, code) => field(id).evaluate((el, code) => el.selectize.setValue(code), code);
    await change("en");
    await open("s-jSDM Workflow");
    await set("do_predict", true);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      await reveal(field("do_predict"));
      const expected = controls.map(id => ["sjsdm_" + id, messages[0][i]]);
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      assert(await field("do_predict").isChecked());
      await page.locator('label:has(#sjsdm_do_predict) [translate="no"]').getByText("predict.sjSDM", { exact: true }).waitFor();
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      await reveal(page.locator("#parameter_dictionary_table"));
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("sjsdm_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, tr.cells[3].textContent]));
        return expected.every(([id, help]) => byId.get(id) === help);
      }, { selector, expected });
      checked.push({ locale, displayed: messages.length, dictionary: true, protectedInputs: true, protectedFunction: true });
    }
    await change("en");
    await open("s-jSDM Workflow");
    const rows = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const spatial = rows.map((line, i) => !i ? "site_id,sx,sy" :
      [line.split(",")[0], i % 5 / 5, Math.floor(i / 5) / 5].join(",")).join("\n") + "\n";
    async function upload(id, name, contents) {
      await reveal(field(id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(contents ? { name, mimeType: "text/csv", buffer: Buffer.from(contents) } : path.join(fixture, name));
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    await upload("Y_file", "Y.csv");
    await upload("env_file", "XData.csv");
    await upload("spatial_file", "spatial.csv", spatial);
    await upload("newdata_file", "newdata.csv", "site_id,x001\nnew_a,\nnew_b,1\n");
    for (const [id, value] of Object.entries({ iter: "11", sampling: "600", step_size: "21", env_formula: "~ x001",
      spatial_formula: "~ 0 + .", biotic_df: "2" })) await fill(id, value);
    await select("spatial_model", "linear");
    for (const id of ["generate_spatial_ev", "do_anova", "do_internal", "do_assembly", "do_rsquared", "do_importance", "do_weights",
      "do_residuals", "do_plots", "se"]) await set(id, false);
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const runs = [];
    for (const hasSpatial of [false, true]) {
      await change("en");
      if (hasSpatial) await upload("spatial_new_file", "new_spatial.csv", "site_id,sx,sy\nnew_a,0.1,0.4\nnew_b,0.3,0.6\n");
      await change("fr");
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await reveal(field("run"));
      await field("run").click();
      await page.waitForFunction(previous => {
        const line = document.getElementById("sjsdm_run_summary").textContent.split("\n").at(-1);
        return line !== previous && /\.zip\s*$/u.test(line);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const read = relative => fs.readFileSync(file(relative), "utf8");
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const training = read("standard/predictions_long.csv");
      assert.equal(training.trim().split(/\r?\n/u).length, 73);
      assert.match(training, /site00001.*sp00001/u);
      const changes = read("predictions/sjSDM_newdata_adjustments.csv");
      assert.match(changes, /"x001","new_a"[^\r\n]*non_numeric_or_missing_value_imputed_from_training_median/u);
      const manifest = read("predictions/sjSDM_predict_manifest.csv");
      if (hasSpatial) {
        assert.match(manifest, /saved_training_probability_and_optional_newdata_probability/u);
        const spatialChanges = read("predictions/sjSDM_new_spatial_adjustments.csv");
        assert.match(spatialChanges, /no_newdata_adjustments_needed/u);
        const predictions = read("predictions/newdata_predictions_long.csv");
        assert.equal(predictions.trim().split(/\r?\n/u).length, 7);
        assert.match(predictions, /new_a.*sp00001/u);
        assert.match(predictions, /new_b.*sp00003/u);
      } else {
        assert.match(manifest, /saved_training_probability_newdata_skipped/u);
        assert.match(read("diagnostics/sjSDM_predict_note.txt"), /new_spatial\.csv is required/u);
        assert(!fs.existsSync(file("predictions/newdata_predictions_long.csv")));
      }
      assert.match(read("report/sjSDM_report.html"), /sjSDM.{0,20}report/iu);
      runs.push({ name, locale: "fr", hasSpatial, trainingRows: 72, newRows: hasSpatial ? 6 : 0, englishReport: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, errors, runs }, null, 2) + "\n");
    console.log("Verified sjSDM prediction controls in 15 locales and both spatial prediction outcomes.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
