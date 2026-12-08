const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-penalty-tuning-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["env_lambda", "spatial_lambda", "biotic_lambda", "tune_regularization", "tune_steps", "cv_k"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], runs = [], errors = [];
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
    await change("en");
    await open("s-jSDM Workflow");
    const values = { env_lambda: "0.1", spatial_lambda: "0.1", biotic_lambda: "0", tune_steps: "5", cv_k: "2" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await set("tune_regularization", true);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      const expected = controls.map((id, j) => ["sjsdm_" + id, messages[j][i]]);
      await reveal(field("env_lambda"));
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      assert(await field("tune_regularization").isChecked());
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
      checked.push({ locale, displayed: expected.length, dictionary: true, protectedInputs: true });
    }
    await change("en");
    await open("s-jSDM Workflow");
    for (const [id, file] of [["Y_file", "Y.csv"], ["env_file", "XData.csv"]]) {
      await reveal(page.locator("#sjsdm_" + id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(path.join(fixture, file));
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    for (const [id, value] of Object.entries({ iter: "1", sampling: "100", step_size: "10", env_formula: "~ x001",
      biotic_df: "2" })) await fill(id, value);
    for (const id of ["do_anova", "do_internal", "do_assembly", "do_predict", "do_rsquared", "do_importance",
      "do_weights", "do_residuals", "do_plots", "se"]) await set(id, false);
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [locale, tune, spatial] of [["fr", false, "0.1"], ["zh-CN", true, "0.4"]]) {
      await change(locale);
      await set("tune_regularization", tune);
      await fill("spatial_lambda", spatial);
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await reveal(field("run"));
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("sjsdm_run_summary").textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 300000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const read = relative => fs.readFileSync(file(relative));
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const config = read("used_config.yml").toString("utf8");
      assert.match(config, /^  biotic_lambda: 0(?:\.0+)?\s*$/mu);
      assert.match(config, /^  spatial_model: none\s*$/mu);
      const tuningTable = file("tables/sjSDM_cv_result_long.csv");
      assert.equal(fs.existsSync(tuningTable), tune);
      if (tune) {
        assert(!fs.existsSync(file("diagnostics/sjSDM_cv_error.txt")),
          fs.existsSync(file("diagnostics/sjSDM_cv_error.txt")) ? fs.readFileSync(file("diagnostics/sjSDM_cv_error.txt"), "utf8") : "");
        assert(fs.statSync(file("tables/sjSDM_cv_result.rds")).size > 0);
      }
      assert.match(read("report/sjSDM_report.html").toString("utf8"), /sjSDM.{0,20}report/iu);
      const covarianceHash = sha(read("tables/covariance_matrix.csv"));
      const coefficientsHash = sha(read("tables/coef_environment.csv"));
      runs.push({ name, locale, tune, spatial, covarianceHash, coefficientsHash, englishReport: true });
    }
    assert.equal(runs[0].covarianceHash, runs[1].covarianceHash);
    assert.equal(runs[0].coefficientsHash, runs[1].coefficientsHash);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]),
      checked, runs, errors }, null, 2) + "\n");
    console.log("Verified sjSDM penalty and tuning help in all 15 locales and two real CPU fits.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
