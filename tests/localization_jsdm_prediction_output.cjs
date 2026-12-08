const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-jsdm-prediction-output-01.psv");
const rows = bytes => bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const messages = rows(source);
const recorded = rows(read("i18n/reviewed-jsdm-initialization-diagnostics-01.psv"))[8];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const choices = JSON.parse(read("www/studio-statistical-choices.json")).jsdm_predict_type;
const fixed = [
  "prediction_histograms", "table_model_spec", "table_beta", "table_lambda", "table_gamma", "table_alpha",
  "table_predictions", "out_trace", "out_pred", "out_report", "out_csv_tables"
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [], runs = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(tab => {
        studioNavigate(tab);
        const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
        pane.querySelectorAll(".accordion-button.collapsed").forEach(btn => btn.click());
        pane.querySelectorAll("details").forEach(d => { d.open = true; });
      }, tab);
      return page.locator('.tab-pane[data-value="' + tab + '"]');
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const fill = async (id, value) => {
      const field = page.locator("#jsdm_" + id);
      await field.fill(value);
      await field.press("Tab");
    };
    const select = (id, value) => page.locator("#jsdm_" + id).evaluate((el, value) => el.selectize.setValue(value), value);
    const set = (id, value) => page.locator("#jsdm_" + id).setChecked(value);
    await change("en");
    await open("jSDM Workflow");
    await select("predict_type", "quantile");
    await fill("predict_probs", "0.1,0.5,0.9");
    for (const id of fixed) await set(id, false);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      const pane = await open("jSDM Workflow");
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const t = key => pack[key] ?? key;
      assert(messages.every(row => t(row[0]) === row[i]));
      for (const j of [0, 4]) await pane.getByText(messages[j][i], { exact: true }).waitFor();
      const expected = [["do_predict", 1], ["predict_type", 2], ["predict_probs", 3], ["out_figures", 5]]
        .map(([id, key]) => ["jsdm_" + id, messages[key][i]])
        .concat(fixed.map(id => ["jsdm_" + id, recorded[i]]));
      for (const [id, text] of expected)
        await page.locator("#" + id + "-meaning").getByText(text, { exact: true }).waitFor();
      for (const id of fixed) assert(!await page.locator("#jsdm_" + id).isChecked());
      const labels = Object.entries(choices).map(([code, term]) => [code, t(term) + " (" + code + ")"]);
      await page.waitForFunction(labels => {
        const el = document.getElementById("jsdm_predict_type").selectize;
        return el.getValue() === "quantile" && Shiny.shinyapp.$inputValues.jsdm_predict_type === "quantile" &&
          labels.every(([key, label]) => el.options[key]?.[el.settings.labelField] === label);
      }, labels);
      assert.equal(await page.locator("#jsdm_predict_probs").inputValue(), "0.1,0.5,0.9");
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("jsdm_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, tr.cells[3].textContent]));
        return expected.every(([key, text]) => byId.get(key) === text);
      }, { selector, expected });
      checked.push({ locale, displayed: messages.length, recordedControls: fixed.length, dictionary: true, predictionCodes: true });
    }
    await change("en");
    await open("jSDM Workflow");
    for (const [id, filename] of [["Y_file", "Y.csv"], ["X_file", "XData.csv"]]) {
      await page.locator("#jsdm_" + id).setInputFiles(path.join(fixture, filename));
      await page.locator("#jsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    await select("model_type", "binomial_probit");
    await select("site_effect", "none");
    await fill("site_formula", "~ x001");
    await fill("n_latent", "2");
    await fill("Id_sites", "1,2");
    await fill("Id_species", "1,2");
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [locale, mode, enabled] of [["vi", "mean", true], ["ar", "quantile", true], ["ja", "posterior", true], ["zh-CN", "mean", false]]) {
      await change(locale);
      await select("predict_type", mode);
      await set("do_predict", enabled);
      await set("out_figures", false);
      const old = new Set(names()), previous = (await page.locator("#jsdm_run_summary").textContent()).split("\n").at(-1);
      await page.locator("#jsdm_run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("jsdm_run_summary")?.textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !old.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      for (const relative of ["tables/beta_summary.csv", "tables/model_spec.csv", "predictions/fitted_values.csv", "standard/predictions_long.csv"])
        assert(fs.statSync(file(relative)).size > 0, relative);
      assert.match(fs.readFileSync(file("report/jSDM_report.html"), "utf8"), /jSDM workflow report/u);
      assert(!fs.existsSync(file("plots/jSDM_diagnostics.pdf")));
      assert(fs.existsSync(file("plots/residual_cor.pdf")));
      const options = fs.readFileSync(file("used_config.yml"), "utf8");
      for (const option of ["table_beta", "table_model_spec", "csv_tables", "report"])
        assert.match(options, new RegExp("(?:^|\\n)  " + option + ": (?:no|false)\\b", "iu"));
      assert.equal(fs.existsSync(file("predictions/predict_jSDM.rds")), enabled);
      if (enabled) {
        assert.match(fs.readFileSync(file("predictions/predict_jSDM_manifest.csv"), "utf8"), /"saved"/u);
        const command = [
          'a <- commandArgs(TRUE); x <- readRDS(a[1]); kind <- a[2];',
          'stopifnot(length(x)>0);',
          'if (kind=="mean") stopifnot(is.numeric(x)) else if (kind=="quantile") stopifnot(is.data.frame(x[[1]]),all(c("mean","10%","50%","90%") %in% names(x[[1]]))) else stopifnot(inherits(x[[1]],"mcmc"));',
          'cat(kind)'
        ].join(" ");
        assert.equal(execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
          ["--vanilla", "-e", command, file("predictions/predict_jSDM.rds"), mode], { cwd: stage, encoding: "utf8" }).trim(), mode);
      }
      runs.push({ locale, mode, enabled, name, fittedValuesRetained: true, englishReport: true, generalPdfDisabled: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(source).digest("hex"), sourceMessages: messages.map(row => row[0]), checked, runs, errors
    }, null, 2) + "\n");
    console.log("Verified jSDM prediction/output localization in 15 locales and four fitted branches.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
