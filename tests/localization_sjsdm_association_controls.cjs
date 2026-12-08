const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-association-controls-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = [["biotic_df", "df"], ["on_diag", "on_diag"], ["reg_on_Cov", "reg_on_Cov"], ["inverse", "inverse"]];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], runs = [], errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(btn => btn.click());
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#sjsdm_" + id);
    const fill = async (id, value) => { await field(id).fill(value); await field(id).press("Tab"); };
    await change("en");
    await open("s-jSDM Workflow");
    assert.equal(await field("biotic_df").inputValue(), "");
    await fill("biotic_df", "2");
    await field("on_diag").check();
    await field("inverse").check();
    await field("reg_on_Cov").uncheck();
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      const expected = controls.map(([id, label], j) => ["sjsdm_" + id, label, messages[j][i]]);
      for (const [id, label, help] of expected) {
        await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
        assert.equal(await page.locator("#" + id).evaluate(el => el.labels[0].textContent.trim()), label);
      }
      assert.equal(await field("biotic_df").inputValue(), "2");
      assert(await field("inverse").isChecked() && await field("on_diag").isChecked() && !await field("reg_on_Cov").isChecked());
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("sjsdm_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, [tr.cells[2].textContent, tr.cells[3].textContent]]));
        return expected.every(([id, label, help]) => byId.get(id)?.[0] === label && byId.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: expected.length, dictionary: true, protectedInputs: true });
    }
    await change("en");
    await open("s-jSDM Workflow");
    for (const [id, file] of [["Y_file", "Y.csv"], ["env_file", "XData.csv"]]) {
      await field(id).setInputFiles(path.join(fixture, file));
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    for (const [id, value] of Object.entries({ iter: "11", sampling: "100", step_size: "24", env_formula: "~ x001",
      biotic_lambda: "0.2", biotic_alpha: "0.5" })) await fill(id, value);
    for (const id of ["do_anova", "do_internal", "do_assembly", "do_predict", "do_rsquared", "do_importance",
      "do_weights", "do_residuals", "do_plots", "se"]) await field(id).uncheck();
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [locale, covariance, flags] of [["es", false, false], ["fi", false, true], ["zh-CN", true, true]]) {
      await change(locale);
      await field("reg_on_Cov").setChecked(covariance);
      await field("inverse").setChecked(flags);
      await field("on_diag").setChecked(flags);
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("sjsdm_run_summary").textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const read = relative => fs.readFileSync(path.join(out, name, relative));
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const config = read("used_config.yml").toString("utf8");
      assert.match(config, /^  biotic_df: 2(?:\.0+)?\s*$/mu);
      for (const [key, value] of [["reg_on_Cov", covariance], ["inverse", flags], ["on_diag", flags]])
        assert.match(config, new RegExp("^  " + key + ": " + (value ? "(?:yes|true)" : "(?:no|false)") + "\\s*$", "imu"));
      assert.match(read("report/sjSDM_report.html").toString("utf8"), /sjSDM.{0,20}report/iu);
      const covarianceHash = sha(read("tables/covariance_matrix.csv"));
      runs.push({ name, locale, covariance, flags, covarianceHash, englishReport: true });
    }
    assert.equal(runs[0].covarianceHash, runs[1].covarianceHash);
    assert.notEqual(runs[1].covarianceHash, runs[2].covarianceHash);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]),
      checked, runs, errors }, null, 2) + "\n");
    console.log("Verified sjSDM association controls in all 15 locales and three actual fits.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
