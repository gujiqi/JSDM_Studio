const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-scheduler-device-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["scheduler", "lr_reduce_factor", "early_stopping", "device", "mixed"];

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
    const values = { scheduler: "1", lr_reduce_factor: "0.51", early_stopping: "2" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await select("device", "gpu");
    await set("mixed", true);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      await reveal(field("scheduler"));
      const expected = controls.map((id, j) => ["sjsdm_" + id, messages[j][i]]);
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      assert.equal(await field("device").inputValue(), "gpu");
      assert(await field("mixed").isChecked());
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
    await reveal(field("scheduler"));
    await select("device", "cpu");
    await select("optimizer", "SGD");
    await set("mixed", false);
    for (const [id, file] of [["Y_file", "Y.csv"], ["env_file", "XData.csv"]]) {
      await reveal(page.locator("#sjsdm_" + id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(path.join(fixture, file));
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    for (const [id, value] of Object.entries({ iter: "51", learning_rate: "0.000001", sampling: "100", step_size: "21",
      env_formula: "~ x001", biotic_df: "2" })) await fill(id, value);
    for (const id of ["do_anova", "do_internal", "do_assembly", "do_predict", "do_rsquared", "do_importance", "do_weights",
      "do_residuals", "do_plots", "se"]) await set(id, false);
    await change("fr");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await reveal(field("run"));
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("sjsdm_run_summary").textContent),
      undefined, { timeout: 180000 });
    const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
    assert(name);
    const file = relative => path.join(out, name, relative);
    const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json")));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    const code = [
      'x <- yaml::read_yaml(commandArgs(TRUE)[1]); d <- x$dnn_optimizer; c <- x$control;',
      'stopifnot(d$optimizer=="SGD",d$device=="cpu",c$scheduler==1,c$lr_reduce_factor==.51,c$early_stopping_training==2,!c$mixed);',
      'cat("matched")'
    ].join(" ");
    assert.equal(execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", code, file("used_config.yml")], { cwd: stage, encoding: "utf8" }).trim(), "matched");
    const transcript = fs.readFileSync(file("diagnostics/sjSDM_real_fit_stdout_stderr.txt"), "utf8");
    assert.match(transcript, /Early stopping\.\.\./u);
    assert.match(fs.readFileSync(file("report/sjSDM_report.html"), "utf8"), /sjSDM.{0,20}report/iu);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, errors, run: { name, locale: "fr", optimizer: "SGD", device: "cpu",
        scheduler: 1, lrReduceFactor: 0.51, earlyStoppingTriggered: true, englishReport: true } }, null, 2) + "\n");
    console.log("Verified five sjSDM scheduler and device controls in 15 locales and actual CPU early stopping.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
