const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-dnn-architecture-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["dnn_hidden", "activation", "dropout", "bias"];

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
    await fill("dnn_hidden", "4");
    await fill("dropout", "0.15");
    await set("bias", false);
    await select("activation", "tanh");
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      await reveal(field("dnn_hidden"));
      const expected = controls.map((id, j) => ["sjsdm_" + id, messages[j][i]]);
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      const options = await field("activation").evaluate(node => Object.keys(node.selectize.options)
        .map(code => [code, node.selectize.options[code][node.selectize.settings.labelField]]));
      assert.deepEqual(options, ["selu", "relu", "leakyrelu", "tanh", "sigmoid"].map(code => [code, code]));
      assert.equal(await field("activation").inputValue(), "tanh");
      assert.equal(await field("dnn_hidden").inputValue(), "4");
      assert.equal(await field("dropout").inputValue(), "0.15");
      assert(!await field("bias").isChecked());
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
    const upload = async (id, file) => {
      await reveal(page.locator("#sjsdm_" + id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(file);
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await upload("env_file", path.join(fixture, "XData.csv"));
    const original = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const spatial = original.map((line, i) => !i ? "site_id,sx,sy" :
      [line.split(",")[0], (i % 7) / 7, (i * 3 % 11) / 11].join(",")).join("\n") + "\n";
    await upload("spatial_file", { name: "spatial.csv", mimeType: "text/csv", buffer: Buffer.from(spatial) });
    for (const [id, value] of Object.entries({ iter: "11", sampling: "100", step_size: "21", env_formula: "~ x001",
      spatial_formula: "~ 0 + sx + sy", biotic_df: "2" })) await fill(id, value);
    await select("env_model", "DNN");
    await select("spatial_model", "DNN");
    for (const id of ["do_anova", "do_internal", "do_assembly", "do_predict", "do_rsquared", "do_importance",
      "do_residuals", "do_plots", "se"]) await set(id, false);
    await change("ar");
    await reveal(field("run"));
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("sjsdm_run_summary").textContent),
      undefined, { timeout: 180000 });
    const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
    assert(name);
    const file = relative => path.join(out, name, relative);
    const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json")));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    const code = [
      'a <- commandArgs(TRUE)[1]; f <- function(p) file.path(a,p);',
      'cfg <- yaml::read_yaml(f("used_config.yml")); d <- cfg$dnn_optimizer;',
      'stopifnot(cfg$model$env_model=="DNN",cfg$model$spatial_model=="DNN",d$hidden=="4",d$activation=="tanh",d$dropout==0.15,!d$bias);',
      'shapes <- function(x) { if(is.list(x)) return(unlist(lapply(x,shapes))); if(is.matrix(x)) return(paste(sort(dim(x)),collapse="x")); character() };',
      'e <- shapes(readRDS(f("weights/environment_dnn_coef_weights.rds"))); s <- shapes(readRDS(f("weights/spatial_dnn_coef_weights.rds")));',
      'stopifnot(all(c("2x4","4x4","3x4") %in% e), all(c("2x4","4x4","3x4") %in% s));',
      'cat(jsonlite::toJSON(list(environment=unname(e),spatial=unname(s))))'
    ].join(" ");
    const matrices = JSON.parse(execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", code, path.join(out, name)], { cwd: stage, encoding: "utf8" }));
    assert.match(fs.readFileSync(file("report/sjSDM_report.html"), "utf8"), /sjSDM.{0,20}report/iu);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, run: { name, locale: "ar", matrices, englishReport: true }, errors }, null, 2) + "\n");
    console.log("Verified sjSDM DNN descriptions in all 15 locales and fitted both DNN modules.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
