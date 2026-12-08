const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-spatial-anova-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["generate_spatial_ev", "spatial_ev_k", "spatial_ev_threshold", "include_space_in_anova", "anova_samples"];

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
    const values = { spatial_ev_k: "3", spatial_ev_threshold: "0.2", anova_samples: "100" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await set("generate_spatial_ev", true);
    await set("include_space_in_anova", false);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      await reveal(field("spatial_ev_k"));
      const expected = controls.map((id, j) => ["sjsdm_" + id, messages[j][i]]);
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      assert(await field("generate_spatial_ev").isChecked());
      assert(!await field("include_space_in_anova").isChecked());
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
    const rows = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const spatial = rows.map((line, i) => !i ? "site_id,sx,sy,extra" :
      [line.split(",")[0], i % 5 / 5, Math.floor(i / 5) / 5, 900 + i].join(",")).join("\n") + "\n";
    for (const [id, file] of [["Y_file", "Y.csv"], ["env_file", "XData.csv"], ["spatial_file", "spatial.csv"]]) {
      await reveal(page.locator("#sjsdm_" + id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(id === "spatial_file" ? { name: file, mimeType: "text/csv", buffer: Buffer.from(spatial) } : path.join(fixture, file));
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    for (const [id, value] of Object.entries({ iter: "11", sampling: "600", step_size: "21", env_formula: "~ x001",
      spatial_formula: "~ 0 + .", biotic_df: "2" })) await fill(id, value);
    await select("spatial_model", "eigenvectors");
    await set("do_anova", true);
    for (const id of ["do_internal", "do_assembly", "do_predict", "do_rsquared", "do_importance", "do_weights",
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
      'p <- commandArgs(TRUE)[1]; f <- function(x) file.path(p,x); x <- yaml::read_yaml(f("used_config.yml")); z <- x$spatial_anova_metacommunity;',
      'stopifnot(x$model$spatial_model=="eigenvectors",x$model$sampling==600,z$generateSpatialEV,z$spatial_ev_k==3,',
      'z$spatial_ev_threshold==.2,!z$include_space_in_anova,z$do_anova,z$anova_samples==100);',
      'sp <- read.csv(f("tables/coef_spatial.csv"),row.names=1); an <- read.csv(f("anova/sjSDM_anova_summary.csv"),row.names=1);',
      'stopifnot(identical(dim(sp),c(3L,3L)),nrow(an)>3,any(grepl("spatial|space|(^|[^a-z])sp([^a-z]|$)",rownames(an),ignore.case=TRUE)));',
      'cat("matched")'
    ].join(" ");
    assert.equal(execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", code, path.join(out, name)], { cwd: stage, encoding: "utf8" }).trim(), "matched");
    assert.match(fs.readFileSync(file("anova/space_fraction_note.txt"), "utf8"), /fitted spatial fraction is still reported/u);
    assert(fs.statSync(file("anova/sjSDM_anova.rds")).size > 0);
    assert.match(fs.readFileSync(file("report/sjSDM_report.html"), "utf8"), /sjSDM.{0,20}report/iu);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, errors, run: { name, locale: "fr", device: "cpu", spatialEigenvectors: 3,
        filteringThreshold: 0.2, likelihoodSamples: 600, anovaSamples: 100, fittedSpatialFractionRetained: true, englishReport: true } }, null, 2) + "\n");
    console.log("Verified five sjSDM spatial and ANOVA controls in 15 locales and a real eigenvector fit.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
