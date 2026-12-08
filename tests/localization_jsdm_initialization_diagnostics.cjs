const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-jsdm-initialization-diagnostics-01.psv");
const rows = source.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const starts = [["beta_start", 0.25], ["gamma_start", 0.5], ["lambda_start", 0], ["W_start", 0.1], ["alpha_start", 0.15]];
const recorded = [
  ["plot_associations", "plot_associations"], ["diag_beta", "beta"], ["diag_lambda", "lambda"], ["diag_W", "W"],
  ["diag_alpha", "alpha"], ["diag_Valpha", "V_alpha"], ["diag_V", "V"], ["diag_deviance", "Deviance"], ["coda_summary", "coda"]
];
const fields = [
  ...starts.map(([id], i) => ["jsdm_" + id, id, i + 1]),
  ["jsdm_plot_residual_cor", "plot_residual_cor", 7],
  ...recorded.map(([id, code]) => ["jsdm_" + id, code, 8])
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
      const field = page.locator("#" + id);
      await field.fill(String(value));
      await field.press("Tab");
    };
    await change("en");
    await open("jSDM Workflow");
    for (const [id, value] of starts) await fill("jsdm_" + id, value);
    await page.locator("#jsdm_diag_beta").uncheck();
    for (const [i, locale] of locales.entries()) {
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      assert(rows.every(row => (pack[row[0]] ?? row[0]) === row[i]));
      await change(locale);
      const pane = await open("jSDM Workflow");
      for (const j of [0, 6, 9]) await pane.getByText(rows[j][i], { exact: true }).waitFor();
      for (const [id, code, key] of fields) {
        const form = page.locator('[data-studio-control="' + id + '"]');
        assert.equal(await form.locator(".studio-setting-label [data-studio-no-i18n]").textContent(), code);
        await page.locator("#" + id + "-meaning").getByText(rows[key][i], { exact: true }).waitFor();
      }
      assert(!(await page.locator("#jsdm_diag_beta").isChecked()));
      for (const [id, value] of starts) {
        assert.equal(await page.locator("#jsdm_" + id).inputValue(), String(value));
        await page.waitForFunction(({ id, value }) => Shiny.shinyapp.$inputValues["jsdm_" + id + ":shiny.number"] === value,
          { id, value });
      }
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        assert(await page.evaluate(ids => ids.every(id => {
          const r = document.getElementById(id + "-meaning").getBoundingClientRect();
          return r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1;
        }), fields.map(f => f[0])), locale + " " + width);
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("jsdm_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      const expected = fields.map(([id, code, key]) => [id, code, rows[key][i]]);
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, [tr.cells[2].textContent, tr.cells[3].textContent]]));
        return expected.every(([id, code, help]) => byId.get(id)?.[0] === code && byId.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: rows.length, controls: expected.length, dictionary: true, widths: [390, 1180] });
    }

    await change("en");
    await open("jSDM Workflow");
    for (const [id, filename] of [["jsdm_Y_file", "Y.csv"], ["jsdm_X_file", "XData.csv"]]) {
      await page.locator("#" + id).setInputFiles(path.join(fixture, filename));
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    await fill("jsdm_site_formula", "~ x001");
    await page.locator("#jsdm_model_type").evaluate(el => el.selectize.setValue("binomial_probit"));
    await page.locator("#jsdm_site_effect").evaluate(el => el.selectize.setValue("none"));
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [locale, latent, residual, plotted] of [["vi", 1, true, false], ["ar", 2, true, true], ["ja", 2, false, false]]) {
      await change(locale);
      await fill("jsdm_n_latent", latent);
      await page.locator("#jsdm_out_resid").setChecked(residual);
      const old = new Set(names()), last = (await page.locator("#jsdm_run_summary").textContent()).split("\n").at(-1);
      await page.locator("#jsdm_run").click();
      await page.waitForFunction(last => {
        const next = document.getElementById("jsdm_run_summary")?.textContent.split("\n").at(-1);
        return next !== last && /\.zip\s*$/u.test(next);
      }, last, { timeout: 180000 });
      const name = names().find(n => !old.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const dir = path.join(out, name), file = relative => path.join(dir, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const spec = file("models/jsdm_model_spec.rds");
      const r = [
        'a <- commandArgs(TRUE); m <- readRDS(a[1]); k <- as.integer(a[2]);',
        'stopifnot(length(m$beta_start)>0, all(m$beta_start==0.25), all(m$W_start==0.1), nrow(m$lambda_start)==k, all(diag(m$lambda_start)==1));',
        'cat("Starting values confirmed")'
      ].join(" ");
      const state = execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla", "-e", r, spec, String(latent)],
        { cwd: stage, encoding: "utf8" });
      assert.match(state, /Starting values confirmed/u);
      const plot = file("plots/residual_cor.pdf");
      assert.equal(fs.existsSync(plot), plotted, JSON.stringify(status));
      if (plotted) assert.match(execFileSync("pdfinfo", [plot], { encoding: "utf8" }), /^Pages:\s+[1-9]/mu);
      const cfg = fs.readFileSync(file("used_config.yml"), "utf8");
      assert.match(cfg, /(?:^|\n)  diag_beta: (?:no|false)\b/iu);
      runs.push({ locale, latent, residual, plotted, name, startingValues: state.trim() });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(source).digest("hex"), sourceMessages: rows.map(row => row[0]), checked, runs, errors
    }, null, 2) + "\n");
    console.log("Verified jSDM initialization and diagnostic preferences in 15 locales and three actual fit branches.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
