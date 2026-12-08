const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture, mode] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
assert(!mode || ["--remaining", "--output"].includes(mode));
const remaining = mode === "--remaining";
const outputs = mode === "--output";
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read(outputs ? "i18n/reviewed-boral-output-01.psv" :
  remaining ? "i18n/reviewed-boral-diagnostics-02.psv" : "i18n/reviewed-boral-diagnostics-01.psv");
const rows = source.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const fields = outputs ? ["model", "jags", "tables", "plots", "report", "zip"].map(suffix => ["boral_out_" + suffix, null]) : remaining ? [
  ["boral_do_ranefsplot", "ranefsplot"],
  ["boral_do_coefsplot", "coefsplot"],
  ["boral_do_env_cor", "get.enviro.cor"],
  ["boral_do_resid_cor", "get.residual.cor"],
  ["boral_do_varpart", "calc.varpart"]
] : [
  ["boral_do_summary", "summary.boral"],
  ["boral_do_residual_plot", null],
  ["boral_do_lvsplot", "lvsplot"],
  ["boral_ind_spp", "ind.spp"],
  ["boral_do_predict", "predict.boral"],
  ["boral_do_fitted", "fitted.boral"],
  ["boral_do_tidy", "tidyboral"]
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const checked = [], errors = [], runs = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => { details.open = true; });
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const fill = async (id, value) => {
      const input = page.locator("#" + id);
      await input.fill(value);
      await input.press("Tab");
    };
    const set = (id, value) => page.locator("#" + id).setChecked(value);
    await change("en");
    await open("boral Workflow");
    if (remaining) {
      for (const id of ["boral_do_ranefsplot", "boral_do_varpart"]) {
        assert(!await page.locator("#" + id).isChecked());
        await set(id, true);
      }
    } else if (outputs) {
      for (const [id] of fields) {
        assert(await page.locator("#" + id).isChecked());
        await set(id, false);
      }
    } else await fill("boral_ind_spp", "1");
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("boral Workflow");
      const t = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      assert(rows.every(row => (t[row[0]] ?? row[0]) === row[i]));
      if (!remaining) await page.locator('.tab-pane[data-value="boral Workflow"] .accordion-button')
        .getByText(rows[0][i], { exact: true }).waitFor();
      if (outputs) {
        for (const line of [rows[1][i], rows.at(-1)[i]]) {
          await page.locator('.tab-pane[data-value="boral Workflow"]').getByText(line, { exact: true }).waitFor();
        }
      }
      const expected = [];
      for (const [j, [id, code]] of fields.entries()) {
        const row = page.locator('[data-studio-control="' + id + '"]');
        const help = rows[j + (outputs ? 8 : remaining ? 0 : 2)][i];
        const label = outputs ? rows[j + 2][i] : code ?? rows[1][i];
        const title = row.locator(".studio-setting-label");
        await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
        assert.equal((await title.textContent()).trim(), label);
        if (code) assert.equal(await title.locator("[data-studio-no-i18n]").textContent(), code);
        if (id === "boral_ind_spp") assert.equal(await page.locator("#" + id).inputValue(), "1");
        else assert.equal(await page.locator("#" + id).isChecked(), !outputs);
        expected.push([id, label, help]);
      }
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        assert(await page.evaluate(ids => ids.every(id => {
          const row = document.querySelector('[data-studio-control="' + id + '"]');
          return [row.querySelector(".studio-setting-label"), document.getElementById(id + "-meaning")]
            .map(el => el.getBoundingClientRect()).every(r => r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1);
        }), fields.map(f => f[0])), locale + " at " + width);
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("boral_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expected.every(([id, label, help]) => byId.get(id)?.[0] === label && byId.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: rows.length, widths: [390, 1180], dictionary: true });
    }
    const upload = async (id, filename) => {
      await page.locator("#" + id).setInputFiles(typeof filename === "string" ? path.join(fixture, filename) : filename);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await change("en");
    await open("boral Workflow");
    await upload("boral_Y_file", "Y.csv");
    await upload("boral_X_file", "XData.csv");
    await page.locator("#boral_family").evaluate(el => el.selectize.setValue("binomial"));
    for (const [id, value] of [
      ["boral_formula_X", "~ x001"], ["boral_n_burnin", "1000"], ["boral_n_iteration", "2100"], ["boral_n_thin", "5"]
    ]) await fill(id, value);
    const out = path.join(stage, "output");
    const run = async (locale, expectedStatus = "fitted", automaticZip = true) => {
      await change(locale);
      const old = new Set(fs.existsSync(out) ? fs.readdirSync(out) : []);
      const summary = page.locator("#boral_run_summary");
      const previous = await summary.textContent();
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const statusLabel = (pack.Status ?? "Status") + ": " + (pack["status:" + expectedStatus] ?? expectedStatus);
      await page.locator("#boral_run").click();
      await page.waitForFunction(({ previous, statusLabel, automaticZip }) => {
        const contents = document.getElementById("boral_run_summary")?.textContent;
        return contents !== previous && contents?.startsWith(statusLabel + "\n") &&
          (!automaticZip || /\.zip\s*$/u.test(contents));
      }, { previous, statusLabel, automaticZip }, { timeout: 180000 });
      const name = fs.readdirSync(out).find(n => !old.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const dir = path.join(out, name);
      const file = relative => path.join(dir, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, expectedStatus, JSON.stringify(status));
      const html = expectedStatus === "check_failed" ? null : fs.readFileSync(file("report/boral_report.html"));
      if (html) assert.match(html.toString("utf8"), /<title>boral report<\/title>/u);
      runs.push({ locale, name, status: status.status, ...(html ? { reportSha256: sha(html) } : {}) });
      return file;
    };
    const requireFile = file => assert(fs.statSync(file).size > 0, file);
    const requireNone = file => assert(!fs.existsSync(file), "Unexpected " + file);
    const pdf = file => {
      const info = execFileSync("pdfinfo", [file], { encoding: "utf8" });
      assert.match(info, /^Pages:\s+[1-9]\d*/mu);
    };
    if (outputs) {
      await set("boral_do_fit", false);
      await fill("boral_model_name", "custom_boral_model.txt");
      const modelOnly = await run("vi", "model_defined", false);
      for (const file of [
        "jags/custom_boral_model.txt", "used_config.yml", "inputs/Y.csv", "inputs/XData.csv",
        "tables/boral_result_workflow_map.csv", "reproducible_script/run_this_boral_analysis.R"
      ]) requireFile(modelOnly(file));
      for (const file of ["models/boral_model.rds", "jags/jagsboralmodel.txt", "tables/summary_boral.txt"]) requireNone(modelOnly(file));
      const firstZip = path.join(out, runs.at(-1).name + ".zip");
      requireNone(firstZip);
      const event = page.waitForEvent("download");
      await page.locator("#boral_download").click();
      const download = await event;
      assert.equal(sha(fs.readFileSync(await download.path())), sha(fs.readFileSync(firstZip)));
      runs.at(-1).case = "model definition with on-demand ZIP and English tables and report";
      runs.at(-1).zipSha256 = sha(fs.readFileSync(firstZip));
      await set("boral_out_jags", true);
      const copied = await run("ja", "model_defined", false);
      assert.deepEqual(fs.readFileSync(copied("jags/jagsboralmodel.txt")), fs.readFileSync(copied("jags/custom_boral_model.txt")));
      runs.at(-1).case = "standard filename copy without changing original JAGS script";
      await change("en");
      await upload("boral_Y_file", { name: "Y.csv", mimeType: "text/csv", buffer: Buffer.from("species\ninvalid\n") });
      const failed = await run("ar", "check_failed");
      requireFile(failed("diagnostics/data_check_messages.csv"));
      const diagnosticZip = path.join(out, runs.at(-1).name + ".zip");
      requireFile(diagnosticZip);
      runs.at(-1).case = "failed data check archives diagnostics with automatic ZIP off";
    } else if (remaining) {
      const n = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u).length - 1;
      const groups = "plot_group\n" + Array.from({ length: n }, (_, i) => "group_" + (i % 4)).join("\n") + "\n";
      await upload("boral_ranefids_file", { name: "ranef.ids.csv", mimeType: "text/csv", buffer: Buffer.from(groups) });
      await set("boral_use_ranef", true);
      const enabled = await run("ar");
      for (const file of ["plots/ranefsplot.pdf", "plots/coefsplot.pdf"]) pdf(enabled(file));
      const labels = execFileSync("pdftotext", [enabled("plots/ranefsplot.pdf"), "-"], { encoding: "utf8" });
      for (const marker of ["sp00001", "sp00002", "sp00003", "plot_group"]) assert(labels.includes(marker), marker);
      for (const file of ["tables/enviro_cor.csv", "tables/residual_cor.csv", "tables/varpart.csv"]) requireFile(enabled(file));
      const partition = fs.readFileSync(enabled("tables/varpart.csv"), "utf8");
      for (const term of ["varpart.X", "varpart.lv", "varpart.ranef"]) assert(partition.includes(term), term);
      assert.equal(fs.readFileSync(enabled("inputs/ranef.ids.csv"), "utf8"), groups);
      runs.at(-1).case = "all five outputs enabled";
      runs.at(-1).randomInterceptPlotSha256 = sha(fs.readFileSync(enabled("plots/ranefsplot.pdf")));
      await fill("boral_num_lv", "0");
      await set("boral_out_plots", false);
      await set("boral_do_env_cor", false);
      await set("boral_do_varpart", false);
      const limited = await run("vi");
      for (const file of [
        "plots/ranefsplot.pdf", "plots/coefsplot.pdf", "tables/enviro_cor.csv", "tables/residual_cor.csv", "tables/varpart.csv"
      ]) requireNone(limited(file));
      const manifest = fs.readFileSync(limited("tables/residual_cor_manifest.csv"), "utf8");
      assert.match(manifest, /not_available_without_latent_variables/u);
      requireFile(limited("random_effects/ranef.coefs.median.rds"));
      runs.at(-1).case = "latent variables omitted and selected diagnostic exports disabled";
    } else {
    const inSample = await run("vi");
    for (const file of ["tables/summary_boral.txt", "predictions/fitted_values.csv", "predictions/predictions.csv"])
      requireFile(inSample(file));
    for (const file of ["plots/residual_diagnostics.pdf", "ordination/lvsplot.pdf"]) pdf(inSample(file));
    const residual = execFileSync("pdftotext", [inSample("plots/residual_diagnostics.pdf"), "-"], { encoding: "utf8" });
    assert.match(residual, /Dunn[-\u2212]Smyth residuals/u);
    const config = fs.readFileSync(inSample("used_config.yml"), "utf8");
    assert.match(config, /ind\.spp:\s+['"]?1['"]?\s*$/mu);
    const replay = fs.readFileSync(inSample("reproducible_script/run_this_boral_analysis.R"), "utf8");
    assert.match(replay, /boral::lvsplot\(fit\)/u);
    runs.at(-1).case = "conditional predictions and exported plots";
    await change("en");
    await upload("boral_newdata_file", "newdata.csv");
    const skipped = await run("ar");
    const reason = fs.readFileSync(skipped("predictions/prediction_manifest.csv"), "utf8");
    assert.match(reason, /skipped_boral_newdata_prediction_requires_no_latent_or_random_effect_terms/u);
    requireNone(skipped("predictions/predictions.csv"));
    runs.at(-1).case = "newdata skipped because latent variables are present";
    await fill("boral_num_lv", "0");
    await set("boral_do_summary", false);
    await set("boral_out_plots", false);
    const newSites = await run("ja");
    requireFile(newSites("predictions/predictions.csv"));
    requireFile(newSites("tables/hpd_intervals.rds"));
    for (const file of ["tables/summary_boral.txt", "plots/residual_diagnostics.pdf", "ordination/lvsplot.pdf"])
      requireNone(newSites(file));
    runs.at(-1).case = "new-site predictions and independent HPD export with summary and plots disabled";
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: rows.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified boral controls in 15 locales and " + runs.length + " real run branches.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
