const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-assessment-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#spocc_" + key);
    async function language(locale) {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(l => document.documentElement.lang === l && Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    }
    async function open(tab) {
      const pane = page.locator('.tab-pane[data-value="' + tab + '"]');
      await page.evaluate(tab => studioNavigate(tab), tab);
      await pane.waitFor();
      await pane.evaluate(async el => {
        for (let i = 0; i < 8; i++) {
          el.querySelectorAll("details:not([open])").forEach(node => node.open = true);
          el.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
          if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
          await new Promise(resolve => setTimeout(resolve, 100));
        }
      });
    }
    await language("en");
    await open("spOccupancy Workflow");
    const controls = ["do_ppc", "do_predict", "save_model", "save_samples"];
    const labels = ["do_ppc", "do_predict", "save_samples"];
    for (const key of [...controls, "do_waic"]) assert(await field(key).isChecked(), key);
    await field("save_samples").uncheck();
    const fill = async (key, value) => { await field(key).fill(value); await field(key).press("Tab"); };
    await fill("occ_formula", "~ elev");
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("spOccupancy Workflow");
      for (const [j, key] of labels.entries())
        await page.locator("label:has(#spocc_" + key + ")").getByText(rows[j][i], { exact: true }).waitFor();
      for (const [j, key] of controls.entries())
        await page.locator("#spocc_" + key + "-meaning").getByText(rows[j + 3][i], { exact: true }).waitFor();
      const waic = "Compute WAIC where the fitted function supports it. WAIC is not a held-out prediction score.";
      const pack = locale === "en" ? null : require("../www/studio-locale-" + locale + ".json");
      await page.locator("#spocc_do_waic-meaning").getByText(pack?.[waic] ?? waic, { exact: true }).waitFor();
      for (const key of [...controls, "do_waic"]) assert.equal(await field(key).isChecked(), key !== "save_samples");
      assert.equal(await field("occ_formula").inputValue(), "~ elev");
      checked.push({ locale, displayed: rows.length, waicHelp: true, preservedInputs: true });
    }
    await language("en");
    await open("spOccupancy Workflow");
    async function upload(key, name, data) {
      await field(key).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(data) });
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    const sites = Array.from({ length: 24 }, (_, i) => ["s" + (i + 1), i]);
    const csv = (header, row) => header + "\n" + sites.map(([id, i]) => [id, ...row(i)].join(",")).join("\n") + "\n";
    await upload("y_file", "y.csv", csv("site_id,rep1,rep2,rep3", i => [i % 3 === 0 ? 1 : 0, i % 4 === 0 ? 1 : 0, i % 5 === 0 ? 1 : 0]));
    await upload("occ_file", "occ.covs.csv", csv("site_id,elev", i => [Math.cos(i)]));
    await upload("newdata_file", "newdata.csv", "site_id,elev\nnew_a,0.4\nnew_b,-0.5\n");
    for (const [key, value] of Object.entries({ n_batch: "12", batch_length: "10", n_burn: "40", n_thin: "4", n_chains: "2" }))
      await fill(key, value);
    await field("real_fit").check();
    await language("es");
    const runs = [], out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const enabled of [true, false]) {
      for (const key of [...controls, "do_waic"]) await field(key).setChecked(enabled);
      const previous = new Set(names()), oldSummary = await field("run_summary").textContent();
      await field("run").click();
      await page.waitForFunction(oldSummary => {
        const text = document.getElementById("spocc_run_summary")?.textContent;
        return text !== oldSummary && /\.zip\s*$/u.test(text || "");
      }, oldSummary, { timeout: 100000 });
      const name = names().find(name => !previous.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
      assert(name);
      const root = path.join(out, name);
      const read = relative => fs.readFileSync(path.join(root, relative), "utf8");
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const products = ["model_assessment/ppcOcc.rds", "model_assessment/ppc_fit_y.csv", "model_assessment/ppc_fit_y_rep.csv",
        "model_assessment/waicOcc_results.csv", "predictions/spOccupancy_predict.rds",
        "models/spOccupancy_model.rds", "samples/beta.samples.rds"];
      for (const file of products) assert.equal(fs.existsSync(path.join(root, file)), enabled, file);
      if (enabled) {
        execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla", "-e",
          "setwd(commandArgs(TRUE)[1]); b <- readRDS('model_assessment/ppcOcc.rds'); stopifnot(length(b$fit.y)==40L, length(b$fit.y.rep)==40L, all(is.finite(b$fit.y)), all(is.finite(b$fit.y.rep))); p <- readRDS('predictions/spOccupancy_predict.rds'); stopifnot(identical(dim(p$psi.0.samples), c(40L,2L)), all(p$psi.0.samples>=0 & p$psi.0.samples<=1), is.null(p$p.0.samples)); w <- read.csv('model_assessment/waicOcc_results.csv'); s <- read.csv('standard/fit_metrics.csv'); stopifnot(setequal(w$name,c('elpd','pD','WAIC')), identical(s$metric,w$name), isTRUE(all.equal(s$value,w$value)))",
          root], { stdio: "pipe" });
      } else {
        assert.match(read("standard/fit_metrics.csv"), /"fit_available".*"waic skipped"/u);
      }
      assert.match(read("report/spOccupancy_report.html"), /spOccupancy workflow report/u);
      runs.push({ enabled, locale: "es", name, posteriorPredictiveDraws: enabled ? 40 : 0,
        predictedNewSites: enabled ? 2 : 0, englishResults: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified spOccupancy assessment labels and help in 15 locales, plus enabled and disabled output contracts.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
