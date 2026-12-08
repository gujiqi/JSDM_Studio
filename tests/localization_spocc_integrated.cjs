const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-integrated-01.psv"));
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
    await field("model_type").evaluate(el => el.selectize.setValue("intPGOcc"));
    async function upload(key, name, data) {
      await field(key).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(data) });
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    const sites = Array.from({ length: 24 }, (_, i) => ["s" + (i + 1), i]);
    const csv = (header, row) => header + "\n" + sites.map(([id, i]) => [id, ...row(i)].join(",")).join("\n") + "\n";
    await upload("y_file", "y.csv", csv("site_id,forest_rep1,forest_rep2,wet_rep1,wet_rep2",
      i => [i % 3 === 0 ? 1 : 0, i % 4 === 0 ? 1 : 0, i % 7 === 0 ? 1 : 0, i % 5 === 0 ? 1 : 0]));
    await field("check").click();
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("spOccupancy Workflow");
      await page.getByText(rows[0][i], { exact: true }).waitFor();
      await page.waitForFunction(text => document.getElementById("spocc_check_messages")?.textContent.split("\n").includes(text), rows[1][i]);
      const pack = locale === "en" ? {} : require("../www/studio-locale-" + locale + ".json");
      const multi = "For multi-species models, use a single species column listing the labels in y.csv. Species traits are not fitted by this workflow.";
      const integrated = "For intPGOcc, provide the source and prefix columns. Prefixes identify the visit columns in y.csv for each survey source; all sources share the same site rows.";
      await page.locator("#spocc_species_file-meaning").getByText(pack[multi] ?? multi, { exact: true }).waitFor();
      await page.locator("#spocc_integrated_file-meaning").getByText(pack[integrated] ?? integrated, { exact: true }).waitFor();
      assert.equal(await field("model_type").inputValue(), "intPGOcc");
      checked.push({ locale, displayed: rows.length, sharedHelp: 2, modelCodePreserved: true });
    }
    await language("en");
    await upload("integrated_file", "integrated_sources.csv", "source,prefix\nForest survey,forest\nWetland survey,wet\n");
    await field("check").click();
    await page.waitForFunction(text => !document.getElementById("spocc_check_messages")?.textContent.split("\n").includes(text), rows[1][0]);
    for (const [key, value] of Object.entries({ n_batch: "12", batch_length: "10", n_burn: "40", n_thin: "4", n_chains: "2" })) {
      await field(key).fill(value);
      await field(key).press("Tab");
    }
    await field("real_fit").check();
    await field("do_waic").check();
    await language("fi");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("spocc_run_summary")?.textContent || ""), null, { timeout: 100000 });
    const name = names().find(name => !before.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
    assert(name);
    const root = path.join(out, name);
    const read = relative => fs.readFileSync(path.join(root, relative), "utf8");
    const status = JSON.parse(read("diagnostics/engine_status.json"));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla", "-e",
      "setwd(commandArgs(TRUE)[1]); a <- readRDS('models/spOccupancy_call_args.rds'); stopifnot(length(a$data$y)==2L, all(vapply(a$det.formula,function(f) identical(deparse(f),'~1'),logical(1)))); w <- read.csv('model_assessment/waicOcc_results.csv'); s <- read.csv('standard/fit_metrics.csv'); stopifnot(identical(w$source_id,c('Forest survey','Wetland survey')), nrow(s)==6L, identical(s$source_id,rep(w$source_id,3L)), identical(s$metric,rep(c('elpd','pD','WAIC'),each=2L)), all(is.finite(s$value)), isTRUE(all.equal(s$value,unlist(w[c('elpd','pD','WAIC')],use.names=FALSE))))",
      root], { stdio: "pipe" });
    assert.match(read("report/spOccupancy_report.html"), /spOccupancy workflow report/u);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, errors,
      run: { locale: "fi", name, status: status.status, sources: ["Forest survey", "Wetland survey"], metrics: ["elpd","pD","WAIC"], englishResults: true } }, null, 2) + "\n");
    console.log("Verified integrated survey guidance in 15 locales and source-specific WAIC from a real intPGOcc fit.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
