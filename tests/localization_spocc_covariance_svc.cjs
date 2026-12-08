const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-covariance-svc-01.psv"));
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
    const choose = code => field("model_type").evaluate((el, value) => el.selectize.setValue(value), code);
    await choose("svcPGOcc");
    const fieldChoice = (id, code) => field(id).evaluate((el, value) => el.selectize.setValue(value), code);
    await fieldChoice("cov_model", "spherical");
    await fieldChoice("search_type", "brute");
    await field("NNGP").check();
    const values = { svc_cols: "elev", occ_formula: "~ elev", n_neighbors: "5", n_report: "2", accept_rate: "0.4",
      n_batch: "12", batch_length: "10", n_burn: "40", n_thin: "4", n_chains: "2" };
    const fill = async (key, value) => { await field(key).fill(value); await field(key).press("Tab"); };
    for (const [key, value] of Object.entries(values)) await fill(key, value);
    const controls = ["cov_model", "NNGP", "search_type", "svc_cols"];
    const choices = require("../www/studio-statistical-choices.json");
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("spOccupancy Workflow");
      for (const [j, key] of controls.entries())
        await page.locator("#spocc_" + key + "-meaning").getByText(rows[j][i], { exact: true }).waitFor();
      const pack = locale === "en" ? null : require("../www/studio-locale-" + locale + ".json");
      const targets = { cov_model: "spherical", search_type: "brute" };
      for (const [key, selected] of Object.entries(targets)) {
        const captions = Object.fromEntries(Object.entries(choices["spocc_" + key]).map(([code, source]) =>
          [code, (pack ? pack[source] : source) + " (" + code + ")"]));
        await page.waitForFunction(({ id, selected, captions }) => {
          const el = document.getElementById(id).selectize;
          return el.getValue() === selected && Object.entries(captions).every(([code, text]) => el.options[code]?.[el.settings.labelField] === text);
        }, { id: "spocc_" + key, selected, captions });
      }
      assert(await field("NNGP").isChecked());
      assert.equal(await field("model_type").inputValue(), "svcPGOcc");
      for (const [key, value] of Object.entries(values)) assert.equal(await field(key).inputValue(), value, key);
      const shared = "Target acceptance rate for adaptive Metropolis where relevant.";
      await page.locator("#spocc_accept_rate-meaning").getByText(pack?.[shared] ?? shared, { exact: true }).waitFor();
      checked.push({ locale, displayed: rows.length, covarianceOptions: 4, searchOptions: 2, protectedInputs: true });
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
    await upload("coords_file", "coords.csv", csv("site_id,x,y", i => [500000 + (i % 6) * 120, 2000000 + Math.floor(i / 6) * 120]));
    await upload("occ_file", "occ.covs.csv", csv("site_id,elev", i => [Math.cos(i)]));
    await field("verbose").check();
    await field("real_fit").check();
    await language("fr");
    const runs = [], out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const column of ["elev", "2"]) {
      await fill("svc_cols", column);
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
      const saved = path.join(root, "models/spOccupancy_call_args.rds");
      execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla", "-e",
        "a <- readRDS(commandArgs(TRUE)[1]); stopifnot(identical(as.integer(a$svc.cols), 2L), identical(a$cov.model, 'spherical'), identical(a$search.type, 'brute'), isTRUE(a$NNGP), a$n.neighbors == 5, a$accept.rate == .4, !('det.covs' %in% names(a$data)), identical(deparse(a$det.formula), '~1'))",
        saved], { stdio: "pipe" });
      assert.match(read("diagnostics/spOccupancy_real_fit_stdout_stderr.txt"), /Number of spatially.varying coefficients:\s+1/u);
      assert.match(read("results/spOccupancy_summary.txt"), /Total Posterior Samples:\s+40/u);
      runs.push({ input: column, locale: "fr", run: name, nativeColumn: 2, search: "brute", covariance: "spherical",
        NNGP: true, neighbors: 5, acceptRate: 0.4, englishResults: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified 15 locales and two native svcPGOcc runs with equivalent column selectors.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
