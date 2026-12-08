const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-spatial-sampler-01.psv"));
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
    const controls = ["n_factors", "n_report", "n_neighbors", "NNGP"];
    const shared = [
      ["n_batch", "Number of MCMC batches per chain. Total iterations are n.batch * batch.length."],
      ["batch_length", "Iterations per MCMC batch. Total iterations are n.batch * batch.length."],
      ["n_burn", "Initial MCMC iterations discarded before collecting posterior draws."],
      ["n_thin", "Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing."],
      ["n_chains", "Number of MCMC chains to run. This is not the number of parallel workers."]
    ];
    const values = { n_factors: "2", n_report: "2", n_neighbors: "5", n_batch: "12", batch_length: "10",
      n_burn: "40", n_thin: "4", n_chains: "2" };
    for (const [key, value] of Object.entries(values)) {
      await field(key).fill(value);
      await field(key).press("Tab");
    }
    await field("NNGP").uncheck();
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      const pack = locale === "en" ? null : require("../www/studio-locale-" + locale + ".json");
      const expected = rows.map((row, j) => [controls[j], row[i]])
        .concat(shared.map(([key, text]) => [key, pack ? pack[text] : text]));
      assert(expected.every(([, text]) => text));
      await open("spOccupancy Workflow");
      for (const [key, text] of expected)
        await page.locator("#spocc_" + key + "-meaning").getByText(text, { exact: true }).waitFor();
      for (const [key, value] of Object.entries(values)) assert.equal(await field(key).inputValue(), value, key);
      assert(!await field("NNGP").isChecked());
      for (const [key, label] of Object.entries({ n_factors: "n.factors", n_report: "n.report", n_neighbors: "n.neighbors",
        n_batch: "n.batch", batch_length: "batch.length", n_burn: "n.burn", n_thin: "n.thin", n_chains: "n.chains" })) {
        const protectedLabels = page.locator("label[for='spocc_" + key + "_range'] [translate='no']");
        await protectedLabels.getByText(label, { exact: true }).waitFor();
      }
      checked.push({ locale, displayed: rows.length, sharedHelp: shared.length, protectedInputs: true });
    }
    await language("en");
    await open("spOccupancy Workflow");
    async function upload(key, name, data) {
      await field(key).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(data) });
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    const sites = Array.from({ length: 12 }, (_, i) => ["s" + (i + 1), i]);
    const csv = (header, row) => header + "\n" + sites.map(([id, i]) => [id, ...row(i)].join(",")).join("\n") + "\n";
    await upload("y_file", "y.csv", csv("site_id,rep1,rep2,rep3", i => [i % 3 === 0 ? 1 : 0, i % 4 === 0 ? 1 : 0, i % 5 === 0 ? 1 : 0]));
    await choose("lfMsPGOcc");
    const coordsMessage = "lfMsPGOcc requires coords.csv.";
    await field("check").click();
    await page.waitForFunction(msg => document.getElementById("spocc_check_messages")?.textContent.includes(msg), coordsMessage);
    await upload("coords_file", "coords.csv", csv("site_id,x,y", i => [500000 + (i % 4) * 120, 2000000 + Math.floor(i / 4) * 120]));
    await field("check").click();
    await page.waitForFunction(msg => !document.getElementById("spocc_check_messages")?.textContent.includes(msg), coordsMessage);
    await field("verbose").check();
    await field("real_fit").check();
    await language("de");
    const runs = [], out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const code of ["PGOcc", "spPGOcc"]) {
      await choose(code);
      const previous = new Set(names()), oldSummary = await field("run_summary").textContent();
      await field("run").click();
      await page.waitForFunction(oldSummary => {
        const text = document.getElementById("spocc_run_summary")?.textContent;
        return text !== oldSummary && /\.zip\s*$/u.test(text || "");
      }, oldSummary, { timeout: 100000 });
      const name = names().find(name => !previous.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
      assert(name);
      const read = relative => fs.readFileSync(path.join(out, name, relative), "utf8");
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      assert.match(read("tables/model_settings_used.csv"), new RegExp('"' + code + '",120,40,4,2', "u"));
      const log = read("diagnostics/spOccupancy_real_fit_stdout_stderr.txt");
      assert.match(log, code === "PGOcc" ? /Sampled:\s+\d+\s+of\s+120/u : /Batch:\s+\d+\s+of\s+12/u);
      assert.match(read("results/spOccupancy_summary.txt"), /Total Posterior Samples:\s+40/u);
      runs.push({ code, locale: "de", run: name, totalPerChain: 120, burnIn: 40, thin: 4, chains: 2,
        storedTotal: 40, reportUnit: code === "PGOcc" ? "iterations" : "batches" });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors,
      lfMsPGOccStudioCoordinateCheck: true }, null, 2) + "\n");
    console.log("Verified spatial and sampler settings in 15 locales and progress units in two native fits.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
