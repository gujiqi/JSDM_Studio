const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-workflow-readiness-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const engines = { jsdm: "jSDM", gjam: "GJAM", spocc: "spOccupancy" };
assert(rows.length === 4 && rows.every(row => row.length === locales.length));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [], runs = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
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
      return pane;
    }
    await language("en");
    for (const [key, engine] of Object.entries(engines)) {
      await open(engine + " Workflow");
      const control = page.locator("#" + key + "_real_fit");
      assert(await control.isChecked());
      await control.uncheck();
    }
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      for (const [key, engine] of Object.entries(engines)) {
        const pane = await open(engine + " Workflow");
        await pane.locator("label:has(#" + key + "_real_fit)").getByText(rows[0][i], { exact: true }).waitFor();
        await pane.locator("#" + key + "_real_fit-meaning").getByText(rows[1][i], { exact: true }).waitFor();
        assert(!await pane.locator("#" + key + "_real_fit").isChecked());
      }
      await (await open("Hmsc-HPC Workflow")).locator(".studio-workflow-notes").getByText(rows[2][i], { exact: true }).waitFor();
      await (await open("s-jSDM Workflow")).locator(".warn").getByText(rows[3][i], { exact: true }).waitFor();
      checked.push({ locale, displayed: rows.length, visibleAssertions: 8, preservedFitSettings: true });
    }
    async function upload(id, source) {
      await page.locator("#" + id).setInputFiles(source);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [key, engine] of Object.entries(engines)) {
      await language("en");
      await open(engine + " Workflow");
      if (key === "spocc") {
        await upload("spocc_y_file", { name: "y.csv", mimeType: "text/csv", buffer: Buffer.from("site_id,rep1,rep2\ns1,1,0\ns2,0,1\ns3,0,0\ns4,1,1\n") });
      } else {
        await upload(key + "_Y_file", path.join(fixture, "Y.csv"));
        await upload(key + "_X_file", path.join(fixture, "XData.csv"));
      }
      if (key === "gjam") {
        await page.locator("#gjam_formula").fill("~ x001");
        await page.locator("#gjam_typeNames_text").fill("PA");
        await page.locator("#gjam_typeNames_text").press("Tab");
      }
      await language("fi");
      const previous = new Set(names());
      await page.locator("#" + key + "_run").click();
      await page.waitForFunction(key => /\.zip\s*$/u.test(document.getElementById(key + "_run_summary")?.textContent || ""), key,
        { timeout: 120000 });
      const name = names().find(n => !previous.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name, engine);
      const run = path.join(out, name);
      const status = JSON.parse(fs.readFileSync(path.join(run, "diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "model_defined", JSON.stringify(status));
      const script = "reproducible_script/run_this_" + engine + "_analysis.R";
      assert(fs.statSync(path.join(run, script)).size > 0);
      assert(!fs.existsSync(path.join(run, "RUN_FITTED.txt")));
      assert(fs.statSync(run + ".zip").size > 0);
      runs.push({ engine, locale: "fi", status: status.status, script, directory: name });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified five workflow pages in 15 locales and three real export-only runs.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
