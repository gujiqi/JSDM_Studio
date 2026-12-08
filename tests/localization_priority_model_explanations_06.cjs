const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const rows = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-priority-model-explanations-06.psv"), "utf8")
  .trim().split(/\r?\n/u).filter(line => !line.startsWith("#")).map(line => line.split("|"));
assert(rows.length === 3 && rows.every(row => row.length === codes.length));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async name => {
      await page.evaluate(name => window.studioNavigate(name), name);
      await page.evaluate(async name => {
        const pane = document.querySelector('.tab-pane.active[data-value="' + name + '"]');
        for (let i = 0; i < 8; i++) {
          pane.querySelectorAll("details:not([open])").forEach(node => node.open = true);
          pane.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
          if (!pane.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
          await new Promise(resolve => setTimeout(resolve, 100));
        }
      }, name);
      return page.locator('.tab-pane.active[data-value="' + name + '"]');
    };
    const boral = await open("boral Workflow");
    const before = {
      formula: await page.locator("#boral_formula_X").inputValue(),
      latent: await page.locator("#boral_num_lv").inputValue(),
      family: await page.locator("#boral_family").inputValue()
    };
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      await page.locator("#boral_formula_X-meaning").getByText(rows[1][index], { exact: true }).waitFor();
      await page.locator("#boral_num_lv-meaning").getByText(rows[2][index], { exact: true }).waitFor();
      assert.deepEqual({
        formula: await page.locator("#boral_formula_X").inputValue(),
        latent: await page.locator("#boral_num_lv").inputValue(),
        family: await page.locator("#boral_family").inputValue()
      }, before);
      const hmsc = await open("Hmsc Workflow");
      await hmsc.getByText(rows[0][index], { exact: true }).waitFor();
      await open("boral Workflow");
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, sources: rows.map(row => row[0]), before, errors }, null, 2) + "\n");
    console.log("Hmsc and boral explanations verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
