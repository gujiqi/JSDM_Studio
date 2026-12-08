const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const rows = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-priority-spatial-prose-05.psv"), "utf8")
  .trim().split(/\r?\n/u).filter(line => !line.startsWith("#")).map(line => line.split("|"));
assert(rows.length === 2 && rows.every(row => row.length === codes.length));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => window.studioNavigate("s-jSDM Workflow"));
    await page.evaluate(async () => {
      const pane = document.querySelector('.tab-pane.active[data-value="s-jSDM Workflow"]');
      for (let i = 0; i < 8; i++) {
        pane.querySelectorAll("details:not([open])").forEach(node => node.open = true);
        pane.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
        if (!pane.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
        await new Promise(resolve => setTimeout(resolve, 100));
      }
    });
    const originalFormula = await page.locator("#sjsdm_spatial_formula").inputValue();
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      const pane = page.locator('.tab-pane.active[data-value="s-jSDM Workflow"]');
      await pane.getByText(rows[0][index], { exact: true }).waitFor();
      await page.locator("#sjsdm_spatial_formula-meaning").getByText(rows[1][index], { exact: true }).waitFor();
      assert.equal(await page.locator("#sjsdm_spatial_formula").inputValue(), originalFormula);
      for (const identifier of ["spatial.csv", "generateSpatialEV", "~ 0 + ."])
        assert(rows[0][index].includes(identifier), code + ": " + identifier);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, sources: rows.map(row => row[0]), errors }, null, 2) + "\n");
    console.log("sjSDM spatial guidance verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
