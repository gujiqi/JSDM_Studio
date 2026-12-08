const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const rows = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-jsdm-inverse-gamma-priors-01.psv"), "utf8")
  .trim().split(/\r?\n/u).filter(line => !line.startsWith("#")).map(line => line.split("|"));
assert(rows.length === 4 && rows.every(row => row.length === codes.length));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => window.studioNavigate("jSDM Workflow"));
    await page.evaluate(() => {
      const pane = document.querySelector('.tab-pane.active[data-value="jSDM Workflow"]');
      pane.querySelectorAll("details:not([open])").forEach(node => node.open = true);
      pane.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
    });
    const ids = ["jsdm_shape_Valpha", "jsdm_rate_Valpha", "jsdm_shape_V", "jsdm_rate_V"];
    const before = await Promise.all(ids.map(id => page.locator("#" + id).inputValue()));
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      for (const row of rows) await page.getByText(row[index], { exact: true }).waitFor();
      assert.deepEqual(await Promise.all(ids.map(id => page.locator("#" + id).inputValue())), before);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, sources: rows.map(row => row[0]), ids, before, errors }, null, 2) + "\n");
    console.log("jSDM inverse-Gamma priors verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
