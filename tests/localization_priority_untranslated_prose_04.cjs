const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const row = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-priority-untranslated-prose-04.psv"), "utf8")
  .trim().split(/\r?\n/u).find(line => !line.startsWith("#")).split("|");
assert.equal(row.length, codes.length);

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => window.studioNavigate("jSDM Workflow"));
    await page.evaluate(async () => {
      const pane = document.querySelector('.tab-pane.active[data-value="jSDM Workflow"]');
      for (let i = 0; i < 8; i++) {
        pane.querySelectorAll("details:not([open])").forEach(node => node.open = true);
        pane.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
        if (!pane.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
        await new Promise(resolve => setTimeout(resolve, 100));
      }
    });
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      await page.locator("#jsdm_allow_traits-meaning").getByText(row[index], { exact: true }).waitFor();
      const text = await page.locator("#jsdm_allow_traits-meaning").innerText();
      for (const name of ["trait_data", "jSDM", "gamma", "beta"]) assert(text.includes(name), code + ": " + name);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, source: row[0], errors }, null, 2) + "\n");
    console.log("jSDM trait explanation verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
