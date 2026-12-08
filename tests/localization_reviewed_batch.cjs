const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, source, tab, report, idsArgument = ""] = process.argv.slice(2);
if (!url || !source || !tab || !report) {
  console.error("Usage: node localization_reviewed_batch.cjs URL PSV TAB REPORT [comma-separated input IDs]");
  process.exit(2);
}
const codes = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const rows = fs.readFileSync(path.resolve(source), "utf8").trim().split(/\r?\n/u)
  .filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
assert(rows.length > 0 && rows.every(row => row.length === codes.length), "Invalid locale columns");
const ids = idsArgument ? idsArgument.split(",").filter(Boolean) : [];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(name => window.studioNavigate(name), tab);
    await page.waitForFunction(name => document.querySelector('.tab-pane.active')?.dataset.value === name, tab);
    const pane = page.locator(".tab-pane.active");
    await pane.evaluate(async node => {
      for (let i = 0; i < 8; i++) {
        node.querySelectorAll("details:not([open])").forEach(item => item.open = true);
        node.querySelectorAll(".accordion-button.collapsed").forEach(item => item.click());
        if (!node.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
        await new Promise(resolve => setTimeout(resolve, 100));
      }
    });
    const before = await Promise.all(ids.map(id => page.locator("#" + id).inputValue()));
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      for (const row of rows) await pane.getByText(row[index], { exact: true }).first().waitFor();
      assert.deepEqual(await Promise.all(ids.map(id => page.locator("#" + id).inputValue())), before,
        `${code}: input value changed`);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      checked, source: path.resolve(source), tab, phrases: rows.map(row => row[0]), ids, before, errors
    }, null, 2) + "\n");
    console.log(`Verified ${rows.length} phrases in ${checked.length} locales on ${tab}.`);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
