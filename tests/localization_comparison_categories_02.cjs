const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const rows = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-comparison-categories-02.psv"), "utf8")
  .trim().split(/\r?\n/u).filter(line => !line.startsWith("#")).map(line => line.split("|"));
assert.equal(rows.length, 16);
assert(rows.every(row => row.length === codes.length));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => window.studioNavigate("Engine Guide"));
    await page.locator(".tab-pane.active details").evaluate(node => node.open = true);
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      const table = page.locator("#comparison_meaning_table");
      await table.getByText(rows[0][index], { exact: true }).waitFor();
      const contents = await table.innerText();
      for (const row of rows) assert(contents.includes(row[index]), `${code}: missing ${row[0]}`);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, labels: rows.map(row => row[0]), errors }, null, 2) + "\n");
    console.log("Comparison meaning table verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
