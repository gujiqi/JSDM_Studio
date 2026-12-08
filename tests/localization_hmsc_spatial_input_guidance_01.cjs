const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
const codes = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const row = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmsc-spatial-input-guidance-01.psv"), "utf8")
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
    await page.evaluate(() => window.studioNavigate("Hmsc Workflow"));
    await page.locator(".tab-pane.active details").evaluateAll(nodes => nodes.forEach(node => node.open = true));
    for (const [index, code] of codes.entries()) {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(value => document.documentElement.lang === value &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === value, code);
      await page.getByText(row[index], { exact: true }).waitFor();
      for (const token of ["Full", "NNGP", "GPP", "newcoords.csv", "newdata.csv"])
        assert(row[index].includes(token), `${code}: missing identifier ${token}`);
      checked.push(code);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, source: row[0], errors }, null, 2) + "\n");
    console.log("Hmsc spatial guidance verified in", checked.length, "locales.");
  } finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
