"use strict";

const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
assert(url && report && new URL(url).hostname === "127.0.0.1");
const rows = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-project-design-warnings-01.psv"), "utf8")
  .split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
assert(rows.length === 3 && rows.every(row => row.length === locales.length));
const scenarios = [
  { goal: "BACI disturbance impact", row: 0 },
  { goal: "Zero-heavy abundance or median-zero response matrix", row: 1 },
  { goal: "Composition or proportional response data", row: 2 },
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1280, height: 900 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => window.studioNavigate("Project"));
    await page.locator('.tab-pane.active[data-value="Project"]').waitFor();
    for (const scenario of scenarios) {
      await page.selectOption("#studio-language", "en");
      await page.waitForFunction(() => document.documentElement.lang === "en");
      await page.locator("#project_response_structure").evaluate(select => select.selectize.setValue("single response type"));
      await page.locator("#question_template").evaluate((select, goal) => select.selectize.setValue(goal), scenario.goal);
      await page.locator("#project_recommendation_summary").getByText(rows[scenario.row][0], { exact: true }).waitFor();
      for (const [index, locale] of locales.entries()) {
        await page.selectOption("#studio-language", locale);
        await page.waitForFunction(code => document.documentElement.lang === code &&
          Shiny.shinyapp.$inputValues.studio_ui_locale === code, locale);
        await page.locator("#project_recommendation_summary").getByText(rows[scenario.row][index], { exact: true }).waitFor();
        assert.equal(await page.locator("#question_template").inputValue(), scenario.goal);
        checked.push({ goal: scenario.goal, locale });
      }
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, sources: rows.map(row => row[0]), errors }, null, 2) + "\n");
    console.log(`Verified ${scenarios.length} Project warning branches in ${locales.length} locales.`);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
