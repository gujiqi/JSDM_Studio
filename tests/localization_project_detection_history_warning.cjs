"use strict";

const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
assert(url && report && new URL(url).hostname === "127.0.0.1");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-project-detection-history-warning-01.psv"), "utf8")
  .split(/\r?\n/u).find(line => line && !line.startsWith("#")).split("|");
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
assert.equal(catalog.length, locales.length);

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const checked = [], errors = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1280, height: 900 } });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.selectOption("#studio-language", "en");
    await page.waitForFunction(() => document.documentElement.lang === "en" &&
      Shiny.shinyapp.$inputValues.studio_ui_locale === "en");
    await page.evaluate(() => window.studioNavigate("Project"));
    await page.locator('.tab-pane.active[data-value="Project"]').waitFor();
    const goal = "Detection probability and false absence";
    await page.locator("#project_response_structure").evaluate(select => select.selectize.setValue("single response type"));
    await page.locator("#question_template").evaluate((select, value) => select.selectize.setValue(value), goal);
    try {
      await page.locator("#project_recommendation_summary").getByText(catalog[0], { exact: true }).waitFor();
    } catch (error) {
      throw new Error(`${error.message}\nCurrent summary: ${await page.locator("#project_recommendation_summary").innerText()}\nSelected: ${await page.locator("#question_template").inputValue()}`);
    }
    for (const [index, locale] of locales.entries()) {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === code, locale);
      await page.locator("#project_recommendation_summary").getByText(catalog[index], { exact: true }).waitFor();
      assert.equal(await page.locator("#question_template").inputValue(), goal);
      assert.equal(await page.locator("#project_response_structure").inputValue(), "single response type");
      checked.push(locale);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ checked, goal, structure: "single response type", source: catalog[0], errors }, null, 2) + "\n");
    console.log(`Verified Project detection-history warning in ${checked.length} locales.`);
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
