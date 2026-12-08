const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report] = process.argv.slice(2);
assert(report && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-priority-three-workflows-01.psv");
const rows = source.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const alpha = [
  ["sjsdm_env_alpha", 0], ["sjsdm_spatial_alpha", 0.25], ["sjsdm_biotic_alpha", 1]
];
const help = [
  ["jsdm_out_resid", 2],
  ...alpha.map(([id]) => [id, 3]),
  ["gjam_composition_reference", 5]
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(tab => {
        studioNavigate(tab);
        const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
        pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
        pane.querySelectorAll("details").forEach(details => { details.open = true; });
      }, tab);
      return page.locator('.tab-pane[data-value="' + tab + '"]');
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    await change("en");
    await open("s-jSDM Workflow");
    for (const [id, value] of alpha) {
      await page.locator("#" + id).fill(String(value));
      await page.locator("#" + id).press("Tab");
    }
    await open("GJAM Workflow");
    const choice = "first column in each group";
    await page.locator("#gjam_composition_reference").evaluate((el, value) => el.selectize.setValue(value), choice);
    for (const [i, locale] of locales.entries()) {
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      assert(rows.every(row => (pack[row[0]] ?? row[0]) === row[i]));
      await change(locale);
      let pane = await open("jSDM Workflow");
      for (const j of [0, 1]) await pane.getByText(rows[j][i], { exact: true }).waitFor();
      await page.locator("#jsdm_out_resid-meaning").getByText(rows[2][i], { exact: true }).waitFor();
      await open("s-jSDM Workflow");
      for (const [id, value] of alpha) {
        await page.locator("#" + id + "-meaning").getByText(rows[3][i], { exact: true }).waitFor();
        await page.waitForFunction(({ id, value }) =>
          Shiny.shinyapp.$inputValues[id + ":shiny.number"] === value, { id, value });
        assert.equal(await page.locator("#" + id).inputValue(), String(value));
        assert.equal(await page.locator("#" + id + "_range").inputValue(), String(value));
      }
      pane = await open("GJAM Workflow");
      await pane.getByText(rows[4][i], { exact: true }).waitFor();
      await page.locator("#gjam_composition_reference-meaning").getByText(rows[5][i], { exact: true }).waitFor();
      await page.waitForFunction(choice => Shiny.shinyapp.$inputValues.gjam_composition_reference === choice, choice);
      assert.equal(await page.locator("#gjam_composition_reference").inputValue(), choice);
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      for (const [id, key] of help) {
        await page.locator("#parameter_dictionary_table .dataTables_filter input").fill(id);
        await page.waitForFunction(({ selector, id, expected }) =>
          [...document.querySelectorAll(selector + " tbody tr")].some(tr =>
            tr.cells[1]?.textContent === id && tr.cells[3]?.textContent === expected),
        { selector, id, expected: rows[key][i] });
      }
      checked.push({ locale, displayed: rows.length, verifiedControls: help.length, preservedAlpha: alpha.map(x => x[1]), choice });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, errors
    }, null, 2) + "\n");
    console.log("Verified six reviewed messages in jSDM, sjSDM and GJAM across 15 locales, including Guides and stable raw settings.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
