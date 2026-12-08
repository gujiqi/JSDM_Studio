const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const [url, directory] = process.argv.slice(2);
assert(directory && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const catalog = name => {
  const bytes = read("i18n/reviewed-" + name + ".psv");
  const rows = bytes.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
  return { name, rows, sha256: crypto.createHash("sha256").update(bytes).digest("hex"), checked: [] };
};
const shared = catalog("shared-replay-controls-01");
const boral = catalog("boral-model-settings-01");
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const statistical = JSON.parse(read("www/studio-statistical-choices.json"));
const codes = { boral_family: "binomial", boral_lv_type: "powered.exponential", boral_row_eff: "fixed", boral_model_mode: "pure latent-variable ordination" };
const workflows = [["jSDM Workflow", "jsdm"], ["GJAM Workflow", "gjam"], ["spOccupancy Workflow", "spocc"], ["s-jSDM Workflow", "sjsdm"]];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => { details.open = true; });
    }, tab);
    const change = async (locale) => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    await change("en");
    await open("boral Workflow");
    for (const [id, code] of Object.entries(codes))
      await page.locator("#" + id).evaluate((el, code) => el.selectize.setValue(code), code);
    const xind = page.locator("#boral_X_ind");
    await xind.fill("1,0,0,1,1,1");
    await xind.press("Tab");
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const t = key => pack[key] ?? key;
      const checks = [];
      for (const [tab, engine] of workflows) {
        await open(tab);
        for (const [suffix, row] of [["out_config", shared.rows[0]], ["out_copy_inputs", shared.rows[1]]]) {
          if (engine === "spocc" && suffix === "out_copy_inputs") continue;
          assert.equal(t(row[0]), row[i]);
          const id = engine + "_" + suffix;
          await page.locator("#" + id + "-meaning").getByText(row[i], { exact: true }).waitFor();
          checks.push(id);
        }
      }
      assert.equal(checks.length, 7);
      shared.checked.push({ locale, displayed: 2, fields: checks });
      await open("boral Workflow");
      const ids = ["boral_model_mode", "boral_family_text", "boral_X_ind"];
      for (const [j, id] of ids.entries()) {
        const row = boral.rows[j];
        assert.equal(t(row[0]), row[i]);
        await page.locator("#" + id + "-meaning").getByText(row[i], { exact: true }).waitFor();
      }
      assert.equal(await xind.inputValue(), "1,0,0,1,1,1");
      assert.equal(await page.locator('[data-studio-control="boral_X_ind"] .studio-setting-label [data-studio-no-i18n]').textContent(), "X.ind");
      const optionCounts = {};
      for (const [id, code] of Object.entries(codes)) {
        const terms = Object.entries(statistical[id]).map(([value, term]) =>
          [value, t(term) + (/\s/u.test(value) ? "" : " (" + value + ")")]);
        await page.waitForFunction(({ id, code, terms }) => {
          const control = document.getElementById(id).selectize;
          return control.getValue() === code && Shiny.shinyapp.$inputValues[id] === code &&
            Object.keys(control.options).length === terms.length &&
            terms.every(([key, label]) => control.options[key]?.[control.settings.labelField] === label);
        }, { id, code, terms });
        optionCounts[id] = terms.length;
      }
      boral.checked.push({ locale, displayed: 3, optionCounts });
    }
    assert.deepEqual(errors, []);
    for (const batch of [shared, boral]) fs.writeFileSync(path.join(directory, batch.name + ".json"), JSON.stringify({
      sha256: batch.sha256, sourceMessages: batch.rows.map(row => row[0]), checked: batch.checked, errors
    }, null, 2) + "\n");
    console.log("Verified shared help in four workflows and all 26 boral menu labels in 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
