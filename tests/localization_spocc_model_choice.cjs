const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-model-choice-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const choiceMap = require("../www/studio-statistical-choices.json").spocc_model_type;
const codes = Object.keys(choiceMap);
assert.deepEqual(codes, ["PGOcc", "spPGOcc", "msPGOcc", "spMsPGOcc", "lfMsPGOcc", "intPGOcc", "svcPGOcc"]);
assert(rows.length === 11 && rows.every(row => row.length === locales.length));
assert.deepEqual(rows.slice(1, 8).map(row => row[0]), Object.values(choiceMap));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#spocc_" + key);
    async function language(locale) {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(l => document.documentElement.lang === l && Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    }
    async function open(tab) {
      const pane = page.locator('.tab-pane[data-value="' + tab + '"]');
      await page.evaluate(tab => studioNavigate(tab), tab);
      await pane.waitFor();
      await pane.evaluate(async el => {
        for (let i = 0; i < 8; i++) {
          el.querySelectorAll("details:not([open])").forEach(node => node.open = true);
          el.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
          if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
          await new Promise(resolve => setTimeout(resolve, 100));
        }
      });
    }
    await language("en");
    await open("spOccupancy Workflow");
    const choose = code => field("model_type").evaluate((el, value) => el.selectize.setValue(value), code);
    const inputs = { occ_formula: "~ elev", det_formula: "~ 1" };
    for (const [key, value] of Object.entries(inputs)) {
      await field(key).fill(value);
      await field(key).press("Tab");
    }
    assert.equal(await field("model_type").inputValue(), "PGOcc");
    await choose("spPGOcc");
    const keys = ["model_type", "occ_formula", "det_formula"];
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("spOccupancy Workflow");
      await page.locator("#spocc_model_type-label").getByText(rows[0][i], { exact: true }).waitFor();
      const labels = Object.fromEntries(codes.map((code, n) => [code, rows[n + 1][i] + " (" + code + ")"]));
      await page.waitForFunction(labels => {
        const menu = document.getElementById("spocc_model_type").selectize;
        return menu.getValue() === "spPGOcc" && Object.entries(labels).every(([code, label]) => menu.options[code]?.[menu.settings.labelField] === label);
      }, labels);
      const expected = keys.map((key, n) => ["spocc_" + key, rows[n + 8][i]]);
      for (const [id, text] of expected) await page.locator("#" + id + "-meaning").getByText(text, { exact: true }).waitFor();
      for (const [key, value] of Object.entries(inputs)) {
        assert.equal(await field(key).inputValue(), value);
        await page.locator("#spocc_" + key + '-label [translate="no"]').getByText(key.replace("_", "."), { exact: true }).waitFor();
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("spocc_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const values = new Map([...document.querySelectorAll(selector + " tbody tr")].filter(tr => tr.cells.length >= 4)
          .map(tr => [tr.cells[1].textContent, tr.cells[3].textContent]));
        return expected.every(([id, text]) => values.get(id) === text);
      }, { selector, expected });
      checked.push({ locale, displayed: rows.length, dictionary: true, preservedInputs: true });
    }
    await language("en");
    await open("spOccupancy Workflow");
    async function upload(key, name, data) {
      await field(key).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(data) });
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    await upload("y_file", "y.csv", "site_id,rep1,rep2\ns1,1,0\ns2,0,1\ns3,0,0\ns4,1,1\n");
    await upload("occ_file", "occ.covs.csv", "site_id,elev\ns1,10\ns2,20\ns3,30\ns4,40\n");
    await field("NNGP").uncheck();
    await field("check").click();
    const requiresCoords = "spPGOcc (?:is spatial and )?requires coords\\.csv";
    await page.waitForFunction(pattern => new RegExp(pattern, "u").test(document.getElementById("spocc_check_messages")?.textContent), requiresCoords);
    await upload("coords_file", "coords.csv", "site_id,x,y\ns1,500000,2000000\ns2,500100,2000300\ns3,500200,2000450\ns4,500350,2000610\n");
    await field("check").click();
    await page.waitForFunction(pattern => !new RegExp(pattern, "u").test(document.getElementById("spocc_check_messages")?.textContent), requiresCoords);
    await field("real_fit").uncheck();
    await language("ja");
    const out = path.join(stage, "output");
    const before = new Set(fs.existsSync(out) ? fs.readdirSync(out) : []);
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("spocc_run_summary")?.textContent || ""));
    const name = fs.readdirSync(out).find(name => !before.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
    assert(name);
    const read = relative => fs.readFileSync(path.join(out, name, relative), "utf8");
    const status = JSON.parse(read("diagnostics/engine_status.json"));
    assert.equal(status.status, "model_defined", JSON.stringify(status));
    const config = read("used_config.yml");
    assert.match(config, /^  model_type: spPGOcc\s*$/mu);
    assert.match(config, /^  occ\.formula: ~ elev\s*$/mu);
    assert.match(config, /^  det\.formula: ~ 1\s*$/mu);
    assert.match(read("reproducible_script/run_this_spOccupancy_analysis.R"), /Reproducibility scaffold refreshed/u);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, errors,
      exportOnly: { locale: "ja", engine: "spPGOcc", status: status.status, name, coordinateValidation: true } }, null, 2) + "\n");
    console.log("Verified seven spOccupancy choices, formulas and Guides in 15 locales, plus spatial validation and export.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
