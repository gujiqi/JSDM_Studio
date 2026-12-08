const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-sjsdm-metacommunity-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["do_internal", "internal_fractions", "do_assembly", "assembly_predictor"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(tab => studioNavigate(tab), tab);
      await page.locator('.tab-pane[data-value="' + tab + '"]').waitFor();
    };
    const reveal = async target => {
      if (await target.isVisible()) return;
      const accordion = target.locator("xpath=ancestor::*[contains(concat(' ',normalize-space(@class),' '),' accordion-item ')][1]");
      const button = accordion.locator(".accordion-button").first();
      if (await button.count() && await button.getAttribute("aria-expanded") === "false") await button.click();
      await target.waitFor();
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#sjsdm_" + id);
    const fill = async (id, value) => { await reveal(field(id)); await field(id).fill(value); await field(id).press("Tab"); };
    const set = async (id, value) => { await reveal(field(id)); await field(id).setChecked(value); };
    const select = async (id, code) => field(id).evaluate((el, code) => el.selectize.setValue(code), code);
    await change("en");
    await open("s-jSDM Workflow");
    const values = { assembly_predictor: "x001" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await set("do_internal", true);
    await set("do_assembly", true);
    await select("internal_fractions", "equal");
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("s-jSDM Workflow");
      await reveal(field("assembly_predictor"));
      const expected = controls.map((id, j) => ["sjsdm_" + id, messages[j][i]]);
      for (const [id, help] of expected) await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      assert(await field("do_internal").isChecked() && await field("do_assembly").isChecked());
      await page.waitForFunction(choices => {
        const el = document.getElementById("sjsdm_internal_fractions").selectize;
        return el.getValue() === "equal" && choices.every(([key, value]) => el.options[key]?.[el.settings.labelField] === value);
      }, ["proportional", "discard", "equal"].map((key, j) => [key, messages[4 + j][i]]));
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      await reveal(page.locator("#parameter_dictionary_table"));
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("sjsdm_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, tr.cells[3].textContent]));
        return expected.every(([id, help]) => byId.get(id) === help);
      }, { selector, expected });
      checked.push({ locale, displayed: messages.length, dictionary: true, protectedInputs: true, sharedFractionChoices: true });
    }
    await change("en");
    await open("s-jSDM Workflow");
    const rows = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const spatial = rows.map((line, i) => !i ? "site_id,sx,sy,extra" :
      [line.split(",")[0], i % 5 / 5, Math.floor(i / 5) / 5, 900 + i].join(",")).join("\n") + "\n";
    for (const [id, file] of [["Y_file", "Y.csv"], ["env_file", "XData.csv"], ["spatial_file", "spatial.csv"]]) {
      await reveal(page.locator("#sjsdm_" + id + "_progress").locator("xpath=.."));
      await field(id).setInputFiles(id === "spatial_file" ? { name: file, mimeType: "text/csv", buffer: Buffer.from(spatial) } : path.join(fixture, file));
      await page.locator("#sjsdm_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }
    for (const [id, value] of Object.entries({ iter: "11", sampling: "600", step_size: "21", env_formula: "~ x001",
      spatial_formula: "~ 0 + .", biotic_df: "2", anova_samples: "100", spatial_ev_k: "3" })) await fill(id, value);
    await select("spatial_model", "eigenvectors");
    await set("generate_spatial_ev", true);
    await set("do_anova", true);
    for (const id of ["do_predict", "do_rsquared", "do_importance", "do_weights",
      "do_residuals", "do_plots", "se"]) await set(id, false);
    await change("fr");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const runs = [];
    for (const predictor of ["x001", "missing_predictor"]) {
      await fill("assembly_predictor", predictor);
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await reveal(field("run"));
      await field("run").click();
      await page.waitForFunction(previous => {
        const line = document.getElementById("sjsdm_run_summary").textContent.split("\n").at(-1);
        return line !== previous && /\.zip\s*$/u.test(line);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json")));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      for (const f of ["internal_structure_species.csv", "internal_structure_sites.csv", "assembly_effects.csv"])
        assert(fs.statSync(file("internal_structure/" + f)).size > 0, f);
      const csv = fs.readFileSync(file("internal_structure/assembly_effects.csv"), "utf8");
      const config = fs.readFileSync(file("used_config.yml"), "utf8");
      assert.match(config, /^  internal_fractions: equal\s*$/mu);
      let pages = 0;
      if (predictor === "x001") {
        assert.match(csv, /"plotted","sites","env:x001"/u);
        const pdf = file("internal_structure/assembly_effects.pdf");
        pages = Number(/^Pages:\s+(\d+)/mu.exec(execFileSync("pdfinfo", [pdf], { encoding: "utf8" }))?.[1]);
        assert(pages > 0);
        const pdfText = execFileSync("pdftotext", [pdf, "-"], { encoding: "utf8" });
        for (const label of ["significant", "env", "spa", "codist"]) assert(pdfText.includes(label), label);
      } else {
        assert.match(csv, /"skipped".*missing_predictor/u);
        assert(!fs.existsSync(file("internal_structure/assembly_effects.pdf")));
        assert.match(fs.readFileSync(file("diagnostics/sjSDM_assembly_error.txt"), "utf8"), /missing_predictor/u);
      }
      assert.match(fs.readFileSync(file("report/sjSDM_report.html"), "utf8"), /sjSDM.{0,20}report/iu);
      runs.push({ name, locale: "fr", predictor, pages, englishReport: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, errors, runs }, null, 2) + "\n");
    console.log("Verified sjSDM metacommunity text in 15 locales, assembly PDF, and skipped predictor diagnostics.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
