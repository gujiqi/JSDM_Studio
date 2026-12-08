const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-overview-runtime-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#hmschpc_" + key);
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
    await open("Hmsc-HPC Workflow");
    const python = await field("python").inputValue(), source = await field("python_source").inputValue();
    assert(fs.existsSync(python) && fs.statSync(source).isDirectory(), [python, source].join("\n"));
    const sets = ["random_mode", "random_slope_formula", "python", "python_source"];
    const fill = async (id, value) => { await field(id).fill(value); await field(id).press("Tab"); };
    const choice = (id, code) => field(id).evaluate((el, value) => el.selectize.setValue(value), code);
    await fill("random_slope_formula", "~ elevation");
    await fill("python", "");
    await field("check").click();
    const blankKey = "Python executable must not be empty.";
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("Hmsc-HPC Workflow");
      await page.locator(".studio-workflow-requirement").filter({ hasText: rows[0][i] }).waitFor();
      await page.locator(".studio-workflow-notes").getByText(rows[1][i], { exact: true }).waitFor();
      for (const [j, id] of sets.entries()) await page.locator("#hmschpc_" + id + "-meaning").getByText(rows[j + 2][i], { exact: true }).waitFor();
      const pack = locale === "en" ? {} : require("../www/studio-locale-" + locale + ".json");
      await page.waitForFunction(text => document.getElementById("hmschpc_check_messages")?.textContent.split("\n").includes(text), pack[blankKey] ?? blankKey);
      assert.equal(await field("random_slope_formula").inputValue(), "~ elevation");
      assert.equal(await field("python").inputValue(), "");
      assert.equal(await field("python_source").inputValue(), source);
      checked.push({ locale, displayed: rows.length, emptyPythonValidation: true, protectedInputs: true });
    }
    await language("en");
    async function upload(key, name, data) {
      await field(key).setInputFiles(data ? { name, mimeType: "text/csv", buffer: Buffer.from(data) } : path.join(fixture, name));
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    await upload("Y_file", "Y.csv");
    await upload("X_file", "XData.csv");
    const sites = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u).slice(1).map(row => row.split(",")[0]);
    await upload("study_file", "studyDesign.csv", "site_id,plot,elevation\n" +
      sites.map((id, i) => [id, "plot_" + Math.floor(i / 4), Math.sin(i)].join(",")).join("\n") + "\n");
    await fill("python", python);
    await fill("XFormula", "~ x001");
    await choice("distribution", "probit");
    await choice("random_mode", "random_slope_iid");
    for (const [id, value] of Object.entries({ samples: "8", transient: "10", thin: "1", chains: "1" })) await fill(id, value);
    const guard = "Hmsc-HPC random-slope native sampling is currently guarded. Set Run sampler = FALSE to compile this branch only.";
    await field("check").click();
    await page.waitForFunction(text => document.getElementById("hmschpc_check_messages")?.textContent.includes(text), guard);
    await field("run_sampler").uncheck();
    await field("check").click();
    await page.waitForFunction(text => !document.getElementById("hmschpc_check_messages")?.textContent.includes(text), guard);
    await field("out_plots").uncheck();
    await language("fi");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const runs = [];
    for (const sampled of [false, true]) {
      if (sampled) {
        await choice("random_mode", "none");
        await field("run_sampler").check();
      }
      const before = new Set(names()), previous = await field("run_summary").textContent();
      await field("run").click();
      await page.waitForFunction(previous => {
        const text = document.getElementById("hmschpc_run_summary")?.textContent || "";
        return text !== previous && /\.zip\s*$/u.test(text);
      }, previous, { timeout: 180000 });
      const name = names().find(name => !before.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, sampled ? "fitted" : "model_defined", JSON.stringify(status));
      for (const f of ["models/compiled_model/init.json", "diagnostics/HmscHPC_validate_init.log"])
        assert(fs.statSync(file(f)).size > 0, f);
      assert.equal(fs.existsSync(file("samples/posterior.h5")), sampled);
      assert(fs.existsSync(file(sampled ? "RUN_COMPLETE.txt" : "RUN_MODEL_DEFINED.txt")));
      runs.push({ locale: "fi", sampled, name, status: status.status, posterior: sampled });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified Hmsc-HPC guidance in 15 locales, random-slope preparation, and native CPU fitting.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
