const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-outputs-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ acceptDownloads: true });
    const checked = [], errors = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#hmschpc_" + key);
    const pane = page.locator('.tab-pane[data-value="Hmsc-HPC Workflow"]');
    const waitContains = (id, text, timeout = 15000) => page.waitForFunction(
      ({id, text}) => document.getElementById("hmschpc_" + id)?.textContent.includes(text),
      {id, text}, {timeout});
    const language = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(l => document.documentElement.lang === l &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    };
    await language("en");
    await page.evaluate(() => studioNavigate("Hmsc-HPC Workflow"));
    await pane.waitFor();
    await pane.evaluate(async el => {
      for (let i = 0; i < 8; i++) {
        el.querySelectorAll("details:not([open])").forEach(node => node.open = true);
        el.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
        if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
        await new Promise(resolve => setTimeout(resolve, 100));
      }
    });
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      for (const row of rows.slice(0, 3)) await pane.getByText(row[i], {exact: true}).waitFor();
      await waitContains("activity", rows[3][i]);
      assert(await field("out_diagnostics").isChecked());
      checked.push({locale, displayed: 4});
    }
    await language("en");
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    };
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await upload("X_file", path.join(fixture, "XData.csv"));
    await upload("newdata_file", {name: "newdata.csv", mimeType: "text/csv", buffer: Buffer.from("site_id,x001\nnew_a,0.2\nnew_b,0.4\n")});
    for (const [id, value] of Object.entries({ samples:"12", transient:"10", thin:"1", chains:"2", XFormula:"~ x001" })) {
      await field(id).fill(value);
      await field(id).press("Tab");
    }
    await field("distribution").evaluate(el => el.selectize.setValue("probit"));
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    async function run() {
      const prev = new Set(names());
      await field("run").click();
      const end = Date.now() + 180000;
      while (Date.now() < end) {
        const candidate = names().filter(name => !prev.has(name)).map(name => path.join(out, name))
          .find(root => fs.existsSync(path.join(root, "diagnostics/engine_status.json")) &&
            fs.existsSync(path.join(root, "RUN_COMPLETE.txt")));
        if (candidate && (await field("activity").textContent()).replaceAll("\\", "/")
          .includes("Run files were written to " + candidate.replaceAll("\\", "/")))
          return candidate;
        await new Promise(resolve => setTimeout(resolve, 250));
      }
      throw new Error("Run did not complete: " + await field("run_summary").textContent());
    }
    await field("out_zip").uncheck();
    const on = await run();
    const read = (root, file) => fs.readFileSync(path.join(root, file), "utf8");
    const png = (root, file) => assert.equal(fs.readFileSync(path.join(root, file)).subarray(1, 4).toString(), "PNG");
    assert.equal(JSON.parse(read(on, "diagnostics/engine_status.json")).status, "fitted");
    for (const file of ["diagnostics/Beta_rhat.csv", "diagnostics/Beta_ess.csv",
      "predictions/training_predictions_long.csv", "predictions/newdata_predictions_long.csv"])
      assert(read(on, file).trim().split(/\r?\n/u).length > 1, file);
    assert.match(read(on, "predictions/newdata_predictions_long.csv"), /new_a/);
    png(on, "plots/Beta_heatmap.png");
    png(on, "plots/prediction_observed_vs_fitted.png");
    const [zip] = await Promise.all([page.waitForEvent("download"), field("download").click()]);
    assert.match(zip.suggestedFilename(), /\.zip$/u);
    assert.equal(await zip.failure(), null);
    const native = read(on, "diagnostics/HmscHPC_sample.log").replace(/\r\n?/g, "\n").trimEnd();
    assert(native.length > 100);
    await field("log").evaluate(el => { el.closest("details").open = true; });
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await waitContains("activity", rows[4][i]);
      await waitContains("log", native);
      assert.equal(await field("XFormula").inputValue(), "~ x001");
      assert(!(await field("out_zip").isChecked()));
      checked[i].displayed++;
    }
    await language("en");
    for (const key of ["out_predictions", "out_diagnostics", "out_plots"]) await field(key).uncheck();
    const off = await run();
    assert.equal(JSON.parse(read(off, "diagnostics/engine_status.json")).status, "fitted");
    for (const file of ["predictions/training_predictions_long.csv", "predictions/newdata_predictions_long.csv",
      "diagnostics/Beta_rhat.csv", "diagnostics/Beta_ess.csv", "plots/Beta_heatmap.png", "plots/prediction_observed_vs_fitted.png"])
      assert(!fs.existsSync(path.join(off, file)), file);
    assert.match(read(off, "diagnostics/HmscHPC_diagnostics_disabled.txt"), /Posterior diagnostics were disabled/);
    assert(read(off, "diagnostics/HmscHPC_sample.log").trim());
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, errors, enabledRun: on, disabledRun: off, downloadedZip: zip.suggestedFilename(),
      originalSamplerLogUnchangedAcrossLocales: true}, null, 2) + "\n");
    console.log("Verified Hmsc-HPC output switches, on-demand ZIP and original logs in 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
