const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-spocc-run-output-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [];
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
    const packs = locales.map(locale => locale === "en" ? {} : require("../www/studio-locale-" + locale + ".json"));
    const controls = ["out_zip", "out_report"];
    const checked = [];
    const originalLog = field("log");
    const openOriginal = () => originalLog.locator("xpath=ancestor::details[1]").evaluate(el => el.open = true);
    const warning = () => page.locator('.tab-pane.active .warn');
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("spOccupancy Workflow");
      await page.getByRole("heading", { name: rows[0][i], exact: true }).waitFor();
      await field("activity").getByText(rows[1][i], { exact: true }).waitFor();
      for (const [j, id] of controls.entries())
        await page.locator("#spocc_" + id + "-meaning").getByText(rows[j + 3][i], { exact: true }).waitFor();
      await warning().getByText(rows[5][i], { exact: true }).waitFor();
      checked.push({ locale, displayed: 5, originalDiagnosticsInvariant: true });
    }
    const runs = [], out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    async function run(status, archived = true) {
      const previous = new Set(names()), oldSummary = await field("run_summary").textContent();
      await field("run").click();
      await page.waitForFunction(({ oldSummary, archived }) => {
        const text = document.getElementById("spocc_run_summary")?.textContent || "";
        return text !== oldSummary && (!archived || /\.zip\s*$/u.test(text));
      }, { oldSummary, archived }, { timeout: 100000 });
      const name = names().find(name => !previous.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
      assert(name, "run directory");
      const root = path.join(out, name);
      const read = relative => fs.readFileSync(path.join(root, relative), "utf8");
      const actual = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(actual.status, status, JSON.stringify(actual));
      runs.push({ name, status, archived });
      return { name, root, read };
    }
    const invalid = await run("check_failed");
    assert.match(invalid.read("diagnostics/spOccupancy_error.txt"), /did not pass validation/u);
    assert.match(invalid.read("diagnostics/data_check_messages.csv"), /y\.csv is required/u);
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      const key = "Data check failed. Diagnostics were written to {folder}.";
      const template = packs[i][key] ?? key;
      const [prefix] = template.split("{folder}");
      await page.waitForFunction(prefix => document.getElementById("spocc_activity")?.textContent.includes(prefix), prefix);
      assert((await field("activity").textContent()).includes(invalid.name));
      const localizedStatus = packs[i]["status:check_failed"] ?? "check_failed";
      await page.waitForFunction(state => document.getElementById("spocc_run_summary").textContent.includes(state), localizedStatus);
    }
    await language("en");
    await open("spOccupancy Workflow");
    async function upload(key, name, data) {
      await field(key).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(data) });
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    const sites = Array.from({ length: 24 }, (_, i) => ["s" + (i + 1), i]);
    const csv = (header, row) => header + "\n" + sites.map(([id, i]) => [id, ...row(i)].join(",")).join("\n") + "\n";
    await upload("y_file", "y.csv", csv("site_id,rep1,rep2,rep3", i => [i % 3 === 0 ? 1 : 0, i % 4 === 0 ? 1 : 0, i % 5 === 0 ? 1 : 0]));
    await upload("coords_file", "coords.csv", csv("site_id,x,y", i => [500000 + (i % 6) * 120, 2000000 + Math.floor(i / 6) * 120]));
    for (const [id, value] of Object.entries({ n_batch: "12", batch_length: "10", n_burn: "40", n_thin: "4", n_chains: "2", n_neighbors: "5" })) {
      await field(id).fill(value);
      await field(id).press("Tab");
    }
    await field("verbose").check();
    await field("real_fit").check();
    await field("out_report").uncheck();
    await field("out_zip").uncheck();
    await language("fr");
    const fitted = await run("fitted", false);
    assert(!fs.existsSync(path.join(fitted.root, "report/spOccupancy_report.html")));
    assert(!fs.existsSync(fitted.root + ".zip"));
    const [download] = await Promise.all([page.waitForEvent("download"), field("download").click()]);
    assert.equal(await download.failure(), null);
    assert(fs.statSync(fitted.root + ".zip").size > 0);
    const raw = fitted.read("diagnostics/spOccupancy_real_fit_stdout_stderr.txt").trimEnd().replace(/\r\n/g, "\n");
    await openOriginal();
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await page.waitForFunction(text => document.getElementById("spocc_activity")?.textContent.includes(text), rows[2][i]);
      assert.equal((await originalLog.textContent()).trimEnd().replace(/\r\n/g, "\n"), raw);
      checked[i].displayed++;
    }
    await field("out_zip").check();
    await field("out_report").check();
    await language("zh-CN");
    const reported = await run("fitted");
    assert.match(reported.read("report/spOccupancy_report.html"), /spOccupancy workflow report/u);
    assert.match(reported.read("tables/spOccupancy_result_workflow_map.csv"), /New-site latent occupancy predictions/u);
    await field("model_type").evaluate(el => el.selectize.setValue("svcPGOcc"));
    await field("NNGP").uncheck();
    const failed = await run("fit_failed");
    assert(fs.existsSync(path.join(failed.root, "RUN_FAILED.txt")));
    const failureKey = "Fitting failed. Open the original diagnostic log or download the diagnostic files.";
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      const msg = packs[i][failureKey] ?? failureKey;
      await page.waitForFunction(msg => document.getElementById("spocc_run_summary")?.textContent.includes(msg), msg);
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors,
      reportDisabledAndOnDemandZip: true, validationAndFitFailuresLocalized: true }, null, 2) + "\n");
    console.log("Verified spOccupancy run output and failures in 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
