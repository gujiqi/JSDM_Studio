const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const rows = bytes => bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const source = read("i18n/reviewed-gjam-observation-prediction-01.psv");
const messages = rows(source);
const recorded = rows(read("i18n/reviewed-jsdm-initialization-diagnostics-01.psv"))[8];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = [
  ["PREDICTX", 0, "PREDICTX"], ["typeNames_text", 1, "typeNames"],
  ["FCgroups", 2, "FCgroups"], ["CCgroups", 2, "CCgroups"], ["trimY", 3, "gjamTrimY"],
  ["censor_values", 4], ["censor_intervals", 5], ["do_predict", 6, "gjamPredict"],
  ["inverse_prediction", 7, "inverse_prediction"], ["missingX", -1, "missingX"], ["missingY", -1, "missingY"],
  ["out_prediction", -1, "save_prediction"], ["out_missing", -1, "save_missing"], ["out_report", -1]
];
const raw = { typeNames_text: "PA", FCgroups: "0,1,1", CCgroups: "1,0,1", censor_values: "0,5", censor_intervals: "-Inf,0.5;5,Inf" };

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [], runs = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(btn => btn.click());
      pane.querySelectorAll("details").forEach(d => { d.open = true; });
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#gjam_" + id);
    const fill = async (id, value) => { await field(id).fill(value); await field(id).press("Tab"); };
    const set = (id, value) => field(id).setChecked(value);
    await change("en");
    await open("GJAM Workflow");
    for (const [id, value] of Object.entries(raw)) await fill(id, value);
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("GJAM Workflow");
      const expected = controls.map(([id, key, label]) => ["gjam_" + id, (key < 0 ? recorded : messages[key])[i], label]);
      for (const [id, help, label] of expected) {
        await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
        if (label) assert.equal(await page.locator("#" + id)
          .evaluate(el => Array.from(el.labels, label => label.textContent.trim()).join(" ")), label);
      }
      for (const [id, value] of Object.entries(raw)) assert.equal(await field(id).inputValue(), value);
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("gjam_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, [tr.cells[3].textContent, tr.cells[2].textContent]]));
        return expected.every(([id, help, label]) => byId.get(id)?.[0] === help && (!label || byId.get(id)?.[1] === label));
      }, { selector, expected });
      checked.push({ locale, displayed: new Set(controls.map(([, key]) => key).filter(key => key >= 0)).size,
        controls: expected.length, stableValues: true, dictionary: true });
    }
    await change("en");
    await open("GJAM Workflow");
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await upload("X_file", path.join(fixture, "XData.csv"));
    await fill("FCgroups", "");
    await fill("CCgroups", "");
    await fill("formula", "~ x001");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["out_plots", "do_sensitivity", "out_prediction", "out_report"]) await set(id, false);
    await set("do_predict", true);
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const rscript = (command, ...args) => execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", command, ...args], { cwd: stage, encoding: "utf8" }).trim();
    const run = async () => {
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("gjam_run_summary")?.textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      assert.match(fs.readFileSync(file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
      return { name, file };
    };
    for (const [locale, mode] of [["fr", "training"], ["zh-CN", "newdata"]]) {
      if (mode === "newdata") await upload("newdata_file", path.join(fixture, "newdata.csv"));
      const inverse = mode === "training";
      await change(locale);
      await set("PREDICTX", inverse);
      await set("inverse_prediction", !inverse);
      const { name, file } = await run();
      const manifest = file("predictions/gjamPredict_newdata_manifest.csv");
      assert.equal(fs.existsSync(manifest), !inverse);
      if (!inverse) assert.match(fs.readFileSync(manifest, "utf8"), /"saved","newdata",""/u);
      for (const f of ["gjamPredict.rds", "gjam_prediction_from_fit.rds"])
        assert(fs.statSync(file("predictions/" + f)).size > 0, f);
      const configured = rscript('a <- readRDS(commandArgs(TRUE)[1]); stopifnot(all(a$typeNames == "PA")); cat(a$PREDICTX)',
        file("models/gjam_modelList.rds"));
      assert.equal(configured, inverse ? "TRUE" : "FALSE");
      const inverseMeanExport = fs.existsSync(file("predictions/xpredMu.csv"));
      assert.equal(inverseMeanExport, inverse);
      runs.push({ locale, mode, name, inverse, inverseMeanExport, englishReport: true });
      await change("en");
    }
    const base = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const synthetic = base.map((line, i) => {
      if (!i) return line;
      const fields = line.split(",");
      fields[2] = [0, 0.8, 1.5, 2.2, 3, 3.7, 4.5, 5][(i - 1) % 8];
      return fields.join(",");
    }).join("\n") + "\n";
    await upload("Y_file", { name: "Y.csv", mimeType: "text/csv", buffer: Buffer.from(synthetic) });
    await fill("typeNames_text", "PA,CON,PA");
    await fill("censor_columns", "sp00002");
    await set("USE_CENSOR", true);
    await set("trimY", true);
    await set("do_predict", false);
    await change("fi");
    const { name, file } = await run();
    const result = rscript([
      'a <- commandArgs(TRUE); m <- readRDS(a[1]);',
      'stopifnot(identical(as.character(m$typeNames), c("PA","CON","PA")), !is.null(m$censor));',
      'expected <- gjam::gjamCensorY(values=c(0,5), intervals=matrix(c(-Inf,0.5,5,Inf),2),',
      'y=as.matrix(read.csv(a[2],row.names=1)["sp00002"]),type="CON",whichcol=1);',
      'stopifnot(isTRUE(all.equal(m$censor,expected$censor))); cat("matched")'
    ].join(" "), file("models/gjam_modelList.rds"), file("data/Y.csv"));
    assert.equal(result, "matched");
    runs.push({ locale: "fi", mode: "continuous-censoring", name, nativeCensorObjectMatched: true, englishReport: true });
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, runs, errors
    }, null, 2) + "\n");
    console.log("Verified GJAM observation/prediction controls in 15 locales and three fitted runs.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
