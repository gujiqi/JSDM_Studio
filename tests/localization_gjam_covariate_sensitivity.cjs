const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture, previousFit] = process.argv.slice(2);
assert(report && stage && fixture && previousFit && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-gjam-covariate-sensitivity-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = [
  ["notStandard", "notStandard"], ["USE_EFFORT"], ["do_sensitivity", "gjamSensitivity"],
  ["do_ordination", "gjamOrdination"], ["do_conditional", "gjamConditionalParameters"], ["do_iie", "gjamIIE"]
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const checked = [], errors = [];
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
    const enabled = ["USE_EFFORT", "do_sensitivity", "do_ordination", "do_conditional", "do_iie"];
    await change("en");
    await open("GJAM Workflow");
    await fill("notStandard", "x001");
    for (const id of enabled) await field(id).check();
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("GJAM Workflow");
      const expected = controls.map(([id, label], j) => ["gjam_" + id, messages[j + 1][i], label]);
      for (const [id, help, label] of expected) {
        await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
        if (label) assert.equal(await page.locator("#" + id)
          .evaluate(el => Array.from(el.labels, label => label.textContent.trim()).join(" ")), label);
      }
      assert.equal(await field("notStandard").inputValue(), "x001");
      for (const id of enabled) assert(await field(id).isChecked());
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
      checked.push({ locale, displayed: expected.length, stableValues: true, dictionary: true });
    }
    await change("en");
    await open("GJAM Workflow");
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const base = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const counts = base.map((line, i) => !i ? line : line.split(",").map((part, j) =>
      j === 0 ? part : Number(part) * (1 + (i * j) % 5)).join(",")).join("\n") + "\n";
    const effort = base.map((_, i) => !i ? "effort" : (1 + i % 4 / 2).toString()).join("\n") + "\n";
    const csv = (name, text) => ({ name, mimeType: "text/csv", buffer: Buffer.from(text) });
    await upload("Y_file", csv("Y.csv", counts));
    await upload("X_file", path.join(fixture, "XData.csv"));
    await upload("effort_file", csv("effort.csv", effort));
    await fill("typeNames_text", "DA");
    await fill("formula", "~ x001");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["out_plots", "out_zip", "do_predict", "PREDICTX"]) await field(id).uncheck();
    await change("id");
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    const pack = JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-id.json")));
    await page.waitForFunction(label => document.getElementById("gjam_run_summary").textContent.split("\n")[0] === label,
      pack.Status + ": " + pack["status:fitted"], { timeout: 180000 });
    const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
    assert(name);
    assert(!fs.existsSync(path.join(out, name + ".zip")));
    const file = relative => path.join(out, name, relative);
    const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    const outputs = ["sensitivity/gjamSensitivity.csv", "tables/sensitivity_summary.csv",
      "ordination/gjamOrdination.rds", "ordination/ordination_eValues.csv",
      "tables/gjamConditionalParameters.rds", "tables/gjamIIE.rds"];
    for (const f of outputs) assert(fs.existsSync(file(f)) && fs.statSync(file(f)).size > 0, f + ": " + JSON.stringify(status));
    assert(!fs.readdirSync(file("plots")).some(name => /\.(pdf|png)$/iu.test(name)));
    assert.match(fs.readFileSync(file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
    const rscript = path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe");
    const replayBase = path.join(stage, "qa_replays");
    fs.mkdirSync(replayBase, { recursive: true });
    const replay = fs.mkdtempSync(path.join(replayBase, "optional-"));
    fs.cpSync(file("data"), path.join(replay, "data"), { recursive: true });
    fs.cpSync(file("reproducible_script"), path.join(replay, "reproducible_script"), { recursive: true });
    fs.copyFileSync(file("used_config.yml"), path.join(replay, "used_config.yml"));
    execFileSync(rscript, ["--vanilla", path.join(replay, "reproducible_script", "run_this_GJAM_analysis.R")],
      { cwd: replay, encoding: "utf8" });
    const command = [
      'a <- commandArgs(TRUE); m <- readRDS(a[1]); v <- read.csv(a[2])$effort;',
      'stopifnot(identical(m$notStandard, "x001"), all(m$typeNames == "DA"),',
      'identical(m$effort$columns, sprintf("sp%05d", 1:3)), all(m$effort$values == v));',
      'f <- readRDS(a[3]); old <- readRDS(a[4]);',
      'stopifnot(identical(f$parameters,old$parameters), identical(f$chains,old$chains), is.null(f$chains$bgibbsUn));',
      'cond <- readRDS(a[5]); iie <- readRDS(a[6]); xv <- colMeans(f$inputs$xStand,na.rm=TRUE);',
      'stopifnot(xv["intercept"]==1, all(is.finite(cond$Cmu)), identical(dim(cond$Cmu),c(2L,2L)),',
      'identical(cond,readRDS(file.path(a[7],"tables/gjamConditionalParameters.rds"))),',
      'identical(iie$IIE,readRDS(file.path(a[7],"tables/gjamIIE.rds"))$IIE)); cat("matched")'
    ].join(" ");
    assert.equal(execFileSync(rscript,
      ["--vanilla", "-e", command, file("models/gjam_modelList.rds"), file("data/effort.csv"),
        file("models/gjam_model.rds"), previousFit, file("tables/gjamConditionalParameters.rds"), file("tables/gjamIIE.rds"), replay],
      { cwd: stage, encoding: "utf8" }).trim(), "matched");
    const branches = ["gjamConditionalParameters", "gjamIIE"];
    for (const id of branches) assert(!fs.existsSync(file("diagnostics/GJAM_" + id + "_error.txt")));
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      assert.equal(await page.locator("#gjam_optional_failures details").count(), 0);
      checked[i].noFalseFailure = true;
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.slice(1).map(row => row[0]), checked, errors,
      run: { name, locale: "id", type: "DA", outputs, recoveredOptionalAnalyses: branches,
        fittedParametersAndChainsIdentical: true, optionalResultsIdenticalOnSeededReplay: true, conditionalCoefficientsFinite: true,
        effortForwardedInOrder: true, notStandard: "x001", englishReport: true, plotsDisabled: true, zipDisabled: true }
    }, null, 2) + "\n");
    console.log("Verified six GJAM controls and two recovered native optional analyses without changing the fit.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
