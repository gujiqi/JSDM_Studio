const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-gjam-sampling-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(row => row.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = ["ng", "burnin", "holdoutN", "random", "FULL"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], runs = [], errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      document.querySelector('.tab-pane[data-value="' + tab + '"]').querySelectorAll(".accordion-button.collapsed")
        .forEach(btn => btn.click());
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#gjam_" + id);
    const fill = async (id, text) => { await field(id).fill(text); await field(id).press("Tab"); };
    await change("en");
    await open("GJAM Workflow");
    const values = { ng: "600", burnin: "100", holdoutN: "3", random: "grp" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await field("FULL").check();
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("GJAM Workflow");
      const expected = controls.map((id, j) => ["gjam_" + id, id, messages[j][i]]);
      for (const [id, label, text] of expected) {
        await page.locator("#" + id + "-meaning").getByText(text, { exact: true }).waitFor();
        const caption = controls.indexOf(label) < 3
          ? await page.locator('label[for="' + id + '_range"]').textContent()
          : await page.locator("#" + id).evaluate(el => el.labels[0].textContent);
        assert.equal(caption.trim(), label);
      }
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      assert(await field("FULL").isChecked());
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("gjam_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, [tr.cells[2].textContent, tr.cells[3].textContent]]));
        return expected.every(([id, label, help]) => byId.get(id)?.[0] === label && byId.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: expected.length, dictionary: true, protectedInputs: true });
    }
    await change("en");
    await open("GJAM Workflow");
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const csv = (name, text) => ({ name, mimeType: "text/csv", buffer: Buffer.from(text) });
    const x = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    await upload("X_file", csv("XData.csv", x.map((line, i) => line + "," + (i ? ["north", "south", "west"][i % 3] : "grp")).join("\n") + "\n"));
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await fill("formula", "~ x001");
    await fill("typeNames_text", "PA");
    for (const id of ["out_plots", "PREDICTX", "do_predict", "do_sensitivity"]) await field(id).uncheck();
    await field("out_chains").check();
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    for (const [locale, explicit] of [["ja", false], ["pt-BR", true]]) {
      await change("en");
      if (explicit) await upload("holdout_file", csv("holdoutIndex.csv", "index\n2\n5\n"));
      await field("FULL").setChecked(explicit);
      await change(locale);
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("gjam_run_summary").textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const code = [
        'a <- commandArgs(TRUE); given <- a[2] == "true"; p <- function(f) readRDS(file.path(a[1],f));',
        'm <- p("models/gjam_modelList.rds"); fit <- p("models/gjam_model.rds"); chain <- p("chains/ygibbs.rds");',
        'stopifnot(m$ng==600,m$burnin==100,m$FULL==given,identical(m$random,"grp"),',
        'is.matrix(chain), nrow(chain)==600, length(chain)>0, identical(chain,fit$chains$ygibbs));',
        'if (given) stopifnot(m$holdoutN==2,all(m$holdoutIndex==c(2,5)),all(fit$modelList$holdoutIndex==c(2,5)))',
        'else stopifnot(m$holdoutN==3,is.null(m$holdoutIndex),length(fit$modelList$holdoutIndex)==3);',
        'cat(paste(fit$modelList$holdoutIndex,collapse=","))'
      ].join(" ");
      const indices = execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
        ["--vanilla", "-e", code, path.join(out, name), String(explicit)], { cwd: stage, encoding: "utf8" }).trim();
      assert.match(fs.readFileSync(file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
      runs.push({ name, locale, explicit, indices, full: explicit, predictiveDrawsExported: true, englishReport: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified five GJAM sampling controls in 15 locales and two fitted holdout cases.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
