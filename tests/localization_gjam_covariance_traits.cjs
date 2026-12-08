const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(stage && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-gjam-covariance-traits-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(row => row.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const controls = [["REDUCT","REDUCT"], ["reduct_N","reductList$N"], ["reduct_r","reductList$r"], ["ematAlpha","ematAlpha"], ["do_traits","gjamSpec2Trait"]];
const rscript = (code, ...args) => execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
  ["--vanilla", "-e", code, ...args], { cwd: stage, encoding: "utf8" }).trim();

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], errors = [];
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
    const values = { reduct_N: "8", reduct_r: "5", ematAlpha: "0.73" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    for (const id of ["REDUCT", "do_traits"]) await field(id).check();
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("GJAM Workflow");
      const expected = controls.map(([id, label], j) => ["gjam_" + id, label, messages[j][i], id in values]);
      for (const [id, label, text, numeric] of expected) {
        await page.locator("#" + id + "-meaning").getByText(text, { exact: true }).waitFor();
        const caption = numeric ? await page.locator('label[for="' + id + '_range"]').textContent() :
          await page.locator("#" + id).evaluate(el => el.labels[0].textContent);
        assert.equal(caption.trim(), label);
      }
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      for (const id of ["REDUCT", "do_traits"]) assert(await field(id).isChecked());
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
    const d = JSON.parse(rscript([
      'set.seed(909); f <- gjam::gjamSimData(n=70,S=10,Q=2,typeNames=rep("DA",10));',
      'y <- f$ydata; i <- seq_len(ncol(y)); traits <- data.frame(height=i,mass=i+2,row.names=colnames(y));',
      'csv <- function(x) paste(capture.output(write.csv(x)),collapse=intToUtf8(10));',
      'cat(jsonlite::toJSON(list(y=csv(y),x=csv(f$xdata),traits=csv(traits),formula=deparse(f$formula)),auto_unbox=TRUE))'
    ].join(" ")));
    const upload = async (id, name, text) => {
      await field(id).setInputFiles({ name, mimeType: "text/csv", buffer: Buffer.from(text + "\n") });
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await upload("X_file", "XData.csv", d.x);
    await upload("Y_file", "Y.csv", d.y);
    await upload("trait_spec_file", "specByTrait.csv", d.traits);
    await upload("trait_types_file", "traitTypes.csv", "typeName\nCON\nCON");
    await fill("formula", d.formula);
    await fill("typeNames_text", "DA");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["out_plots", "PREDICTX", "do_predict", "do_sensitivity"]) await field(id).uncheck();
    await change("zh-CN");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("gjam_run_summary").textContent),
      undefined, { timeout: 180000 });
    const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
    assert(name);
    const file = relative => path.join(out, name, relative);
    const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    const summary = JSON.parse(rscript([
      'p <- commandArgs(TRUE)[1]; r <- function(f) readRDS(file.path(p,f)); tbl <- function(f) read.csv(file.path(p,f),row.names=1);',
      'm <- r("models/gjam_modelList.rds"); fit <- r("models/gjam_model.rds"); rt <- r("tables/gjamSpec2Trait.rds");',
      'y <- as.matrix(tbl("tables/Y_used.csv")); s <- tbl("inputs/specByTrait.csv");',
      'stopifnot(m$REDUCT,m$reductList$N==8,m$reductList$r==5,m$ematAlpha==.73,fit$modelList$ematAlpha==.73,',
      'fit$modelList$reductList$N==5,fit$modelList$reductList$r==4,ncol(fit$chains$sgibbs)==20,is.null(m$traitList),',
      'is.null(fit$parameters$betaTraitMu));',
      'ref <- gjam::gjamSpec2Trait(y,s,c("CON","CON")); writing <- as.matrix(tbl("tables/trait_plotByCWM.csv"));',
      'codes <- read.csv(file.path(p,"tables/traitTypes_generated.csv"));',
      'stopifnot(identical(codes$trait,colnames(ref$plotByCWM)),identical(codes$typeName,as.character(ref$traitTypes)));',
      'positive <- rowSums(y)>0; means <- (y[positive,] %*% as.matrix(s))/rowSums(y[positive,]);',
      'stopifnot(isTRUE(all.equal(rt$plotByCWM,ref$plotByCWM)),isTRUE(all.equal(unname(writing),unname(ref$plotByCWM))),',
      'isTRUE(all.equal(unname(writing[positive,]),unname(means))));',
      'cat(jsonlite::toJSON(list(requested=c(8,5),actual=c(5,4),ematAlpha=.73,traitRows=nrow(writing),traitCols=ncol(writing)),auto_unbox=TRUE))'
    ].join(" "), path.join(out, name)));
    assert.match(fs.readFileSync(file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, run: { name, ...summary, englishReport: true }, errors }, null, 2) + "\n");
    console.log("Verified five GJAM controls in 15 locales, bundled covariance adjustment and actual trait summaries.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
