const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const repo = path.join(__dirname, "..");
const source = fs.readFileSync(path.join(repo, "i18n/reviewed-gjam-composition-priors-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], errors = [], runs = [];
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
    const select = (id, value) => field(id).evaluate((el, code) => el.selectize.setValue(code), value);
    await change("en");
    await open("GJAM Workflow");
    await select("composition_reference", "first column in each group");
    await select("prior_mode", "custom file");
    await field("use_prior_template").check();
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("GJAM Workflow");
      const pack = i ? JSON.parse(fs.readFileSync(path.join(repo, "www/studio-locale-" + locale + ".json"))) : {};
      for (const [id, selected, choices] of [
        ["composition_reference", "first column in each group", [
          ["last column in each group", pack["last column in each group"] ?? "last column in each group"],
          ["first column in each group", messages[0][i]], ["adapter default", messages[1][i]]]],
        ["prior_mode", "custom file", [["non-informative/default", messages[4][i]],
          ["sign-constrained", pack["sign-constrained"] ?? "sign-constrained"], ["custom file", messages[5][i]]]]
      ]) {
        await page.waitForFunction(({ id, selected, choices }) => {
          const el = document.getElementById(id).selectize;
          return el.getValue() === selected && Shiny.shinyapp.$inputValues[id] === selected &&
            choices.every(([code, label]) => el.options[code]?.[el.settings.labelField] === label);
        }, { id: "gjam_" + id, selected, choices });
      }
      await page.waitForFunction(label => document.getElementById("gjam_composition_reference-label")
        ?.textContent.trim() === label, messages[2][i]);
      await page.locator("#gjam_trim_minObs-meaning").getByText(messages[3][i], { exact: true }).waitFor();
      assert.equal((await page.locator('label[for="gjam_trim_minObs_range"]').textContent()).trim(), "minObs");
      assert.equal(await field("use_prior_template").evaluate(el => el.labels[0].textContent.trim()), "gjamPriorTemplate");
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("gjam_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(200).draw());
      await page.waitForFunction(({ selector, label, help }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(tr => tr.cells.length >= 4).map(tr => [tr.cells[1].textContent, [tr.cells[2].textContent, tr.cells[3].textContent]]));
        return byId.get("gjam_composition_reference")?.[0] === label &&
          byId.get("gjam_trim_minObs")?.[0] === "minObs" && byId.get("gjam_trim_minObs")?.[1] === help;
      }, { selector, label: messages[2][i], help: messages[3][i] });
      checked.push({ locale, displayed: messages.length, dictionary: true, rawChoicesPreserved: true });
    }
    await change("en");
    await open("GJAM Workflow");
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const csv = (name, text) => ({ name, mimeType: "text/csv", buffer: Buffer.from(text) });
    const priorCsv = "predictor,lower\nx001,99\n";
    await upload("prior_file", csv("priorTemplate.csv", priorCsv));
    await fill("formula", "~ x001");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["out_plots", "PREDICTX", "do_predict", "do_sensitivity"]) await field(id).uncheck();
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const rscript = (code, ...args) => execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", code, ...args], { cwd: stage, encoding: "utf8" }).trim();
    const compositionData = type => JSON.parse(rscript([
      't <- commandArgs(TRUE)[1]; set.seed(357); z <- gjam::gjamSimData(n=64,S=5,Q=2,typeNames=rep(t,5));',
      'y <- z$ydata; if (t=="CC") { y$threshold <- c(rep(3,5),rep(0,59)); y$rare <- c(rep(2,2),rep(0,62));',
      'names(y)[1:5] <- sprintf("sp%05d",1:5) };',
      'collect <- function(a) paste(capture.output(write.csv(a)),collapse=intToUtf8(10));',
      'cat(jsonlite::toJSON(list(y=collect(y),x=collect(data.frame(x001=z$xdata$x2))),auto_unbox=TRUE))'
    ].join(" "), type));
    for (const [locale, type, prior] of [["zh-CN", "FC", "custom file"], ["fi", "CC", "non-informative/default"],
      ["fr", "PA", "sign-constrained"]]) {
      await change("en");
      const data = type === "PA" ? null : compositionData(type);
      await upload("Y_file", data ? csv("Y.csv", data.y + "\n") : path.join(fixture, "Y.csv"));
      await upload("X_file", data ? csv("XData.csv", data.x + "\n") : path.join(fixture, "XData.csv"));
      await fill("typeNames_text", type);
      await fill("FCgroups", type === "FC" ? "1,1,1,1,1" : "");
      await fill("CCgroups", "");
      await field("trimY").setChecked(type === "CC");
      await fill("trim_minObs", "5");
      await select("prior_mode", prior);
      await change(locale);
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
      const code = [
        'a <- commandArgs(TRUE); m <- readRDS(file.path(a[1],"models/gjam_modelList.rds"));',
        'cfg <- yaml::read_yaml(file.path(a[1],"used_config.yml"));',
        'stopifnot(all(m$typeNames == a[2]), identical(cfg$response_types$composition_reference,"first column in each group"),',
        'is.null(m$composition_reference), identical(cfg$priors_censoring$prior_mode,a[3]));',
        'if (a[2]=="FC") stopifnot(all(m$FCgroups==1));',
        'if (a[2]=="CC") { y <- read.csv(file.path(a[1],"tables/Y_used.csv"),row.names=1);',
        'stopifnot(all(m$CCgroups==1), all(c("threshold","other") %in% names(y)), !("rare" %in% names(y)),',
        'sum(y$threshold!=0)==5, sum(y$other!=0)==2) };',
        'if (a[3]=="sign-constrained") stopifnot(all(m$betaPrior$lo["x001",] == 0), nrow(m$betaPrior$lo)>0) else stopifnot(is.null(m$betaPrior)); cat("matched")'
      ].join(" ");
      assert.equal(rscript(code, path.join(out, name), type, prior), "matched");
      assert.equal(fs.readFileSync(file("inputs/priorTemplate.csv"), "utf8").replace(/\r\n/gu, "\n"), priorCsv);
      assert.match(fs.readFileSync(file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
      runs.push({ locale, type, prior, name, englishReport: true });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages: messages.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified GJAM composition and prior localization in 15 locales and three real fits.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
