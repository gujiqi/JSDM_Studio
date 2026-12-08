const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture, notesReport] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-boral-trait-controls-01.psv");
const catalogRows = bytes => bytes.toString("utf8").split(/\r?\n/u)
  .filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const rows = catalogRows(source);
const noteSource = notesReport ? read("i18n/reviewed-boral-run-notes-01.psv") : null;
const notes = noteSource ? catalogRows(noteSource) : [];
const fields = ["boral_use_traits", "boral_traits_intercept_warning", "boral_use_ranef", "boral_use_ssvs"];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = data => crypto.createHash("sha256").update(data).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [], fits = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = tab => page.evaluate(tab => {
      studioNavigate(tab);
      const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => { details.open = true; });
    }, tab);
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const fill = async (id, value) => {
      const field = page.locator("#" + id);
      await field.fill(value);
      await field.press("Tab");
    };
    const upload = async (id, content) => {
      await page.locator("#" + id).setInputFiles(content);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await change("en");
    await open("boral Workflow");
    const toggles = [true, false, true, true];
    for (const [j, id] of fields.entries()) {
      assert.equal(await page.locator("#" + id).isChecked(), j === 1);
      await page.locator("#" + id).setChecked(toggles[j]);
    }
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      await open("boral Workflow");
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      assert(rows.every(row => (pack[row[0]] ?? row[0]) === row[i]));
      await page.locator('.tab-pane[data-value="boral Workflow"] .accordion-button')
        .getByText(rows[0][i], { exact: true }).waitFor();
      const expected = [];
      for (const [j, id] of fields.entries()) {
        const label = rows[1 + j][i], help = rows[5 + j][i];
        const row = page.locator('[data-studio-control="' + id + '"]');
        await row.locator(".studio-setting-label").getByText(label, { exact: true }).waitFor();
        await page.locator("#" + id + "-meaning").getByText(help, { exact: true }).waitFor();
        assert.equal(await page.locator("#" + id).isChecked(), toggles[j]);
        expected.push([id, label, help]);
      }
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        assert(await page.evaluate(ids => ids.every(id => {
          const row = document.querySelector('[data-studio-control="' + id + '"]');
          return [row.querySelector(".studio-setting-label"), document.getElementById(id + "-meaning")]
            .map(el => el.getBoundingClientRect())
            .every(r => r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1);
        }), fields), locale + " " + width);
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("boral_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      await page.waitForFunction(({ selector, expected }) => {
        const byId = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expected.every(([id, label, help]) => byId.get(id)?.[0] === label && byId.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: rows.length, widths: [390, 1180], dictionary: true });
    }

    await change("en");
    await open("boral Workflow");
    await upload("boral_Y_file", path.join(fixture, "Y.csv"));
    await upload("boral_X_file", path.join(fixture, "XData.csv"));
    const csv = (name, content) => ({ name, mimeType: "text/csv", buffer: Buffer.from(content) });
    const traits = "size_trait\n-1\n0\n1\n";
    await upload("boral_traits_file", csv("traits.csv", traits));
    const yRows = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u).slice(1);
    const groups = "plot_group\n" + yRows.map((_, i) => "group_" + (i % 4)).join("\n") + "\n";
    await upload("boral_ranefids_file", csv("ranef.ids.csv", groups));
    await page.locator("#boral_family").evaluate(el => el.selectize.setValue("binomial"));
    for (const [id, value] of [
      ["boral_formula_X", "~ x001"], ["boral_n_burnin", "1000"], ["boral_n_iteration", "2100"], ["boral_n_thin", "5"],
      ["boral_which_traits", "1;1"], ["boral_ssvs_traitsindex", "-1;0"]
    ]) await fill(id, value);
    const out = path.join(stage, "output");
    const set = (id, value) => page.locator("#" + id).setChecked(value);
    const noteCases = locales.map(locale => ({ locale, displayed: 0, keys: [] }));
    const checks = "#boral_check_messages", summaryId = "#boral_run_summary";
    const noteCheck = async (target, wanted, unexpected = []) => {
      for (const [i, locale] of locales.entries()) {
        await change(locale);
        await page.waitForFunction(({ target, wanted, unexpected }) => {
          const lines = document.querySelector(target)?.textContent.trim().split("\n");
          return lines && wanted.every(text => lines.includes(text)) && unexpected.every(text => !lines.includes(text));
        }, { target, wanted: wanted.map(j => notes[j][i]), unexpected: unexpected.map(j => notes[j][i]) });
        for (const j of wanted) noteCases[i].keys.push(notes[j][0]);
        noteCases[i].displayed += wanted.length;
      }
    };
    const check = () => page.locator("#boral_check").click();
    if (notesReport) {
      await fill("boral_which_traits", "");
      await fill("boral_ssvs_traitsindex", "");
      await fill("boral_n_iteration", "100");
      await check();
      await noteCheck(checks, [0, 2, 3], [1, 4]);
      await set("boral_use_traits", false);
      await fill("boral_n_iteration", "1100");
      await fill("boral_n_thin", "101");
      await check();
      await noteCheck(checks, [1, 4], [0, 2, 3]);
      await fill("boral_which_traits", "1;1");
      await fill("boral_ssvs_traitsindex", "-1;0");
      await fill("boral_n_iteration", "2100");
      await fill("boral_n_thin", "5");
    }
    const run = async (locale, withTraits) => {
      await change(locale);
      await set("boral_use_traits", withTraits);
      await set("boral_use_ranef", !withTraits);
      await set("boral_use_ssvs", withTraits);
      const summary = page.locator("#boral_run_summary");
      const previous = await summary.textContent();
      const existing = new Set(fs.existsSync(out) ? fs.readdirSync(out) : []);
      await page.locator("#boral_run").click();
      await page.waitForFunction(previous => {
        const text = document.getElementById("boral_run_summary")?.textContent;
        return text !== previous && /\.zip\s*$/u.test(text) &&
          !text.split("\n").at(-1).endsWith(previous.split("\n").at(-1).split(": ").at(-1));
      }, previous, { timeout: 180000 });
      const name = fs.readdirSync(out).find(n => !existing.has(n) &&
        fs.existsSync(path.join(out, n, "diagnostics", "engine_status.json")));
      assert(name, "Missing new boral fit");
      const dir = path.join(out, name);
      const status = JSON.parse(fs.readFileSync(path.join(dir, "diagnostics", "engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const r = [
        'argv <- commandArgs(TRUE)',
        'fit <- readRDS(file.path(argv[1],"models","boral_model.rds"))',
        'cfg <- yaml::read_yaml(file.path(argv[1],"used_config.yml"))$traits_random_ssvs',
        'if (argv[2]=="trait") {stopifnot(isTRUE(cfg$use_traits),isTRUE(cfg$use_ssvs),identical(cfg$traits_no_intercept,FALSE),nrow(fit$traits)==3L,identical(unlist(fit$prior.control$ssvs.traitsindex),c(-1L,0L)),length(fit$ssvs.traitscoefs.mean)>0L,is.null(fit$ranef.ids))} else {stopifnot(isTRUE(cfg$use_ranef),identical(cfg$use_traits,FALSE),length(unique(fit$ranef.ids[,1]))==4L,length(fit$ranef.coefs.median)>0L,is.null(fit$traits))}',
        'cat("Model object confirmed")'
      ];
      const mode = withTraits ? "trait" : "random";
      const result = execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
        ["--vanilla", "-e", r.join("; "), dir, mode], { encoding: "utf8", cwd: stage });
      assert.match(result, /Model object confirmed/u);
      const file = withTraits ? "traits.csv" : "ranef.ids.csv";
      assert.equal(fs.readFileSync(path.join(dir, "inputs", file), "utf8"), withTraits ? traits : groups);
      const html = fs.readFileSync(path.join(dir, "report/boral_report.html"));
      assert.match(html.toString("utf8"), /<title>boral report<\/title>/u);
      fits.push({ locale, mode, name, status: status.status, model: result.trim(), englishReportSha256: sha(html) });
      return { dir, status };
    };
    const trait = await run("vi", true);
    if (notesReport) {
      await noteCheck(summaryId, [5]);
      await page.locator('#boral_log').waitFor();
      const diagnostic = fs.readFileSync(path.join(trait.dir, "diagnostics", "tidyboral_warning.txt"), "utf8");
      assert.match(diagnostic, /along must be between 0 and 2/u);
      fits[0].nativeDiagnostic = diagnostic.trim();
      const locale = await page.locator("#studio-language").inputValue();
      assert.equal(locale, "vi");
      const event = page.waitForEvent("download");
      await page.locator("#boral_download").click();
      const download = await event;
      fits[0].zipSha256 = sha(fs.readFileSync(await download.path()));
      assert.equal(fits[0].zipSha256, sha(fs.readFileSync(trait.dir + ".zip")));
    }
    const random = await run("ar", false);
    if (notesReport) {
      assert(!fs.existsSync(path.join(random.dir, "diagnostics", "tidyboral_warning.txt")));
      await noteCheck(summaryId, [], [5]);
      await change("en");
      await upload("boral_Y_file", csv("Y.csv", "species\ninvalid\n"));
      await page.locator("#boral_run").click();
      await page.waitForFunction(() => document.getElementById("boral_run_summary")?.textContent.includes("check_failed"));
      await noteCheck(summaryId, [], [5]);
      assert(noteCases.every(x => x.displayed === notes.length));
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: sha(source), sourceMessages: rows.map(row => row[0]), checked, fits, errors
    }, null, 2) + "\n");
    if (notesReport) fs.writeFileSync(notesReport, JSON.stringify({
      sha256: sha(noteSource), sourceMessages: notes.map(row => row[0]), checked: noteCases, fits,
      warningNotInheritedBy: ["clean fitted run", "failed data check"], errors
    }, null, 2) + "\n");
    console.log("Verified nine boral trait and random-effect messages in 15 locales plus two real fitted model branches.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
