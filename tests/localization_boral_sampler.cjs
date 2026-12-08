const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { execFileSync } = require("node:child_process");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_boral_sampler.cjs QA_LOOPBACK_URL REPORT STAGE FIXTURE_DIR");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const source = read("i18n/reviewed-boral-sampler-01.psv");
const rows = source.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const phrases = rows.map(row => row[0]);
const sha = data => crypto.createHash("sha256").update(data).digest("hex");
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const fields = [
  ["boral_n_burnin", "mcmc.control$n.burnin", 1, "1000", true],
  ["boral_n_iteration", "mcmc.control$n.iteration", 2, "2100", true],
  ["boral_n_thin", "mcmc.control$n.thin", 3, "5", true],
  ["boral_prior_type", "prior.control$type", 4, "normal,normal,normal,uniform", true],
  ["boral_hypparams", "prior.control$hypparams", 5, "10,10,6,30", true],
  ["boral_calc_ics", "calc.ics", 6, false, true],
  ["boral_save_mcmc_samples", phrases[7], 10, true, false],
  ["boral_save_hpd", phrases[8], 11, true, false],
  ["boral_save_dic", phrases[9], 12, false, false]
];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => page.evaluate(tab => {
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
    const value = async (id, expected) => {
      const field = page.locator("#" + id);
      return typeof expected === "boolean" ? field.isChecked() : field.inputValue();
    };
    await change("en");
    await open("boral Workflow");
    for (const [id, , , expected] of fields) {
      if (await value(id, expected) === expected) continue;
      const field = page.locator("#" + id);
      if (typeof expected === "boolean") await field.setChecked(expected);
      else {
        await field.fill(expected);
        await field.press("Tab");
      }
    }
    await page.locator("#boral_family").evaluate(el => el.selectize.setValue("binomial"));
    await page.locator("#boral_formula_X").fill("~ x001");
    for (const [id, file] of [["boral_Y_file", "Y.csv"], ["boral_X_file", "XData.csv"]]) {
      await page.locator("#" + id).setInputFiles(path.join(fixture, file));
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    }

    for (const [i, locale] of locales.entries()) {
      await page.setViewportSize({ width: 1180, height: 800 });
      await change(locale);
      await open("boral Workflow");
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const t = key => pack[key] ?? key;
      assert(rows.every(row => t(row[0]) === row[i]));
      await page.locator('.tab-pane[data-value="boral Workflow"] .accordion-button')
        .getByText(t(phrases[0]), { exact: true }).waitFor();
      for (const [id, label, help, expected, raw] of fields) {
        const row = page.locator('[data-studio-control="' + id + '"]');
        const title = row.locator(".studio-setting-label").first();
        await page.locator("#" + id + "-meaning").getByText(t(phrases[help]), { exact: true }).waitFor();
        assert.equal((await title.textContent()).trim(), raw ? label : t(label), locale + " " + id);
        if (raw) assert.equal(await title.locator("[data-studio-no-i18n]").textContent(), label);
        assert.equal(await value(id, expected), expected, locale + " " + id);
      }
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        assert(await page.evaluate(ids => ids.every(id => {
          const row = document.querySelector('[data-studio-control="' + id + '"]');
          const bounds = [row, row.querySelector(".studio-setting-label"), document.getElementById(id + "-meaning")]
            .map(el => el.getBoundingClientRect());
          return bounds.every(r => r.width > 0 && r.left >= -1 && r.right <= document.documentElement.clientWidth + 1);
        }), fields.map(field => field[0])), locale + " " + width);
        if (width === 390 && ["ar", "vi"].includes(locale)) {
          const prior = page.locator('[data-studio-control="boral_prior_type"]');
          await prior.evaluate(el => el.scrollIntoView({ block: "center", inline: "nearest", behavior: "instant" }));
          await page.waitForFunction(() => {
            const help = document.getElementById("boral_prior_type-meaning");
            const rect = help.getBoundingClientRect();
            return help.contains(document.elementFromPoint(rect.x + rect.width / 2, rect.y + rect.height / 2));
          });
          await prior.screenshot({
            path: path.join(path.dirname(report), "boral-prior-" + locale + ".png")
          });
        }
      }
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector + ":has(tbody)").last();
      await table.waitFor();
      await page.locator("#parameter_dictionary_table .dataTables_filter input").fill("boral_");
      await table.evaluate(el => window.jQuery(el).DataTable().page.len(100).draw());
      const expected = fields.map(([id, label, help, , raw]) => [id, raw ? label : t(label), t(phrases[help])]);
      await page.waitForFunction(({ selector, expected }) => {
        const all = new Map([...document.querySelectorAll(selector + " tbody tr")]
          .filter(row => row.cells.length >= 4)
          .map(row => [row.cells[1].textContent, [row.cells[2].textContent, row.cells[3].textContent]]));
        return expected.every(([id, label, help]) => all.get(id)?.[0] === label && all.get(id)?.[1] === help);
      }, { selector, expected });
      checked.push({ locale, displayed: phrases.length, dictionary: true, widths: [390, 1180] });
    }

    await open("boral Workflow");
    const out = path.join(stage, "output");
    const existing = new Set(fs.existsSync(out) ? fs.readdirSync(out) : []);
    await page.locator("#boral_run").click();
    await page.locator("#boral_run_summary").getByText(/\.zip\s*$/u).waitFor({ timeout: 180000 });
    const name = fs.readdirSync(out).find(name => !existing.has(name) &&
      fs.existsSync(path.join(out, name, "diagnostics", "engine_status.json")));
    assert(name, "No new boral run");
    const dir = path.join(out, name);
    const status = JSON.parse(fs.readFileSync(path.join(dir, "diagnostics", "engine_status.json"), "utf8"));
    assert.equal(status.status, "fitted", JSON.stringify(status));
    const config = path.join(dir, "used_config.yml");
    const result = execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
      ["--vanilla", "-e", "cat(jsonlite::toJSON(yaml::read_yaml(commandArgs(TRUE)[1])$mcmc_prior, auto_unbox=TRUE))", config],
      { encoding: "utf8", cwd: stage });
    const settings = JSON.parse(result.replace(/^\uFEFF/u, ""));
    assert.deepEqual(settings, {
      "n.burnin": 1000, "n.iteration": 2100, "n.thin": 5, seed: 1234,
      "prior.type": "normal,normal,normal,uniform", hypparams: "10,10,6,30", "calc.ics": false,
      save_mcmc_samples: true, save_hpd: true, save_dic: false
    });
    const samples = "mcmc/mcmc_samples.rds", hpd = "tables/hpd_intervals.rds";
    const artifacts = {};
    for (const relative of [samples, hpd, "report/boral_report.html"]) {
      const content = fs.readFileSync(path.join(dir, relative));
      assert(content.length > 0, relative);
      artifacts[relative] = sha(content);
      if (relative.endsWith(".html")) assert.match(content.toString("utf8"), /boral (?:workflow |analysis )?report/iu);
    }
    assert(!fs.existsSync(path.join(dir, "tables/dic.csv")), "DIC exported despite being disabled");
    const event = page.waitForEvent("download");
    await page.locator("#boral_download").click();
    const download = await event;
    const hash = sha(fs.readFileSync(await download.path()));
    assert.equal(hash, sha(fs.readFileSync(path.join(out, download.suggestedFilename()))));
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: sha(source), sourceMessages: phrases, checked, errors,
      fit: { locale: "vi", status: status.status, name, settings, artifacts, zipSha256: hash }
    }, null, 2) + "\n");
    console.log("Verified boral sampler and prior settings in 15 locales, with a fitted run and English output.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
