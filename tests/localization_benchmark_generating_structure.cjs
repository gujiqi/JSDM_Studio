const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { execFileSync } = require("node:child_process");
const { chromium } = require("playwright");

const [url, report, stage] = process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_generating_structure.cjs QA_URL REPORT STAGE");
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const root = path.join(__dirname, "..");
const catalog = fs.readFileSync(path.join(root, "i18n/reviewed-benchmark-generating-structure-01.psv"));
const rows = catalog.toString("utf8").trimEnd().split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const keys = rows.map(row => row[0]);
const structures = { probit_latent: "Latent probit structure", logit_occupancy_detection: "Logit occupancy with repeated detection surveys" };
assert.equal(keys.length, 7);
assert(rows.every(row => row.length === locales.length));
const packs = { en: {}, ...Object.fromEntries(locales.slice(1).map(locale => [locale,
  JSON.parse(fs.readFileSync(path.join(root, "www", "studio-locale-" + locale + ".json"), "utf8"))])) };
const expected = (locale, key) => {
  if (locale !== "en") assert(Object.hasOwn(packs[locale], key), locale + ": " + key);
  return packs[locale][key] ?? key;
};
const sha256 = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const rEnv = Object.fromEntries(Object.entries(process.env).filter(([key]) => !/^(?:LC_.*|LANG|LANGUAGE)$/iu.test(key)));
const runR = (...args) => execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"),
  ["--vanilla", path.join(__dirname, "localization_benchmark_structure_fixture.R"), ...args], { encoding: "utf8", env: rEnv });

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [], science = [];
  const checked = locales.map(locale => ({ locale, displayed: 0, cases: [], widths: [1180, 390] }));
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", err => errors.push(err.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    const mode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
    };
    const select = page.locator("#univ_generating_structure");
    const sectionText = [
      "#univ_structure_note p:nth-child(1)", "#univ_structure_note p:nth-child(2)", "#univ_structure_note p:nth-child(3)",
      "#univ_sampler_heading", "#univ_other_engines_heading", "#univ_run_length_note"
    ];
    const verifyLines = async (locale, code, provenance) => {
      const shown = code === "study_structure_v3" ?
        expected(locale, keys[6]).replace("{code}", code) :
        code ? expected(locale, structures[code]) + " (" + code + ")" : expected(locale, "Not recorded");
      const values = [
        expected(locale, "Generating structure") + ": " + shown,
        expected(locale, "Package-native simulation") + ": " + expected(locale, provenance)
      ];
      for (const width of [1180, 390]) {
        await page.setViewportSize({ width, height: 800 });
        await page.waitForFunction(values => {
          const summary = document.querySelector("#univ_data_summary .studio-benchmark-summary");
          const lines = summary?.textContent.trim().split(/\r?\n/u) ?? [];
          return values.every(value => lines.includes(value)) &&
            summary.clientWidth > 0 && summary.scrollWidth <= summary.clientWidth + 1;
        }, values, { timeout: 15000 }).catch(async cause => {
          throw Error(locale + " data summary expected " + JSON.stringify(values) +
            "; actual " + await page.locator("#univ_data_summary").textContent(), { cause });
        });
      }
      await page.setViewportSize({ width: 1180, height: 800 });
    };

    await mode("synthetic");
    const structureNote = page.locator("#univ_structure_note");
    await structureNote.waitFor();
    await page.locator("#univ_n_sites").fill("40");
    await page.locator("#univ_n_species").fill("6");
    for (const [i, code] of Object.keys(structures).entries()) {
      const link = i === 0 ? "probit" : "logit";
      await change("en");
      await select.evaluate((el, value) => el.selectize.setValue(value), code);
      await page.locator("#univ_generate").click();
      const folder = await page.waitForFunction(code => {
        const lines = document.getElementById("univ_data_summary")?.textContent.trim().split(/\r?\n/u) ?? [];
        const line = lines.find(s => s.startsWith("Data folder: ") && /\/studio_simulation_[^/]+$/u.test(s));
        return line && lines.some(s => s.startsWith("Generating structure: ") && s.endsWith("(" + code + ")")) ?
          line.slice("Data folder: ".length) : false;
      }, code, { timeout: 30000 }).then(handle => handle.jsonValue());
      assert(path.relative(fs.realpathSync(stage), fs.realpathSync(folder)).startsWith("qa-temp" + path.sep));
      const before = sha256(fs.readFileSync(path.join(folder, "truth/data_generation_config.yml")));
      science.push({ code, metadataSha256: before, ...JSON.parse(runR("inspect", folder, link, code)) });
      for (const [index, locale] of locales.entries()) {
        await change(locale);
        assert.equal(await select.inputValue(), code);
        await verifyLines(locale, code, "No");
        const texts = keys.slice(0, 6).map((key, j) => {
          assert.equal(expected(locale, key), rows[j][index]);
          return rows[j][index];
        });
        const options = Object.fromEntries(Object.entries(structures)
          .map(([value, name]) => [value, expected(locale, name)]));
        const menu = page.locator("#univ_generating_structure + .selectize-control .selectize-input");
        await menu.click();
        await page.waitForFunction(options => {
          const control = document.getElementById("univ_generating_structure").selectize;
          return control.isOpen && Object.keys(control.options).length === Object.keys(options).length &&
            Object.entries(options).every(([value, label]) => control.options[value][control.settings.labelField] === label);
        }, options);
        await menu.locator("input").press("Escape");
        for (const width of [1180, 390]) {
          await page.setViewportSize({ width, height: 800 });
          await page.waitForFunction(({ texts, sectionText }) => sectionText.every((selector, i) => {
            const el = document.querySelector(selector);
            return el?.textContent.trim() === texts[i] && el.clientWidth > 0 && el.scrollWidth <= el.clientWidth + 1;
          }), { texts, sectionText }, { timeout: 12000 });
        }
        await page.setViewportSize({ width: 1180, height: 800 });
        checked[index].cases.push(code);
      }
      assert.equal(sha256(fs.readFileSync(path.join(folder, "truth/data_generation_config.yml"))), before);
      console.log("Verified generated structure " + code + " in 15 languages.");
    }

    await change("en");
    await mode("upload");
    await structureNote.waitFor({ state: "hidden" });
    await page.locator("#univ_sampler_heading").waitFor();
    for (const [name, code] of [
      ["unknown-structure.zip", "study_structure_v3"], ["missing-structure.zip", null], ["nonmapping-metadata.zip", null]
    ]) {
      await page.locator("#univ_data_zip").setInputFiles(path.join(stage, "qa-structure-zips", name));
      await page.locator("#univ_data_zip_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
      await page.locator("#univ_import_zip").click();
      await page.waitForFunction(name => document.getElementById("univ_log")?.textContent.includes("Imported benchmark ZIP: " + name),
        name, { timeout: 20000 }).catch(async cause => {
        throw Error(name + ": " + await page.locator("#univ_log").textContent() + "\n" +
          (await page.locator(".shiny-notification-content-text").allTextContents()).join("\n"), { cause });
      });
      for (const [index, locale] of locales.entries()) {
        await change(locale);
        if (code) assert.equal(expected(locale, keys[6]), rows[6][index]);
        await verifyLines(locale, code, "Not recorded");
        checked[index].cases.push(name);
      }
      await change("en");
      console.log("Verified ZIP metadata branch " + name + " in 15 languages.");
    }
    for (const row of checked) row.displayed = keys.length;
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha256(catalog), sourceMessages: keys, checked, errors, science }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
