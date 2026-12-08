// Historical multilingual report evidence only. See english_export_policy.R for current exports.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");

const [generation, evidence] = process.argv.slice(2);
assert(generation && evidence, "Usage: node tests/localization_benchmark_methods_rendered.cjs GENERATION_JSON REPORT_JSON");
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-methods-report-01.psv"));
const rows = bytes.toString("utf8").trimEnd().split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const sha256 = content => crypto.createHash("sha256").update(content).digest("hex");
const fixtures = Object.values(JSON.parse(fs.readFileSync(generation, "utf8")).checked);
assert.deepEqual(fixtures.map(entry => entry.structure), ["probit_latent", "logit_occupancy_detection"]);

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [], external = [];
  const checked = locales.map(locale => ({ locale, displayed: 0, structures: [], widths: [1180, 390] }));
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 }, offline: true });
    page.on("pageerror", error => errors.push(error.message));
    page.on("request", request => {
      if (/^https?:/u.test(request.url())) external.push(request.url());
    });
    for (const file of fixtures) {
      assert.equal(sha256(fs.readFileSync(file.downloaded)), file.offlineSha256);
      await page.goto(pathToFileURL(file.downloaded).href);
      await page.locator("#methods-language").waitFor();
      assert.equal(await page.locator("head meta[charset]").getAttribute("charset"), "UTF-8");
      assert.equal(await page.locator("head meta[name=viewport]").getAttribute("content"), "width=device-width, initial-scale=1");
      assert.equal(await page.locator("main").evaluate(el => getComputedStyle(el).paddingInlineStart), "24px");
      assert.deepEqual(await page.locator("#methods-language option").evaluateAll(opts => opts.map(el => el.value)), locales);
      for (const [index, locale] of locales.entries()) {
        await page.selectOption("#methods-language", locale);
        const pack = locale === "en" ? {} :
          JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8"));
        const t = key => pack[key] ?? key;
        const title = "Universal Benchmark Methods";
        const structure = file.structure === "probit_latent" ? "Latent probit structure" : "Logit occupancy with repeated detection surveys";
        assert.equal(await page.title(), t(title));
        assert.equal(await page.locator("#methods-language-label").textContent(), t("Language"));
        const article = page.locator("article:not([hidden])");
        assert.equal(await article.count(), 1);
        const text = await article.locator("h1,p").allTextContents();
        for (const row of rows) {
          assert.equal(t(row[0]), row[index], locale + ": " + row[0]);
          if (row[0] !== "Language") assert(text.includes(row[index]), locale + ": " + row[0]);
        }
        const normalize = text => text.replace(/\s+/gu, " ").trim();
        assert(text.some(value => normalize(value) === t("Generating structure") + ": " + t(structure) + " (" + file.structure + ")"));
        const provenance = "Studio generates these data itself; neither structure reproduces the full model of any fitted package. Report results separately by structure.";
        assert(text.includes(t(provenance)));
        assert.equal(await page.locator("html").getAttribute("lang"), locale);
        assert.equal(await page.locator("html").getAttribute("dir"), locale === "ar" ? "rtl" : "ltr");
        const identifiers = await article.locator("bdi[dir=ltr]").allTextContents();
        for (const id of ["09_configs/universal_benchmark_config.yml", "truth/true_species_associations.csv",
                          "probit_latent", "logit_occupancy_detection", "Hmsc-HPC", "spOccupancy"]) {
          assert(identifiers.includes(id), locale + ": " + id);
        }
        for (const width of [1180, 390]) {
          await page.setViewportSize({ width, height: 800 });
          const cropped = await page.evaluate(() => {
            const width = document.documentElement.clientWidth;
            return [...document.querySelectorAll("article:not([hidden]) h1, article:not([hidden]) p, #methods-language")]
              .some(el => {
                const r = el.getBoundingClientRect();
                return r.left < 0 || r.right > width + 1 || el.scrollWidth > el.clientWidth + 1;
              });
          });
          assert(!cropped, file.structure + " " + locale + " at " + width);
          if (width === 390 && file.structure === "probit_latent" && ["zh-CN", "ar", "bn"].includes(locale))
            await page.screenshot({ path: path.join(path.dirname(evidence), "benchmark-methods-" + locale + ".png"), fullPage: true });
        }
        checked[index].displayed = rows.length;
        checked[index].structures.push(file.structure);
      }
    }
    assert.deepEqual(errors, []);
    assert.deepEqual(external, []);
    fs.writeFileSync(evidence, JSON.stringify({
      sha256: sha256(bytes), sourceMessages: rows.map(row => row[0]), checked, errors, external, fixtures
    }, null, 2) + "\n");
    console.log("Both extracted offline reports rendered every reviewed passage in 15 languages.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
