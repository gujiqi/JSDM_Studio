// Historical multilingual report evidence only. See english_export_policy.R for current exports.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");
const [generation, evidence] = process.argv.slice(2);
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-observed-report-01.psv"));
const rows = source.toString("utf8").split(/\r?\n/u).filter(row => row && !row.startsWith("#")).map(row => row.split("|"));
const sha = value => crypto.createHash("sha256").update(value).digest("hex");
const fixtures = JSON.parse(fs.readFileSync(generation, "utf8"));
assert.deepEqual(fixtures.map(entry => entry.mode), ["projection", "held-out-validation"]);

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ offline: true });
    const errors = [], network = [];
    const checked = locales.map(locale => ({ locale, displayed: rows.length, modes: [] }));
    page.on("pageerror", error => errors.push(error.message));
    page.on("request", req => { if (/^https?:/u.test(req.url())) network.push(req.url()); });
    for (const fixture of fixtures) {
      assert.equal(sha(fs.readFileSync(fixture.file)), fixture.sha256);
      await page.goto(pathToFileURL(fixture.file).href);
      const selector = page.locator("#methods-language");
      assert.deepEqual(await selector.locator("option").evaluateAll(el => el.map(x => x.value)), locales);
      for (const [i, locale] of locales.entries()) {
        await selector.selectOption(locale);
        assert.equal(await page.title(), rows[0][i]);
        assert.equal(await page.locator("html").getAttribute("lang"), locale);
        assert.equal(await page.locator("html").getAttribute("dir"), locale === "ar" ? "rtl" : "ltr");
        const article = page.locator("article:not([hidden])");
        assert.equal(await article.count(), 1);
        assert.deepEqual(await article.locator("h1,p").allTextContents(), rows.map(row => row[i]));
        const pack = locale === "en" ? {} :
          JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8"));
        const occupancy = pack["Latent occupancy probability"] ?? "latent occupancy probability";
        assert(rows.find(row => row[0].startsWith("Without repeated observed visits,"))[i]
          .toLocaleLowerCase(locale).includes(occupancy.toLocaleLowerCase(locale)), locale);
        assert.deepEqual(await article.locator("bdi").allTextContents(),
          ["01_benchmark_inputs", "09_configs", "03_engine_outputs", "spOccupancy", "AUC"]);
        for (const width of [390, 1180]) {
          await page.setViewportSize({ width, height: 800 });
          const fit = await page.evaluate(() => [...document.querySelectorAll("article:not([hidden]) h1,article:not([hidden]) p,#methods-language")]
            .every(el => {
              const box = el.getBoundingClientRect();
              return box.left >= 0 && box.right <= document.documentElement.clientWidth + 1 &&
                el.scrollWidth <= el.clientWidth + 1;
            }));
          assert(fit, locale + " " + width);
          if (fixture.mode === "held-out-validation" && width === 390 && ["ar", "zh-CN"].includes(locale))
            await page.screenshot({ path: path.join(path.dirname(evidence), "observed-report-" + locale + ".png"), fullPage: true });
        }
        checked[i].modes.push(fixture.mode);
      }
    }
    assert.deepEqual(errors, []);
    assert.deepEqual(network, []);
    fs.writeFileSync(evidence, JSON.stringify({ sha256: sha(source), sourceMessages: rows.map(row => row[0]),
      checked, fixtures, errors, network }, null, 2) + "\n");
    console.log("Both observed benchmark reports passed all locale and viewport checks offline.");
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
