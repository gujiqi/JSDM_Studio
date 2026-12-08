// Historical multilingual report evidence only. See english_export_policy.R for current exports.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");
const [inventory, evidence] = process.argv.slice(2);
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const sha = value => crypto.createHash("sha256").update(value).digest("hex");
const psv = value => value.toString("utf8").split(/\r?\n/u).filter(row => row && !row.startsWith("#")).map(row => row.split("|"));
const catalog = read("i18n/reviewed-benchmark-observed-results-01.psv");
const reviewed = psv(catalog);
const overview = psv(read("i18n/reviewed-benchmark-observed-report-01.psv"));
const registry = JSON.parse(read("www/studio-benchmark-results.json"));
const { cases, readmes } = JSON.parse(fs.readFileSync(inventory, "utf8"));
const packFor = locale => locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
const text = s => s.replace(/\s+/gu, " ").trim();
const fixturePrefix = "GJAM did not export new-site predictions: ";
const fixtureKey = reviewed.find(row => row[0].includes("{detail}"))[0];
const readmeKey = reviewed.find(row => row[0].startsWith("Open "))[0];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ offline: true });
    const errors = [], network = [], checked = [];
    page.on("pageerror", e => errors.push(e.message));
    page.on("request", req => { if (/^https?:/u.test(req.url())) network.push(req.url()); });
    const checkReadme = (file, i) => {
      const words = fs.readFileSync(file, "utf8").split(/\r?\n/u).filter(Boolean);
      assert.deepEqual(words, [overview[0][i], reviewed.find(row => row[0] === readmeKey)[i],
        ...overview.slice(1).map(row => row[i])]);
    };
    for (const scenario of cases) {
      const i = locales.indexOf(scenario.locale);
      checkReadme(scenario.readme, i);
      assert.equal(sha(fs.readFileSync(scenario.file)), scenario.sha256);
    }
    for (const [i, locale] of locales.entries()) {
      checkReadme(readmes[locale], i);
      const pack = packFor(locale);
      const t = key => pack[key] ?? key;
      assert(reviewed.every(row => row[i] === t(row[0])));
      let cells = 0;
      const covered = new Set();
      for (const scenario of cases) {
        await page.goto(pathToFileURL(scenario.file).href);
        await page.selectOption("#methods-language", locale);
        assert.equal(await page.title(), overview[0][i]);
        assert.equal(await page.locator("html").getAttribute("lang"), locale);
        assert.equal(await page.locator("html").getAttribute("dir"), locale === "ar" ? "rtl" : "ltr");
        const article = page.locator("article:not([hidden])");
        assert.deepEqual(await article.locator(".report-overview").allTextContents(), overview.slice(1).map(row => row[i]));
        for (const [key, records] of Object.entries(scenario.tables)) {
          const section = article.locator('[data-report-section="' + key + '"]');
          if (!records.length) {
            assert.equal(await section.locator("p").textContent(), t("No data available in table"));
            continue;
          }
          const fields = Object.keys(records[0]);
          const headings = fields.map(field => registry.headers[field]);
          assert.deepEqual(await section.locator("th").allTextContents(), headings.map(t));
          for (const heading of headings) {
            if (reviewed.some(row => row[0] === heading)) covered.add(heading);
          }
          const rows = section.locator("tbody tr");
          assert.equal(await rows.count(), records.length);
          for (const [j, record] of records.entries()) {
            const entries = await rows.nth(j).locator("td").evaluateAll(nodes => nodes.map(el => ({
              raw: el.getAttribute("data-value"), contents: el.textContent, ltr: el.querySelector('bdi[dir="ltr"]')?.textContent,
              label: el.querySelector("span")?.textContent
            })));
            for (const [k, field] of fields.entries()) {
              const value = record[field], entry = entries[k];
              const got = text(entry.contents);
              if (value == null) assert.equal(got, t("Unavailable"));
              else if (value === "") assert.equal(got, "");
              else if (field === "status") {
                assert.equal(entry.raw, value);
                assert.equal(entry.ltr, value);
                const translated = registry.values.status[value] ? t(registry.values.status[value]) : pack["status:" + value];
                if (translated) assert.equal(entry.label, translated);
              } else if (field === "engine") {
                assert.equal(entry.raw, value);
                assert.equal(entry.ltr, value);
              } else if (/^(?:association_entries|effects|runtime_seconds|training_predictions|new_site_predictions|held_out_Brier|mean_species_AUC|species_with_AUC|evaluated_site_species)$/u.test(field)) {
                assert(entry.raw != null && Number(entry.raw) === Number(value));
              } else if (value.startsWith(fixturePrefix)) {
                assert.equal(got, t(fixtureKey).replace("{detail}", scenario.rawDetail));
                covered.add(fixtureKey);
              } else {
                assert.equal(got, t(registry.values[field]?.[value] ?? value), locale + " " + scenario.mode + " " + field);
                if (reviewed.some(row => row[0] === value)) covered.add(value);
              }
              cells++;
            }
          }
        }
        for (const width of [390, 1180]) {
          await page.setViewportSize({ width, height: 800 });
          assert(await page.evaluate(() => document.documentElement.scrollWidth <= document.documentElement.clientWidth + 1 &&
            [...document.querySelectorAll("article:not([hidden]) th")].every(el => el.getBoundingClientRect().width >= 112)));
          if (width === 390 && scenario.mode === "held-out" && ["ar", "zh-CN"].includes(locale))
            await page.screenshot({ path: path.join(path.dirname(evidence), "observed-results-" + locale + ".png"), fullPage: true });
        }
      }
      assert.deepEqual([...covered].sort(), reviewed.map(row => row[0]).filter(key => key !== readmeKey).sort());
      checked.push({ locale, displayed: covered.size + 1,
        diagnosticMessages: [...covered].filter(key => !key.startsWith("Number of ")).length, cells, widths: [390, 1180] });
    }
    assert.deepEqual(errors, []);
    assert.deepEqual(network, []);
    fs.writeFileSync(evidence, JSON.stringify({ sha256: sha(catalog), sourceMessages: reviewed.map(row => row[0]),
      checked, errors, network, actualReadmeLocales: cases.slice(0, 3).map(item => item.locale),
      archives: cases.slice(0, 3).map(({mode, fitted, archiveSha256, archive, sourceArchiveSha256, untouchedFiles}) =>
        ({mode, fitted, archiveSha256, archive, sourceArchiveSha256, untouchedFiles})) }, null, 2) + "\n");
    console.log("Observed result tables and diagnostic fixtures checked in 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
