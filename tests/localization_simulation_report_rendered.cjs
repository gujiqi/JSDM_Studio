// Historical multilingual report evidence only. See english_export_policy.R for current exports.
const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");
const [generation, output] = process.argv.slice(2);
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const read = name => fs.readFileSync(path.join(__dirname, "..", name));
const catalog = read("i18n/reviewed-benchmark-simulation-reports-01.psv");
const rows = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const registry = JSON.parse(read("www/studio-benchmark-results.json"));
const cases = Object.values(JSON.parse(fs.readFileSync(generation, "utf8")));
const fileColumns = ["engine", "output_folder", "zip", "diagnostics"];
const payload = (tables, table) => table === "files" ? tables.status : tables[table];
const normalize = text => text.replace(/\s+/gu, " ").trim();

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ offline: true });
    const errors = [], network = [], checked = [];
    page.on("pageerror", e => errors.push(e.message));
    page.on("request", req => { if (/^https?:/u.test(req.url())) network.push(req.url()); });
    for (const [index, locale] of locales.entries()) {
      const pack = locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json"));
      const t = key => pack[key] ?? key;
      const observed = new Set();
      let cells = 0;
      for (const scenario of cases) {
        for (const [kind, source] of Object.entries(scenario.files)) {
          assert.equal(sha(fs.readFileSync(source.file)), source.sha256);
          await page.goto(pathToFileURL(source.file).href);
          await page.selectOption("#methods-language", locale);
          assert.equal(await page.title(), t(kind === "master" ? "Simulation benchmark report" : "Simulation model comparison"));
          assert.equal(await page.locator("#methods-language-label").textContent(), t("Language"));
          assert.equal(await page.locator("html").getAttribute("lang"), locale);
          assert.equal(await page.locator("html").getAttribute("dir"), locale === "ar" ? "rtl" : "ltr");
          const article = page.locator("article:not([hidden])");
          assert.equal(await article.count(), 1);
          assert.equal(await article.locator("pre").count(), 0);
          await article.locator("details").evaluate(el => { el.open = true; });
          const title = scenario.mode === "logit_occupancy_detection" ? "Logit occupancy with repeated detection surveys" : "Latent probit structure";
          assert((await article.locator("p").allTextContents()).some(s => normalize(s) ===
            t("Generating structure") + ": " + t(title) + " (" + (scenario.mode === "failure-fixture" ? "probit_latent" : scenario.mode) + ")"));
          const visible = (await article.locator("h1,h2,p,strong,summary,th").allTextContents())
            .map(s => normalize(s).replace(/:$/u, ""));
          for (const row of rows) {
            assert.equal(t(row[0]), row[index], locale + " " + row[0]);
            if (visible.includes(row[index])) observed.add(row[0]);
          }
          const tables = ["status", "prediction", "direction", "files"];
          if (kind === "master") tables.push("rules");
          for (const name of tables) {
            const records = payload(scenario.tables, name);
            const section = article.locator('[data-report-section="' + name + '"]');
            if (!records.length) {
              assert.equal(await section.locator("p").textContent(), t("No data available in table"));
              continue;
            }
            const cols = Object.keys(records[0]).filter(k =>
              name === "files" ? fileColumns.includes(k) : name !== "status" || !fileColumns.slice(1).includes(k));
            const headers = section.locator("th");
            assert.deepEqual(await headers.evaluateAll(nodes => nodes.map(el => el.dataset.field)), cols);
            assert.deepEqual(await headers.allTextContents(), cols.map(k => t(registry.headers[k])));
            const rendered = section.locator("tbody tr");
            assert.equal(await rendered.count(), records.length);
            for (const [i, row] of records.entries()) {
              const entry = await rendered.nth(i).locator("td").evaluateAll(nodes => nodes.map(el => ({
                raw: el.getAttribute("data-value"), text: el.textContent, ltr: el.querySelector('bdi[dir="ltr"]')?.textContent,
                label: el.querySelector("span")?.textContent
              })));
              for (const [j, field] of cols.entries()) {
                const expected = row[field], got = entry[j];
                if (expected == null || expected === "") {
                  assert.equal(got.raw, null, field);
                  assert.equal(normalize(got.text), t("Unavailable"), locale + " " + field);
                } else if (typeof expected === "number") {
                  assert(got.raw !== null && Number(got.raw) === expected, field + " " + got.raw + " " + expected);
                  assert.equal(got.ltr, got.raw);
                } else if (typeof expected === "boolean") {
                  assert.equal(got.raw, expected ? "TRUE" : "FALSE");
                  assert.equal(normalize(got.text), t(expected ? "Yes" : "No"));
                } else if (field === "status") {
                  assert.equal(got.raw, expected);
                  assert.equal(got.ltr, expected);
                  if (pack["status:" + expected]) assert.equal(got.label, pack["status:" + expected]);
                } else if (field === "note") {
                  assert.equal(normalize(got.text), t(expected));
                } else if (registry.values[field]?.[expected]) {
                  assert.equal(got.raw, expected);
                  assert.equal(normalize(got.text), t(registry.values[field][expected]));
                } else {
                  assert.equal(got.raw, expected);
                  assert.equal(got.ltr, expected);
                }
                cells++;
              }
            }
          }
          for (const width of [390, 1180]) {
            await page.setViewportSize({ width, height: 800 });
            assert(await page.evaluate(() => {
              const width = document.documentElement.clientWidth;
              const boxes = document.querySelectorAll("article:not([hidden]) h1,article:not([hidden]) p,article:not([hidden]) .report-table-wrap");
              const headers = document.querySelectorAll("article:not([hidden]) table th");
              return [...headers].every(th => th.getBoundingClientRect().width >= 112) &&
                document.documentElement.scrollWidth <= width + 1 && [...boxes].every(el => {
                const rect = el.getBoundingClientRect();
                return rect.left >= -1 && rect.right <= width + 1;
              });
            }), scenario.mode + " " + locale + " " + width);
            if (kind === "master" && scenario.mode === "probit_latent" && width === 390 && ["zh-CN", "ar"].includes(locale))
              await page.screenshot({ path: path.join(path.dirname(output), "simulation-report-" + locale + ".png") });
          }
        }
      }
      assert.deepEqual([...observed].sort(), rows.map(row => row[0]).sort(), locale);
      checked.push({ locale, displayed: observed.size, cells, widths: [390, 1180] });
    }
    assert.deepEqual(errors, []);
    assert.deepEqual(network, []);
    fs.writeFileSync(output, JSON.stringify({ sha256: sha(catalog), sourceMessages: rows.map(row => row[0]),
      checked, errors, network, archives: cases.slice(0, 2).map(({mode, archive, archiveSha256, sourceArchiveSha256, untouchedFiles}) =>
      ({mode, archive, archiveSha256, sourceArchiveSha256, untouchedFiles})) }, null, 2) + "\n");
    console.log("All 15 locales passed checks of extracted simulation reports, raw values, missing states and bounded layouts.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
