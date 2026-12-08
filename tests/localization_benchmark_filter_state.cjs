const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { execFileSync } = require("node:child_process");
const { chromium } = require("playwright");

const [url, report, stage, mode = "verify", archiveReport] = process.argv.slice(2);
assert(url && report && stage && new URL(url).hostname === "127.0.0.1" &&
  ["verify", "baseline", "fallbacks", "archive"].includes(mode) && (mode !== "archive" || archiveReport),
  "Usage: node tests/localization_benchmark_filter_state.cjs QA_URL REPORT STAGE [verify|baseline|fallbacks|archive] [ARCHIVE_REPORT]");
const outputId = "univ_predictions_table";
const category = "Latent occupancy probability";
const hash = file => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [];
  const checked = [];
  const downloaded = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 880 }, acceptDownloads: true });
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    const packs = Object.fromEntries(locales.slice(1).map(code => [code,
      JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + code + ".json"), "utf8"))]));
    const t = (locale, key) => packs[locale]?.[key] ?? key;
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    await page.locator('input[name="univ_data_source"][value="synthetic"]').check();
    const selected = ["Hmsc", "GJAM", "spOccupancy"];
    await page.locator("#univ_engines input").evaluateAll((inputs, selected) => inputs.forEach(input => {
      if (input.checked !== selected.includes(input.value)) input.click();
    }), selected);
    for (const [key, value] of Object.entries({
      n_sites: 30, n_species: 5, hmsc_samples: 12, hmsc_transient: 20, gjam_ng: 150, gjam_burnin: 50
    })) {
      await page.locator("#univ_" + key).fill(String(value));
      await page.locator("#univ_" + key).press("Tab");
    }
    const run = async previous => {
      await page.locator("#univ_run_all").click();
      const [master, archive] = await page.waitForFunction(last => {
        const summary = document.getElementById("univ_run_summary")?.textContent.trim().split(/\r?\n/u) ?? [];
        const paths = ["Master folder: ", "Master ZIP: "].map(prefix => summary.find(s => s.startsWith(prefix))?.slice(prefix.length));
        return paths.every(p => p && p !== "None yet") && paths[1] !== last && paths;
      }, previous ?? null, { timeout: 240000 }).then(handle => handle.jsonValue()).catch(async cause => {
        throw Error((await page.locator("#univ_run_summary").textContent()) + "\n" + (await page.locator("#univ_log").textContent()), { cause });
      });
      const rel = path.relative(fs.realpathSync(stage), fs.realpathSync(master));
      assert(!path.isAbsolute(rel) && rel.startsWith("output" + path.sep), rel);
      const source = path.join(master, "04_unified_standard_results", "predictions_all_models_long.csv");
      return { master, archive, source, archiveHash: hash(archive), sourceHash: hash(source) };
    };
    const table = locale => page.locator("#" + outputId + " table.studio-table-lang-" + locale + ":has(tbody)");
    const filterBox = async locale => {
      const widget = table(locale);
      await widget.waitFor();
      const column = await widget.evaluate((el, key) => window.jQuery(el).DataTable().columns().header().toArray()
        .findIndex(node => node.textContent === key), t(locale, "Prediction scale"));
      assert(column >= 0, locale);
      return { box: page.locator("#" + outputId + " .dataTables_scrollHead thead td[data-type]").nth(column), column };
    };
    const open = async (locale, box, key = category) => {
      await box.locator("input[placeholder]").first().click();
      const options = box.locator(".selectize-dropdown .option");
      await options.getByText(t(locale, key), { exact: true }).waitFor();
      return options;
    };
    const choose = async locale => {
      const { box } = await filterBox(locale);
      const options = await open(locale, box);
      await options.getByText(t(locale, category), { exact: true }).click();
      await box.locator(".selectize-input input").press("Escape");
      await page.locator("#" + outputId + " .dataTables_filter input").focus();
    };
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(code => document.documentElement.lang === code, locale);
    };
    let archiveCatalog, archiveEntries;
    if (archiveReport) {
      archiveCatalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-archive-01.psv"));
      archiveEntries = archiveCatalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
      assert(archiveEntries.every(row => row.length === locales.length));
      for (const [index, locale] of locales.entries()) {
        await change(locale);
        for (const row of archiveEntries) assert.equal(t(locale, row[0]), row[index], locale + ": " + row[0]);
        const button = page.locator("#univ_download_disabled");
        await button.getByText(archiveEntries[0][index], { exact: true }).waitFor();
        assert(await button.isDisabled(), locale);
        assert.equal(await page.locator("#univ_download").count(), 0, locale);
        await page.locator("#univ_download_availability").getByText(archiveEntries[1][index], { exact: true }).waitFor();
        downloaded.push({ locale, displayed: archiveEntries.length, idle: "disabled with no download link" });
      }
      await change("en");
    }
    const original = await run();
    if (mode === "fallbacks") {
      const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-prediction-scales-02.psv"));
      const entries = catalog.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
      const [real, ...fixture] = entries;
      for (const [index, locale] of locales.entries()) {
        await change(locale);
        assert.equal(t(locale, real[0]), real[index]);
        const { box } = await filterBox(locale);
        await open(locale, box, real[0]);
        await page.locator("#" + outputId + " .dataTables_filter input").focus();
      }
      const previous = original.source + ".qa-copy";
      assert(!fs.existsSync(previous));
      fs.renameSync(original.source, previous);
      try {
        const env = { ...process.env };
        for (const key of ["LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_TIME", "LANG", "LANGUAGE"])
          delete env[key];
        execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla",
          path.join(__dirname, "localization_benchmark_fallback_fixture.R"), previous, original.source], { env });
        for (const [index, locale] of locales.entries()) {
          await change(locale);
          const widget = table(locale);
          for (const entry of fixture) {
            assert.equal(t(locale, entry[0]), entry[index], locale + ": " + entry[0]);
            await widget.locator("tbody td").getByText(entry[index], { exact: true }).waitFor();
          }
          checked.push({ locale, displayed: entries.length, realGjamValue: real[index], fallbackFixtureValues: fixture.length });
        }
      } finally {
        if (fs.existsSync(original.source)) fs.unlinkSync(original.source);
        fs.renameSync(previous, original.source);
      }
      assert.equal(hash(original.archive), original.archiveHash);
      assert.equal(hash(original.source), original.sourceHash);
      assert.deepEqual(errors, []);
      fs.writeFileSync(report, JSON.stringify({
        sha256: crypto.createHash("sha256").update(catalog).digest("hex"),
        sourceMessages: entries.map(row => row[0]), checked, errors, original,
        scope: "Actual GJAM scale plus four temporary schema-valid display fixtures; not fitted count or continuous analyses."
      }, null, 2) + "\n");
      return;
    }
    const readFilter = async (locale, wait) => {
      const { box, column } = await filterBox(locale);
      const text = t(locale, category);
      const selector = "#" + outputId + " table.studio-table-lang-" + locale + " tbody tr";
      if (wait) await page.waitForFunction(({ selector, column, text }) => {
        const rows = [...document.querySelectorAll(selector)];
        return rows.length > 0 && rows.every(row => row.cells[column]?.textContent === text);
      }, { selector, column, text });
      const value = await box.locator("select").evaluate(el => el.selectize.getValue());
      return Array.isArray(value) ? value : value ? [value] : [];
    };
    if (mode !== "archive") {
      await choose("en");
      assert.deepEqual(await readFilter("en", true), [category]);
    }
    const filterLocales = mode === "archive" ? [] : mode === "baseline" ? ["zh-CN", "ar"] : locales.slice(1).concat("en");
    for (const locale of filterLocales) {
      await change(locale);
      const retained = await readFilter(locale, mode === "verify");
      const entry = { locale, retained };
      checked.push(entry);
      if (mode === "verify") assert.deepEqual(retained, [t(locale, category)], locale);
      if (mode === "verify") {
        await page.setViewportSize({ width: 390, height: 880 });
        const { box } = await filterBox(locale);
        const options = await open(locale, box, "Probability of observed presence");
        await page.waitForFunction(id => {
          const dropdown = [...document.querySelectorAll("#" + id + " .studio-benchmark-category-menu")].find(e => e.getClientRects().length);
          if (!dropdown) return false;
          const { left, right } = dropdown.getBoundingClientRect();
          return left >= -1 && right <= innerWidth + 1;
        }, outputId, { timeout: 5000 }).catch(async cause => {
          const info = await options.first().evaluate(el => {
            const menu = el.closest(".selectize-dropdown");
            const { left, right, width } = menu.getBoundingClientRect();
            return { left, right, width, css: getComputedStyle(menu).position, inline: menu.getAttribute("style") };
          });
          throw Error(locale + " category dropdown did not fit: " + JSON.stringify(info), { cause });
        });
        const measure = await options.first().evaluate(node => {
          const dropdown = node.closest(".selectize-dropdown");
          const box = dropdown.getBoundingClientRect();
          return { viewport: innerWidth, page: document.documentElement.scrollWidth, left: box.left, right: box.right,
            clipped: [...dropdown.querySelectorAll(".option")].some(el => el.scrollWidth > el.clientWidth + 1) };
        });
        entry.layout = measure;
        assert(measure.page <= measure.viewport + 1 && measure.left >= -1 && measure.right <= measure.viewport + 1 &&
          !measure.clipped, locale + " narrow popup: " + JSON.stringify(measure));
        await page.locator("#" + outputId + " .dataTables_filter input").focus();
        await page.setViewportSize({ width: 1180, height: 880 });
      }
    }
    if (archiveReport) {
      for (const record of downloaded) {
        await change(record.locale);
        const link = page.locator("#univ_download");
        await link.getByText(t(record.locale, "Download benchmark ZIP"), { exact: true }).waitFor();
        assert.equal(await page.locator("#univ_download_availability").count(), 0, record.locale);
        const pending = page.waitForEvent("download");
        await link.click();
        const download = await pending;
        assert.equal(download.suggestedFilename(), path.basename(original.archive), record.locale);
        assert.equal(hash(await download.path()), original.archiveHash, record.locale + ": actual browser download");
        record.downloadSha256 = original.archiveHash;
        record.filename = download.suggestedFilename();
      }
      assert.equal(hash(original.archive), original.archiveHash);
      assert.deepEqual(errors, []);
      fs.writeFileSync(archiveReport, JSON.stringify({
        sha256: crypto.createHash("sha256").update(archiveCatalog).digest("hex"),
        sourceMessages: archiveEntries.map(row => row[0]), checked: downloaded, errors, original
      }, null, 2) + "\n");
      console.log("Verified real ZIP downloads and idle control in 15 locales.");
      if (mode === "archive") return;
      await change("en");
      const refreshed = await run(original.archive);
      assert.notEqual(refreshed.master, original.master);
      await page.waitForFunction(() => {
        const select = Array.from(document.querySelectorAll("#univ_predictions_table .dataTables_scrollHead select"))
          .find(el => Object.hasOwn(el.selectize?.options ?? {}, "Latent occupancy probability"));
        return select?.selectize && !select.selectize.getValue()?.length;
      });
      checked.push({ locale: "en", newRun: "previous filter not applied to new results" });
    }
    if (mode === "baseline") {
      await change("en");
      await page.setViewportSize({ width: 390, height: 880 });
      const { box } = await filterBox("en");
      const options = await open("en", box);
      const layout = await options.getByText(category, { exact: true }).evaluate(el => {
        const bounds = el.getBoundingClientRect();
        return { viewport: innerWidth, page: document.documentElement.scrollWidth, left: bounds.left, right: bounds.right };
      });
      checked.push({ locale: "en", layout });
    }
    assert.equal(hash(original.archive), original.archiveHash);
    assert.equal(hash(original.source), original.sourceHash);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ mode, checked, errors, original }, null, 2) + "\n");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
