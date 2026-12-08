const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, zipFixture] = process.argv.slice(2);
assert(url && report && stage && zipFixture && new URL(url).hostname === "127.0.0.1",
  "Usage: node tests/localization_benchmark_activity.cjs QA_URL REPORT STAGE VALID_ZIP");
const catalog = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-benchmark-activity-01.psv"));
const rows = catalog.toString("utf8").trimEnd().split(/\r?\n/u).filter(line => line && !line.startsWith("#"))
  .map(line => line.split("|"));
const keys = rows.map(row => row[0]);
const [rawTitle, empty, started, completed, failed, imported, failedZip, missing, generate, loadCase,
  matrix, empirical, rebuild, previewDetail, rebuildDetail] = keys;
const sha256 = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const stages = Array.from({ length: 24 }, (_, i) => [
  "site_" + (i + 1), (i * 11 % 25) - 12,
  Number((i * 5 + 3) % 11 < 4), Number((i * 4 + 2) % 13 < 6), Number((i * 7 + 6) % 17 < 8)
]);
const csv = (header, data) => [header, ...data].map(row => row.join(",")).join("\n") + "\n";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const errors = [], checked = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    page.on("pageerror", err => errors.push(err.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const locales = await page.locator("#studio-language option").evaluateAll(options => options.map(option => option.value));
    assert.equal(locales.length, 15);
    assert(rows.every(row => row.length === locales.length));
    const packs = Object.fromEntries(locales.slice(1).map(locale => [locale,
      JSON.parse(fs.readFileSync(path.join(__dirname, "../www/studio-locale-" + locale + ".json"), "utf8"))]));
    const t = (locale, key, fields = {}) => (packs[locale]?.[key] ?? key)
      .replace(/\{(\w+)\}/gu, (placeholder, id) => String(fields[id] ?? placeholder));
    const event = (locale, state, operation) => t(locale, state, { operation: t(locale, operation), exit_code: 1 });
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
      window.qaProgress = [];
      new MutationObserver(() => {
        for (const el of document.querySelectorAll(".progress-detail,.progress-message"))
          if (el.textContent.trim()) window.qaProgress.push(el.textContent.trim());
      }).observe(document.body, { childList: true, subtree: true, characterData: true });
    });
    const log = page.locator("#univ_log");
    const raw = page.locator("#univ_raw_log");
    const locale = async code => {
      await page.selectOption("#studio-language", code);
      await page.waitForFunction(code => document.documentElement.lang === code, code);
    };
    const mode = value => page.locator('input[name="univ_data_source"][value="' + value + '"]').check();
    const summary = () => page.locator("#univ_run_summary").textContent();
    const runView = code => page.waitForFunction(code => {
      const prefix = "Master folder: ";
      const lines = document.getElementById("univ_run_summary")?.textContent.split(/\r?\n/u) ?? [];
      return lines.find(line => line.startsWith(prefix) && line.includes(code))?.slice(prefix.length);
    }, code, { timeout: 360000 }).then(handle => handle.jsonValue()).catch(async cause => {
      throw Error(await summary() + "\n" + await raw.textContent(), { cause });
    });
    const awaitLog = (text, count = 1, timeout = 30000) => page.waitForFunction(({ text, count }) => {
      const lines = document.getElementById("univ_log")?.textContent.split(/\r?\n/u) ?? [];
      return lines.filter(line => line.endsWith("  " + text)).length >= count;
    }, { text, count }, { timeout }).catch(async cause => {
      throw Error("Expected log: " + text + "\n" + await log.textContent() + "\n" + await raw.textContent(), { cause });
    });
    const saveProgress = phase => {
      fs.writeFileSync(report + ".partial", JSON.stringify({ phase, checked, errors }, null, 2) + "\n");
      console.log("Verified activity phase: " + phase);
    };
    const progress = (code, key) => page.waitForFunction(text => window.qaProgress.includes(text),
      t(code, key), { timeout: 10000 }).catch(async cause => {
      throw Error("Missing progress " + code + ": " + key + "\n" +
        JSON.stringify(await page.evaluate(() => [...new Set(window.qaProgress)].slice(-12))), { cause });
    });
    const button = (id, code, key) => page.locator("#" + id).getByText(t(code, key), { exact: true }).waitFor();
    await mode("synthetic");
    await page.locator("#univ_n_sites").fill("30");
    await page.locator("#univ_n_species").fill("5");
    for (const [i, code] of locales.entries()) {
      await locale(code);
      await page.waitForFunction(text => document.getElementById("univ_log")?.textContent.trim() === text, t(code, empty));
      for (const row of rows) assert.equal(t(code, row[0]), row[i], code + ": " + row[0]);
      await button("univ_generate", code, generate);
      await button("univ_run_matrix", code, matrix);
      await button("univ_compare", code, rebuild);
      await page.getByText(t(code, rawTitle), { exact: true }).waitFor();
      await mode("builtin");
      await button("univ_use_builtin", code, loadCase);
      await mode("synthetic");
      checked.push({ locale: code, displayed: 0, cases: ["empty", "command labels"] });
    }
    await locale("en");
    await page.locator("#univ_compare").click();
    await awaitLog(missing);
    await mode("builtin");
    await page.waitForFunction(() => Boolean(document.getElementById("univ_builtin_case")?.value));
    await page.locator("#univ_use_builtin").click();
    await awaitLog("Using built-in case universal_benchmark");
    await mode("synthetic");
    for (const [i, code] of locales.entries()) {
      await locale(code);
      await page.locator("#univ_generate").click();
      await awaitLog(event(code, completed, generate), i + 1);
      await progress(code, previewDetail);
      checked[i].cases.push("actual generation progress");
    }
    saveProgress("generation progress in 15 languages");
    await locale("en");
    await page.evaluate(() => Shiny.setInputValue("univ_generating_structure", "qa_invalid_structure", { priority: "event" }));
    await page.locator("#univ_generate").click();
    await awaitLog(event("en", failed, generate));
    assert.match(await raw.textContent(), /Unknown generating_structure: qa_invalid_structure/u);
    await page.evaluate(() => Shiny.setInputValue("univ_generating_structure", "probit_latent", { priority: "event" }));

    await mode("upload");
    const upload = async (id, file) => {
      await page.locator("#" + id).setInputFiles(file);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await upload("univ_data_zip", { name: "not-an-archive.zip", mimeType: "application/zip", buffer: Buffer.from("Not a ZIP archive.") });
    await page.locator("#univ_import_zip").click();
    await awaitLog(failedZip);
    await upload("univ_data_zip", zipFixture);
    await page.locator("#univ_import_zip").click();
    await awaitLog(t("en", imported, { file: path.basename(zipFixture) }));
    await mode("synthetic");

    const engine = page.locator("#univ_engines input");
    for (const checkbox of await engine.all()) await checkbox.setChecked(await checkbox.inputValue() === "jSDM");
    await page.locator("#univ_jsdm_burnin").fill("50");
    await page.locator("#univ_jsdm_mcmc").fill("100");
    await page.locator("#univ_run_all").click();
    const master = await runView("universal_benchmark_");
    assert(path.relative(stage, master).startsWith("output" + path.sep));
    const status = path.join(master, "03_engine_outputs/jSDM/diagnostics/engine_status.json");
    assert.equal(JSON.parse(fs.readFileSync(status)).status, "fitted");
    await awaitLog(event("en", completed, "Run benchmark"));
    for (const [i, code] of locales.entries()) {
      await locale(code);
      await page.locator("#univ_compare").click();
      await awaitLog(event(code, completed, rebuild), i + 1);
      await progress(code, rebuildDetail);
      checked[i].cases.push("actual comparison progress");
    }
    saveProgress("comparison progress in 15 languages");
    await locale("en");
    await page.locator("#univ_run_matrix").click();
    await awaitLog(event("en", completed, matrix), 1, 360000);
    saveProgress("two-structure run completed");
    await mode("empirical");
    await page.locator("#univ_empirical_profile").evaluate(el => el.selectize.setValue("quick"));
    await upload("univ_empirical_y", { name: "Y.csv", mimeType: "text/csv",
      buffer: Buffer.from(csv(["site_id", "sp1", "sp2", "sp3"], stages.map(([site, , ...data]) => [site, ...data]))) });
    await upload("univ_empirical_x", { name: "XData.csv", mimeType: "text/csv",
      buffer: Buffer.from(csv(["site_id", "predictor"], stages.map(([site, x]) => [site, x]))) });
    await page.locator("#univ_run_all").click();
    await runView("empirical_benchmark_");
    await awaitLog(event("en", completed, empirical));
    saveProgress("observed-data run completed");
    const rawOriginal = await raw.textContent();
    assert(rawOriginal.includes("BENCHMARK_DATA_DIR="));
    for (const [i, code] of locales.entries()) {
      await locale(code);
      const messages = [t(code, missing), t(code, failedZip), t(code, imported, { file: path.basename(zipFixture) }),
        event(code, failed, generate), ...[generate, "Run benchmark", rebuild, matrix, empirical]
          .flatMap(command => [event(code, started, command), event(code, completed, command)])];
      for (const text of messages) await awaitLog(text);
      assert.equal(await raw.textContent(), rawOriginal, code);
      await page.setViewportSize({ width: 390, height: 800 });
      await page.waitForFunction(() => {
        const el = document.getElementById("univ_log");
        return el.clientWidth > 0 && el.scrollWidth <= el.clientWidth + 1;
      });
      await page.setViewportSize({ width: 1180, height: 800 });
      checked[i].cases.push("event history switched in place", "raw diagnostics unchanged", "narrow display");
      checked[i].displayed = keys.length;
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: sha256(catalog), sourceMessages: keys, checked, errors,
      rawDiagnosticSha256: sha256(rawOriginal), realFittedStatusSha256: sha256(fs.readFileSync(status))
    }, null, 2) + "\n");
    console.log("Benchmark activity, native progress, and raw diagnostic integrity passed.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
