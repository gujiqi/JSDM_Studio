const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const { pathToFileURL } = require("node:url");
const [url, stage, evidence, savedFile] = process.argv.slice(2);
assert(url && stage && evidence && savedFile && new URL(url).hostname === "127.0.0.1");
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const engines = ["Hmsc", "spOccupancy"];
const label = "Download simulation matrix report";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("Universal Benchmark");
      const pane = document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => details.open = true);
    });
    await page.locator('input[name="univ_data_source"][value="synthetic"]').check();
    for (const entry of await page.locator("#univ_engines input").all()) {
      await entry.setChecked(engines.includes(await entry.getAttribute("value")));
    }
    for (const [id, n] of Object.entries({
      n_sites: 40, n_species: 6, hmsc_samples: 12, hmsc_transient: 20, hmsc_thin: 1, hmsc_nChains: 2,
      spocc_n_batch: 30, spocc_batch_length: 10, spocc_n_burn: 100, spocc_n_thin: 5, spocc_n_chains: 1
    })) {
      await page.evaluate(({id, n}) => Shiny.setInputValue("univ_" + id, n, {priority: "event"}), {id, n});
    }
    const available = page.locator("#univ_matrix_report");
    assert.equal(await available.count(), 0);
    await page.selectOption("#studio-language", "ar");
    await page.waitForFunction(() => document.documentElement.lang === "ar");
    const output = path.join(stage, "output");
    const before = new Set(fs.readdirSync(output));
    await page.locator("#univ_run_matrix").click();
    await available.waitFor({ timeout: 240000 });
    const newMatrix = fs.readdirSync(output).find(name => !before.has(name) && name.startsWith("universal_design_matrix_"));
    assert(newMatrix, "missing real matrix");
    const root = path.join(output, newMatrix);
    const report = "design_matrix_report.html";
    const expectedHash = sha(fs.readFileSync(path.join(root, report)));
    const checked = [];
    for (const locale of await page.locator("#studio-language option").evaluateAll(opts => opts.map(el => el.value))) {
      const expected = locale === "en" ? label : JSON.parse(fs.readFileSync(path.join(stage, "www", "studio-locale-" + locale + ".json"), "utf8"))[label];
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(({locale, expected}) => document.documentElement.lang === locale &&
        document.querySelector("#univ_matrix_report span")?.textContent === expected, {locale, expected});
      const done = page.waitForEvent("download");
      await available.click();
      const download = await done;
      assert.equal(download.suggestedFilename(), report);
      assert.equal(sha(fs.readFileSync(await download.path())), expectedHash);
      if (locale === "ar") await download.saveAs(savedFile);
      checked.push({locale, sha256: expectedHash, label: expected});
    }
    assert.equal(checked.length, 15);
    const offline = await browser.newPage({ offline: true });
    await offline.goto(pathToFileURL(savedFile).href);
    assert.equal(await offline.title(), "Simulation design matrix");
    assert.equal(await offline.locator("html").getAttribute("lang"), "en");
    assert.equal(await offline.locator("select,script").count(), 0);
    assert.equal(await offline.locator("article").count(), 1);
    assert.equal(await offline.getByRole("heading", {name: "Truth-recovery summary"}).count(), 1);
    assert(fs.readFileSync(path.join(root, "DESIGN_AND_LIMITATIONS.md"), "utf8").startsWith("# Simulation design matrix"));
    assert.deepEqual(errors, []);
    fs.writeFileSync(evidence, JSON.stringify({ root, report: savedFile, sha256: expectedHash, initialLocale: "ar", engines, checked, errors }, null, 2));
    console.log("Verified 15 interface labels and a single English-only matrix download.");
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
