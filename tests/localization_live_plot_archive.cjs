const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");
const [url, stage, evidence, downloadFile] = process.argv.slice(2);
assert(url && stage && evidence && downloadFile && new URL(url).hostname === "127.0.0.1");
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const engines = ["Hmsc", "boral", "sjSDM"];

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
    const eng = page.locator("#univ_engines input");
    for (const entry of await eng.all()) {
      const value = await entry.getAttribute("value");
      await entry.setChecked(engines.includes(value));
    }
    for (const [id, n] of Object.entries({
      n_sites: 40, n_species: 6, hmsc_samples: 12, hmsc_transient: 20, hmsc_thin: 1, hmsc_nChains: 2,
      boral_n_burnin: 100, boral_n_iteration: 300, boral_n_thin: 5, sjsdm_iter: 40, sjsdm_sampling: 200
    })) {
      await page.evaluate(({id, n}) => Shiny.setInputValue("univ_" + id, n, { priority: "event" }), {id, n});
    }
    await page.selectOption("#studio-language", "ar");
    await page.waitForFunction(() => document.documentElement.lang === "ar");
    const before = new Set(fs.readdirSync(path.join(stage, "output")));
    await page.locator("#univ_run_all").click();
    const link = page.locator("#univ_download.shiny-bound-output");
    await link.waitFor({ timeout: 240000 });
    const rows = page.locator("#univ_status_table table.studio-table-lang-ar tbody tr");
    await rows.nth(2).waitFor();
    const statusRows = await rows.allTextContents();
    const pack = await (await page.request.get(new URL("/studio-locale-ar.json", url).href)).json();
    for (const engine of engines) {
      assert(statusRows.some(row => row.includes(engine) && row.includes(pack["status:fitted"])), engine);
    }
    const got = page.waitForEvent("download");
    await link.click();
    const download = await got;
    await download.saveAs(downloadFile);
    const archive = download.suggestedFilename();
    const newRun = fs.readdirSync(path.join(stage, "output")).find(name => !before.has(name) &&
      fs.existsSync(path.join(stage, "output", name, archive)));
    assert(newRun, "missing archive from live Arabic run");
    const root = path.join(stage, "output", newRun);
    const digest = sha(fs.readFileSync(downloadFile));
    assert.equal(digest, sha(fs.readFileSync(path.join(root, archive))));
    await page.selectOption("#studio-language", "en");
    await page.waitForFunction(() => document.documentElement.lang === "en");
    assert.equal(digest, sha(fs.readFileSync(path.join(root, archive))));
    assert.deepEqual(errors, []);
    fs.writeFileSync(evidence, JSON.stringify({ locale: "ar", root, archive, sha256: digest, engines, errors }, null, 2));
    console.log("Verified live Arabic benchmark and unchanged download after switching back to English");
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
