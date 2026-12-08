const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { spawnSync } = require("node:child_process");
const { pathToFileURL } = require("node:url");
const { chromium } = require("playwright");

const [master, report, pdfTool] = process.argv.slice(2);
assert(master && report && pdfTool, "Usage: node tests/localization_export_inventory.cjs MASTER_DIR REPORT PDFTOTEXT");
const sha = data => crypto.createHash("sha256").update(data).digest("hex");
const engines = ["Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "sjSDM", "boral"];

const files = dir => fs.readdirSync(dir, { withFileTypes: true }).flatMap(entry => {
  const name = path.join(dir, entry.name);
  if (entry.isSymbolicLink()) return [];
  if (entry.isDirectory()) return files(name);
  return entry.isFile() ? [name] : [];
});

(async () => {
  const state = Object.fromEntries(engines.map(engine => {
    const data = JSON.parse(fs.readFileSync(path.join(master, "03_engine_outputs", engine, "diagnostics/engine_status.json"), "utf8"));
    assert.equal(data.status, "fitted", engine);
    return [engine, data.status];
  }));
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  const inventory = [];
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 }, offline: true });
    const entries = files(master).filter(name => /\.(?:html|md|pdf|png)$/iu.test(name)).sort();
    for (const name of entries) {
      const kind = path.extname(name).slice(1).toLowerCase();
      const buffer = fs.readFileSync(name);
      const item = {
        file: path.relative(master, name).replace(/\\/gu, "/"), kind, bytes: buffer.length, sha256: sha(buffer)
      };
      if (kind === "html") {
        await page.goto(pathToFileURL(name).href);
        Object.assign(item, await page.evaluate(() => ({
          lang: document.documentElement.lang || null, title: document.title,
          labels: [...document.querySelectorAll("h1,h2,h3,dt,th,p,li")].map(el => el.innerText.trim()).filter(Boolean),
          hasLanguagePicker: !!document.querySelector("select[aria-label*='anguage'],select[name='language'],#studio-language"),
          hasAccessibleTable: !!document.querySelector("table th")
        })));
      } else if (kind === "md") {
        item.headings = buffer.toString("utf8").split(/\r?\n/u).filter(line => /^#+\s/u.test(line));
      } else if (kind === "pdf") {
        const result = spawnSync(pdfTool, ["-enc", "UTF-8", "-layout", name, "-"], { encoding: "utf8" });
        if (result.error) throw result.error;
        if (result.status !== 0) item.extractionError = result.stderr.trim();
        else item.linesWithText = result.stdout.split(/\r?\n/u).filter(line => /[\p{L}]/u.test(line)).map(line => line.trim());
      } else {
        await page.goto(pathToFileURL(name).href);
        item.dimensions = await page.locator("img").evaluate(el => [el.naturalWidth, el.naturalHeight]);
        assert(item.dimensions.every(size => size > 0), item.file);
      }
      inventory.push(item);
    }
    const counts = Object.fromEntries(["html", "md", "pdf", "png"]
      .map(kind => [kind, inventory.filter(item => item.kind === kind).length]));
    for (const engine of engines) assert(inventory.some(item => item.kind === "html" &&
      item.file.startsWith("03_engine_outputs/" + engine + "/")), engine);
    assert(counts.html >= 9 && counts.md >= 2 && counts.pdf > 0 && counts.png > 0);
    fs.writeFileSync(report, JSON.stringify({
      scope: "Inventory from a completed seven-engine simulation archive. Report titles and captions are not translation or layout acceptance. PDF text extraction does not verify rendering.",
      engines: state, counts, inventory
    }, null, 2) + "\n");
    console.log(JSON.stringify({ ...counts, pdfErrors: inventory.filter(item => item.extractionError).map(item => item.file) }));
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
