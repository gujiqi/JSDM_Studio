const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const { chromium } = require("playwright");

async function main() {
  const [, , url, file] = process.argv;
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
    const failures = [];
    page.on("pageerror", (err) => failures.push(err.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    assert.equal(await page.locator("#studio-language option").count(), 15);
    const strings = new Set();
    const collect = async () => {
      for (const value of await page.evaluate(() => window.StudioLocalization.inventory())) strings.add(value);
    };
    await collect();
    for (const panel of ["Project", "Hmsc Workflow", "Hmsc-HPC Workflow", "jSDM Workflow", "GJAM Workflow",
      "spOccupancy Workflow", "s-jSDM Workflow", "boral Workflow", "Universal Benchmark"]) {
      await page.evaluate((value) => window.studioNavigate(value), panel);
      await page.waitForLoadState("networkidle");
      await collect();
    }
    assert.deepEqual(failures, []);
    assert(strings.size > 500);
    await fs.writeFile(file, JSON.stringify(Array.from(strings).sort(), null, 2) + "\n");
    console.log(`Inventoried ${strings.size} static and default dynamic interface strings.`);
  } finally {
    await browser.close();
  }
}

main().catch((error) => { console.error(error); process.exitCode = 1; });
