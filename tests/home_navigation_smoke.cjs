const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:38946";
const screenshotDirectory = process.argv[3];
const workflows = [
  "Hmsc Workflow", "Hmsc-HPC Workflow", "jSDM Workflow", "GJAM Workflow",
  "spOccupancy Workflow", "s-jSDM Workflow", "boral Workflow",
];

async function openNav(page) {
  const toggle = page.locator(".navbar .navbar-toggle, .navbar .navbar-toggler");
  if (await toggle.isVisible() && !(await page.locator("#main_nav").isVisible())) {
    await toggle.click();
    await page.locator("#main_nav").waitFor({ state: "visible" });
  }
}

async function navTab(page, value) {
  await openNav(page);
  await page.locator(`#main_nav a[data-value="${value}"]`).click();
  await page.locator(`.tab-pane.active[data-value="${value}"]`).waitFor();
}

async function main() {
  const browser = await chromium.launch({
    executablePath: process.env.JSDM_BROWSER_PATH,
    args: ["--disable-background-networking"],
  });
  if (screenshotDirectory) fs.mkdirSync(screenshotDirectory, { recursive: true });
  try {
    for (const [width, height] of [[1440, 900], [1920, 1080], [768, 900], [390, 844], [320, 750]]) {
      const page = await browser.newPage({ viewport: { width, height } });
      const errors = [];
      page.on("pageerror", (error) => errors.push(error.message));
      await page.route("**/*", (route) => {
        if (new URL(route.request().url()).origin === new URL(url).origin) return route.continue();
        return route.abort();
      });
      const response = await page.goto(url, { waitUntil: "networkidle" });
      assert.equal(response.status(), 200);
      await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
      const home = page.locator(".tab-pane.active[data-value=Home] main");
      assert.equal(await home.locator("h1").innerText(), "JSDM Studio");
      assert.deepEqual(await home.locator(".studio-platform strong").allTextContents(),
        ["Windows", "macOS", "Linux"]);
      assert.deepEqual(await home.locator(".studio-flow-step h3").allTextContents(),
        ["Upload", "Check", "Fit", "Diagnose", "Export"]);
      await home.locator(".studio-flow-icon svg").last().waitFor();
      assert.equal(await home.locator(".studio-flow-icon svg use").count(), 5);
      assert.equal(await home.locator(".studio-platform-screen i").count(), 3);
      assert.equal(await home.locator(".studio-home-engine").count(), 7);
      assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1));
      assert((await page.locator("#studio-flow-title").boundingBox()).y < height);
      if (screenshotDirectory) {
        await page.screenshot({ path: path.join(screenshotDirectory, `home-${width}.png`), fullPage: true });
      }
      if (width === 1440 || width === 390) {
        await page.getByRole("button", { name: "Open Project" }).click();
        await page.locator('.tab-pane.active[data-value="Project"]').waitFor();
        await navTab(page, "Home");
        await page.getByRole("button", { name: "Engine Guide" }).click();
        await page.locator('.tab-pane.active[data-value="Engine Guide"]').waitFor();
        const engines = width === 1440 ? workflows : [workflows[0]];
        for (const engine of engines) {
          await openNav(page);
          const menu = page.locator("#main_nav .dropdown-toggle").filter({ hasText: "Workflows" });
          if (await menu.getAttribute("aria-expanded") !== "true") await menu.click();
          await navTab(page, engine);
          await page.locator(`.tab-pane.active[data-value="${engine}"] input[type=file]`).first().waitFor();
        }
        for (const tab of ["Universal Benchmark", "Compare Models", "Guides", "Home"]) {
          await navTab(page, tab);
        }
      }
      assert.deepEqual(errors, []);
      console.log(`HOME_OK ${width}x${height}`);
      await page.close();
    }
  } finally {
    await browser.close();
  }
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
