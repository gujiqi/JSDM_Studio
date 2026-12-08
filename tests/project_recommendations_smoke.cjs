const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:38949";
const screenshots = process.argv[3];

async function select(page, id, value) {
  await page.locator("#" + id).evaluate((el, choice) => el.selectize.setValue(choice), value);
}

async function leading(page, engines) {
  await page.waitForFunction((expected) =>
    document.querySelector(".studio-match-summary")?.dataset.leadingEngines === expected, engines);
}

async function match(page, engine, state, score) {
  await page.waitForFunction(([name, expected, points]) => {
    const row = [...document.querySelectorAll(".studio-match-row")].find((el) => el.dataset.engine === name);
    return row?.dataset.matchState === expected &&
      row.querySelector(".studio-match-score").textContent === points;
  }, [engine, state, score]);
}

async function main() {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  if (screenshots) await fs.mkdir(screenshots, { recursive: true });
  try {
    for (const width of [1440, 390, 320]) {
      const page = await browser.newPage({ viewport: { width, height: 900 } });
      const errors = [];
      page.on("pageerror", (error) => errors.push(error.message));
      assert.equal((await page.goto(url)).status(), 200);
      await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
      await page.getByRole("button", { name: "Open Project" }).click();
      await leading(page, "");
      await match(page, "Hmsc", "provisional", "6 pts");
      assert.equal(await page.locator(".studio-match-row").count(), 7);
      await select(page, "project_response_family", "binary");
      await leading(page, "Hmsc,jSDM");
      await page.locator("#project_has_traits").check();
      await page.locator("#project_has_phylogeny").check();
      await leading(page, "Hmsc");
      await match(page, "Hmsc", "direct", "10 pts");
      await match(page, "Hmsc-HPC", "alternative", "6 pts");
      const hmsc = page.locator('.studio-match-row[data-engine="Hmsc"]');
      await hmsc.getByText("Score details", { exact: true }).click();
      assert(await hmsc.getByText(/\+1 phylogeny/).isVisible());
      await hmsc.getByText("Score details", { exact: true }).click();
      await hmsc.getByRole("link", { name: "Open Hmsc workflow" }).click();
      await page.locator('.tab-pane.active[data-value="Hmsc Workflow"]').waitFor();
      await page.evaluate(() => window.studioNavigate("Project"));
      await leading(page, "Hmsc");
      await select(page, "question_template", "Phylogeny-informed community response");
      await match(page, "Hmsc", "direct", "9 pts");
      assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1));
      if (screenshots) {
        await page.evaluate(() => window.scrollTo({ top: 0, behavior: "instant" }));
        await page.screenshot({ path: path.join(screenshots, `Project-phylogeny-${width}.png`) });
      }
      await select(page, "question_template", "Mixed presence, count and continuous responses");
      await select(page, "project_response_structure", "mixed response types");
      await leading(page, "GJAM");
      await match(page, "GJAM", "direct", "8 pts");
      await match(page, "Hmsc", "not_applicable", "N/A");
      await match(page, "boral", "needs_input", "N/A");
      await select(page, "question_template", "Spatial occupancy with imperfect detection");
      await leading(page, "");
      await match(page, "spOccupancy", "needs_input", "N/A");
      await select(page, "project_response_structure", "detection-nondetection occupancy surveys");
      assert.equal(await page.locator("label[for='project_response_family-selectized']").isVisible(), false);
      await page.locator("#project_has_spatial").check();
      await leading(page, "spOccupancy");
      await match(page, "spOccupancy", "direct", "8 pts");
      const spocc = page.locator('.studio-match-row[data-engine="spOccupancy"]');
      await spocc.getByText("Choose spMsPGOcc", { exact: true }).waitFor();
      if (screenshots && width === 1440) {
        await page.evaluate(() => window.scrollTo({ top: 0, behavior: "instant" }));
        await page.screenshot({ path: path.join(screenshots, "Project-spatial-occupancy.png") });
      }
      await page.locator("#project_n_responses").fill("1");
      await spocc.getByText("Choose spPGOcc", { exact: true }).waitFor();
      await select(page, "question_template", "Temporal / multi-season occupancy");
      await leading(page, "");
      await match(page, "spOccupancy", "unavailable", "N/A");
      assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1));
      assert.deepEqual(errors, []);
      console.log(`PROJECT_UI_OK ${width}px: reactive scores, ties, responses, occupancy, and workflow link`);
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
