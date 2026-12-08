const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:38949";
const output = process.argv[3];
const fixture = process.env.JSDM_EMPIRICAL_FIXTURE;
const engines = ["Hmsc", "Hmsc-HPC", "jSDM", "GJAM", "spOccupancy", "s-jSDM", "boral"];

async function navigate(page, value) {
  await page.evaluate((tab) => window.studioNavigate(tab), value);
  const pane = page.locator(`.tab-pane.active[data-value="${value}"]`);
  await pane.waitFor();
  await page.evaluate(() => new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve))));
  return pane;
}

async function expand(pane, name) {
  const button = pane.getByRole("button", { name: new RegExp(name) }).first();
  if (await button.getAttribute("aria-expanded") === "false") await button.click();
}

async function screenshot(page, name) {
  if (output) await page.screenshot({ path: path.join(output, name) });
}

async function main() {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  if (output) await fs.mkdir(output, { recursive: true });
  try {
    for (const [width, height] of [[1440, 900], [390, 844]]) {
      const page = await browser.newPage({ viewport: { width, height } });
      const errors = [];
      page.on("pageerror", (error) => errors.push(error.message));
      await page.goto(url);
      await page.waitForFunction(() => typeof window.studioNavigate === "function" && window.Shiny?.shinyapp?.isConnected());
      const project = await navigate(page, "Project");
      await project.locator(".studio-project-recs article").first().waitFor();
      assert.equal(await project.locator(".studio-project-recs article").count(), 7);
      await screenshot(page, `project-${width}.png`);
      const guide = await navigate(page, "Engine Guide");
      assert.equal(await guide.locator(".studio-guide-row").count(), 7);
      await screenshot(page, `engine-guide-${width}.png`);
      await guide.getByRole("link", { name: "Open workflow" }).first().click();
      await page.locator('.tab-pane.active[data-value="Hmsc Workflow"]').waitFor();
      for (const name of engines) {
        const pane = await navigate(page, name + " Workflow");
        const rows = pane.locator(".studio-setting");
        await rows.first().waitFor();
        const layout = await rows.evaluateAll((all) => {
          const seen = all.filter((row) => row.getBoundingClientRect().height > 0);
          return {
            overflow: document.documentElement.scrollWidth > innerWidth + 1,
            iconAlign: seen.every((row) => {
              const icon = row.querySelector(".studio-setting-icon").getBoundingClientRect();
              const label = row.querySelector(".studio-setting-label").getBoundingClientRect();
              return Math.abs((icon.top + icon.bottom) / 2 - (label.top + label.bottom) / 2) < 9;
            }),
            missing: all.filter((r) => !r.querySelector(".param-help")).map((r) => [
              r.querySelector("input:not([type=range]),textarea,select")?.id,
              r.querySelector(".studio-setting-label")?.textContent.trim()
            ])
          };
        });
        assert(!layout.overflow, `${name} overflows ${width}px`);
        assert(layout.iconAlign, `${name} has misaligned icons at ${width}px`);
        assert.deepEqual(layout.missing, [], `${name} settings without explanations`);
      }
      const hmsc = await navigate(page, "Hmsc Workflow");
      await hmsc.locator("#hmsc_study_file").setInputFiles({
        name: "studyDesign.csv", mimeType: "text/csv",
        buffer: Buffer.from("site_id,plot,year\na,p1,2020\nb,p1,2021\nc,p2,2020\nd,p2,2021\n")
      });
      await expand(hmsc, "HMSC random effects and spatial settings");
      await hmsc.getByRole("button", { name: "Add grouping level" }).click();
      await hmsc.getByRole("button", { name: "Add grouping level" }).click();
      const first = hmsc.locator("#hmsc_group_col_1");
      const second = hmsc.locator("#hmsc_group_col_2");
      await page.waitForFunction(() => document.querySelector("#hmsc_group_col_1")?.selectize?.options?.plot);
      await first.evaluate((el) => el.selectize.setValue("plot"));
      await second.evaluate((el) => el.selectize.setValue("year"));
      assert.equal(await first.inputValue(), "plot");
      assert.equal(await second.inputValue(), "year");
      assert.equal(await hmsc.locator("#hmsc_group_levels .studio-setting").count(), 2);
      await hmsc.getByRole("button", { name: "Add grouping level" }).scrollIntoViewIfNeeded();
      await screenshot(page, `hmsc-grouping-${width}.png`);
      await hmsc.locator("#hmsc_group_remove_1").click();
      await first.waitFor({ state: "detached" });
      assert.equal(await second.inputValue(), "year");
      const benchmark = await navigate(page, "Universal Benchmark");
      assert.equal(await benchmark.locator("#univ_data_source input:checked").inputValue(), "empirical");
      assert(await benchmark.locator("#univ_empirical_y").isVisible());
      assert(!(await benchmark.locator("#univ_generating_structure").isVisible()));
      const support = await navigate(page, "Support");
      assert.equal(await support.getByRole("link", { name: "Open feedback form" }).getAttribute("href"),
        "https://github.com/gujiqi/JSDM_Studio/issues/new");
      const compare = await navigate(page, "Compare Models");
      await compare.locator("#compare_hmsc_dir").fill(path.join(output || "JSDM-test", "missing-run"));
      await compare.getByRole("button", { name: "Inspect runs" }).click();
      await compare.getByText("missing_folder", { exact: true }).waitFor();
      assert.equal(await compare.getByText("check_failed", { exact: true }).count(), 0);
      assert(await compare.getByText("statistical comparability has not been verified", { exact: false }).isVisible());
      if (fixture && width === 1440) {
        const gjam = await navigate(page, "GJAM Workflow");
        const uploadY = gjam.locator("#gjam_Y_file");
        const uploadX = gjam.locator("#gjam_X_file");
        await uploadY.setInputFiles(path.join(fixture, "Y.csv"));
        await uploadX.setInputFiles(path.join(fixture, "XData.csv"));
        await expand(gjam, "GJAM data check");
        await gjam.getByRole("button", { name: "Check GJAM data" }).click();
        await page.waitForFunction(() => /Readable/.test(document.getElementById("gjam_data_table")?.textContent));
        const rows = (await fs.readFile(path.join(fixture, "XData.csv"), "utf8")).trimEnd().split(/\r?\n/);
        rows[1] = rows[1].replace(/^[^,]+/, "demo_wrong_site");
        await uploadX.setInputFiles({ name: "XData_mismatch.csv", mimeType: "text/csv", buffer: Buffer.from(rows.join("\n")) });
        await expand(gjam, "GJAM run and results");
        await gjam.getByRole("button", { name: "Run GJAM workflow" }).click();
        await page.waitForFunction(() => /Status:\s*check_failed/.test(document.getElementById("gjam_run_summary")?.textContent));
        assert((await gjam.locator("#gjam_check_messages").textContent()).includes("row IDs do not match"));
      }
      await navigate(page, "Universal Benchmark");
      await screenshot(page, `benchmark-${width}.png`);
      if (fixture && width === 1440) {
        for (const [id, file] of [["y", "Y.csv"], ["x", "XData.csv"], ["new_x", "newdata.csv"], ["test_y", "test_y.csv"]]) {
          await benchmark.locator(`#univ_empirical_${id}`).setInputFiles(path.join(fixture, file));
        }
        await benchmark.getByRole("button", { name: "Check observed data" }).click();
        await page.waitForFunction(() => /Independent test observations: Yes/.test(document.querySelector("#univ_data_summary")?.textContent));
        await expand(benchmark, "Run settings");
        await benchmark.locator("#univ_empirical_profile").evaluate((el) => el.selectize.setValue("quick"));
        await benchmark.getByRole("button", { name: /^Run benchmark$/ }).click();
        await page.waitForFunction(() => /Result mode: empirical/.test(document.querySelector("#univ_run_summary")?.textContent),
          null, { timeout: 240000 });
        const summary = await benchmark.locator("#univ_run_summary").innerText();
        const folder = summary.match(/^Master folder: (.+)$/m)[1].trim();
        const status = await fs.readFile(path.join(folder, "04_unified_standard_results", "engine_status_matrix.csv"), "utf8");
        for (const engine of engines.filter((x) => x !== "spOccupancy")) {
          assert(status.includes(`"${engine === "s-jSDM" ? "sjSDM" : engine}","fitted"`), status);
        }
        assert(status.includes('"spOccupancy","not_applicable"'), status);
        console.log(`EMPIRICAL_GUI_MASTER=${folder}`);
      }
      assert.deepEqual(errors, []);
      await page.close();
      console.log(`WORKBENCH_OK ${width}x${height}`);
    }
  } finally {
    await browser.close();
  }
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
