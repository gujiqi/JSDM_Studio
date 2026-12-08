const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:38949";
const evidence = process.argv[3];
const workflows = {
  "Hmsc Workflow": ["engine-hmsc", {
    hmsc_Y_file: "response", hmsc_X_file: "predictor", hmsc_Tr_file: "trait",
    hmsc_study_file: "group", hmsc_coord_file: "coordinate", hmsc_phylo_file: "phylogeny",
    hmsc_newdata_file: "newdata", hmsc_newcoords_file: "newcoords", hmsc_nChains: "chain",
    hmsc_seed: "seed", hmsc_out_vp: "partition", hmsc_out_omega: "association",
    hmsc_distr: "family", hmsc_random_mode: "group",
    hmsc_use_XRRR: "reduced-rank", hmsc_XRRR_file: "predictor-matrix", hmsc_ncRRR: "rank-dimension",
    hmsc_XRRRScale: "scale", hmsc_varpart_order_raw: "order"
  }],
  "Hmsc-HPC Workflow": ["engine-hmschpc", {
    hmschpc_taxonomy_file: "phylogeny", hmschpc_coord_file: "coordinate",
    hmschpc_random_column: "group", hmschpc_samples: "mcmc"
  }],
  "jSDM Workflow": ["engine-jsdm", {
    jsdm_gamma_start: "start", jsdm_V_beta: "prior", jsdm_n_latent: "latent", jsdm_constrained_nchains: "chain"
  }],
  "GJAM Workflow": ["engine-gjam", {
    gjam_Y_file: "response", gjam_type_file: "family", gjam_effort_file: "visits"
  }],
  "spOccupancy Workflow": ["engine-spoccupancy", {
    spocc_y_file: "detection", spocc_occ_file: "occurrence", spocc_det_file: "detection",
    spocc_coords_file: "coordinate", spocc_do_predict: "prediction"
  }],
  "s-jSDM Workflow": ["engine-sjsdm", {
    sjsdm_env_file: "predictor", sjsdm_group_file: "group", sjsdm_spatial_file: "spatial",
    sjsdm_do_cov_cor: "association"
  }],
  "boral Workflow": ["engine-boral", {
    boral_distmat_file: "distance", boral_rowids_file: "group", boral_n_iteration: "mcmc"
  }],
  "Universal Benchmark": [null, {
    univ_empirical_y: "response", univ_empirical_new_x: "newdata", univ_empirical_test_y: "heldout",
    univ_empirical_visits: "detection", univ_hmsc_nChains: "chain", univ_spocc_n_burn: "mcmc"
  }]
};

const stages = ["inputs", "validation", "settings", "results"];

async function navigate(page, value) {
  await page.evaluate((tab) => window.studioNavigate(tab), value);
  const pane = page.locator(`.tab-pane.active[data-value="${value}"]`);
  await pane.waitFor();
  return pane;
}

async function checkVisibleIcons(pane) {
  await pane.evaluate((el) => new Promise((resolve) =>
    requestAnimationFrame(() => requestAnimationFrame(resolve))
  ));
  const problems = await pane.evaluate((el) => {
    return Array.from(el.querySelectorAll(".studio-icon")).flatMap((icon) => {
      if (!icon.getBoundingClientRect().width || icon.closest("details:not([open])")) return [];
      const used = icon.querySelector("svg use");
      return used?.getBBox().width > 0 ? [] : [icon.dataset.studioIcon];
    });
  });
  assert.deepEqual(problems, [], "Displayed icons must render real SVG geometry");
}

async function main() {
  const browser = await chromium.launch({
    executablePath: process.env.JSDM_BROWSER_PATH,
    args: ["--disable-background-networking"]
  });
  if (evidence) await fs.mkdir(evidence, { recursive: true });
  try {
    for (const width of [1440, 390, 320]) {
      const page = await browser.newPage({ viewport: { width, height: 900 } });
      const errors = [];
      const external = [];
      page.on("pageerror", (error) => errors.push(error.message));
      await page.route("**/*", (route) => {
        if (new URL(route.request().url()).origin === new URL(url).origin) return route.continue();
        external.push(route.request().url());
        return route.abort();
      });
      assert.equal((await page.goto(url)).status(), 200);
      await page.waitForFunction(() =>
        window.Shiny?.shinyapp?.isConnected() && !!document.querySelector(".studio-setting-icon svg"));
      const home = page.locator(".tab-pane.active[data-value=Home]");
      await checkVisibleIcons(home);
      assert.equal(await home.locator(".studio-flow-icon .studio-icon").count(), 0);
      assert.equal(await home.locator(".studio-platform-screen i").count(), 3);
      const logo = home.page().locator(".studio-brand img");
      assert(await logo.evaluate((img) => img.complete && img.naturalWidth > 0), "Missing app mark");
      assert.equal(await logo.getAttribute("src"), await page.locator('link[rel="icon"]').getAttribute("href"),
        "Navbar and browser favicon must use the same mark");
      if (evidence && width !== 320) {
        await page.screenshot({ path: path.join(evidence, `Home-${width}.png`), fullPage: true });
      }
      await home.getByRole("link", { name: "Hmsc", exact: true }).click();
      await page.locator('.tab-pane.active[data-value="Hmsc Workflow"]').waitFor();
      assert.equal(await page.locator("#main_nav .dropdown-menu.show").count(), 0);

      for (const [name, [engine, checks]] of Object.entries(workflows)) {
        const pane = await navigate(page, name);
        if (engine) {
          const overview = pane.locator(".studio-workflow-overview");
          const notes = overview.locator(".studio-workflow-notes");
          assert.equal(await overview.locator("h2").count(), 1);
          assert.equal(await overview.locator(".studio-engine-icon").getAttribute("data-studio-icon"), engine);
          assert(await overview.locator(".studio-workflow-requirement").isVisible());
          assert.equal(await pane.locator(".studio-workflow-form > .accordion-item > .show").count(), 1);
          assert(!(await notes.locator("ul").isVisible()));
          if (evidence && width !== 320) {
            await page.screenshot({ path: path.join(evidence, `Workflow-${engine.slice(7)}-${width}.png`) });
          }
          await notes.locator("summary").press("Enter");
          assert(await notes.locator("ul").isVisible(), `${name}: interpretation notes did not expand`);
          assert((await notes.locator("li").count()) >= 3);
          if (evidence && name === "jSDM Workflow" && width === 1440) {
            await overview.screenshot({ path: path.join(evidence, "jSDM-interpretation-notes.png") });
          }
          await notes.locator("summary").press("Enter");
          for (const stage of stages) {
            const target = pane.locator(`.studio-workflow-form > .accordion-item[data-value="${stage}"]`);
            const toggle = target.locator(":scope > .accordion-header > button");
            await overview.locator(`[data-workflow-stage="${stage}"]`).press("Enter");
            await target.locator(":scope > .accordion-collapse.show").waitFor({ state: "visible" });
            assert.equal(await toggle.getAttribute("aria-expanded"), "true");
            assert(await toggle.evaluate((button) => button === document.activeElement));
          }
          await pane.locator(".studio-workflow-form > .accordion-item > .accordion-header > button.collapsed")
            .evaluateAll((buttons) => buttons.forEach((button) => button.click()));
          await pane.locator(".studio-workflow-form .accordion-collapse.collapsing").first().waitFor({ state: "detached" });
        }
        for (const [id, role] of Object.entries(checks)) {
          const row = pane.locator(`[data-studio-control="${id}"]`);
          assert.equal(await row.locator(".studio-setting-icon").getAttribute("data-studio-icon"), role, id);
          assert.equal(await row.locator(".studio-setting-icon").count(), 1, id);
        }
        if (name === "Universal Benchmark") {
          await pane.locator('[data-studio-control="univ_empirical_test_y"]').evaluate((el) => {
            const optional = el.closest("details");
            if (optional) optional.open = true;
          });
        }
        if (name === "Hmsc-HPC Workflow") {
          await pane.locator("#hmschpc_data_table table").waitFor({ state: "visible" });
        }
        if (name === "Hmsc Workflow") {
          const mode = pane.locator("#hmsc_use_XRRR");
          const rank = pane.locator("#hmsc_ncRRR");
          assert(!(await rank.isVisible()));
          await mode.check();
          await rank.waitFor({ state: "visible" });
          await checkVisibleIcons(pane);
          assert.equal(await rank.inputValue(), "2");
          await rank.fill("3");
          assert.equal(await pane.locator("#hmsc_ncRRR_range").inputValue(), "3");
          await rank.fill("2");
          if (evidence && width !== 320) {
            await rank.blur();
            await pane.locator(".studio-subsettings").screenshot({ path: path.join(evidence, `Hmsc-reduced-rank-${width}.png`) });
            await pane.locator('[data-studio-control="hmsc_out_vp"]')
              .screenshot({ path: path.join(evidence, `Hmsc-variance-partition-${width}.png`) });
          }
          await mode.uncheck();
          await rank.waitFor({ state: "hidden" });
        }
        await checkVisibleIcons(pane);
        const aligned = await pane.locator(".studio-setting").evaluateAll((rows) => rows.every((row) => {
          if (!row.getBoundingClientRect().height || row.closest("details:not([open])")) return true;
          const a = row.querySelector(".studio-setting-icon").getBoundingClientRect();
          const b = row.querySelector(".studio-setting-label").getBoundingClientRect();
          if (Math.abs((a.top + a.bottom - b.top - b.bottom) / 2) > 5) return false;
          if (!row.classList.contains("studio-setting-toggle")) return true;
          const check = row.querySelector("input[type=checkbox]").getBoundingClientRect();
          const title = row.querySelector(".studio-setting-label > span").getBoundingClientRect();
          return title.right <= check.left && Math.abs((check.top + check.bottom - b.top - b.bottom) / 2) <= 5;
        }));
        assert(aligned, `${name}: label misalignment at ${width}px`);
        assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1),
          `${name}: horizontal overflow at ${width}px`);
        if (evidence && [1440, 390].includes(width) && name === "Hmsc Workflow") {
          const uploads = pane.locator('[data-studio-control="hmsc_Y_file"]');
          await uploads.evaluate((el) => window.scrollTo({
            top: window.scrollY + el.getBoundingClientRect().top - 20,
            behavior: "instant"
          }));
          await page.waitForFunction(() =>
            document.querySelector('[data-studio-control="hmsc_Y_file"]').getBoundingClientRect().top < 35
          );
          await page.screenshot({ path: path.join(evidence, `Hmsc-inputs-${width}.png`) });
        }
      }
      const guide = await navigate(page, "Engine Guide");
      await checkVisibleIcons(guide);
      if (evidence && width === 1440) {
        await page.screenshot({ path: path.join(evidence, "Engine-guide-1440.png"), fullPage: true });
      }
      const support = await navigate(page, "Support");
      await checkVisibleIcons(support);
      assert.equal(await page.locator("img[src^='param_'],img[src^='engine_'],.param-meaning-icon,.cmd-meaning-icon").count(), 0);
      assert.deepEqual(errors, []);
      assert.deepEqual(external, [], "Icon integration must work offline");
      const counts = await page.locator(".studio-setting").evaluateAll((rows) => ({
        rows: rows.length,
        unspecified: rows.filter((row) => row.querySelector(".studio-setting-icon").dataset.studioIcon === "setting")
          .map((row) => row.dataset.studioControl)
      }));
      if (evidence && width === 1440) {
        await fs.writeFile(path.join(evidence, "Field-role-inventory.json"), JSON.stringify(counts, null, 2));
      }
      await page.close();
      console.log(`ICONS_OK ${width}px, ${counts.rows} field rows`);
    }
  } finally {
    await browser.close();
  }
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
