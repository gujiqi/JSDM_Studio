const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:4291/";
const screenshots = process.argv[3];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const pages = [
  "Home", "Project", "Engine Guide", "Support", "Hmsc Workflow", "Hmsc-HPC Workflow",
  "jSDM Workflow", "GJAM Workflow", "spOccupancy Workflow", "s-jSDM Workflow",
  "boral Workflow", "Universal Benchmark", "Compare Models", "Guides"
];

async function navigate(page, value) {
  await page.evaluate((next) => window.studioNavigate(next), value);
  await page.locator('.tab-pane.active[data-value="' + value + '"]').waitFor();
}

function modelState() {
  return {
    file: document.querySelector('[data-studio-control="hmsc_Y_file"] input[type="text"]').value,
    formula: document.getElementById("hmsc_XFormula").value,
    family: document.getElementById("hmsc_distr").selectize.getValue(),
    options: Object.keys(document.getElementById("hmsc_distr").selectize.options).sort()
  };
}

async function run() {
  const browser = await chromium.launch({
    executablePath: process.env.JSDM_BROWSER_PATH,
    args: ["--disable-background-networking"]
  });
  if (screenshots) await fs.mkdir(screenshots, { recursive: true });
  try {
    const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
    const errors = [], external = [], badHttp = [], layout = [];
    page.on("pageerror", (error) => errors.push(error.message));
    page.on("response", (response) => {
      if (response.status() >= 400) badHttp.push(response.status() + " " + response.url());
    });
    await page.route("**/*", (route) => {
      const resource = new URL(route.request().url());
      if (resource.origin === new URL(url).origin) return route.continue();
      external.push(resource.href);
      return route.abort();
    });
    const response = await page.goto(url, { waitUntil: "networkidle" });
    assert.equal(response.status(), 200);
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected() &&
      typeof window.studioNavigate === "function" && document.documentElement.dataset.studioTextSize);
    const initial = await page.locator("#studio-language").inputValue();
    assert.deepEqual(await page.locator("#studio-language option").evaluateAll((options) =>
      options.map(({ value }) => value)), locales);
    await page.locator("#studio-language").selectOption("en");
    await page.waitForFunction(() => document.documentElement.lang === "en");

    await navigate(page, "Hmsc Workflow");
    const selection = page.waitForEvent("filechooser");
    await page.locator('[data-studio-control="hmsc_Y_file"] .btn-file').click();
    await (await selection).setFiles({
      name: "qa-occurrence.csv",
      mimeType: "text/csv",
      buffer: Buffer.from("site_id,sp_a,sp_b\ns1,1,0\ns2,0,1\n")
    });
    const settings = page.locator('.tab-pane.active button[data-bs-target]').filter({ hasText: "HMSC core model settings" });
    if (await settings.getAttribute("aria-expanded") === "false") await settings.click();
    await page.locator("#hmsc_XFormula").fill("~ temp + I(temp^2)");
    const before = await page.evaluate(modelState);
    assert.equal(before.file, "qa-occurrence.csv");
    assert.equal(before.formula, "~ temp + I(temp^2)");

    for (const locale of locales) {
      await page.locator("#studio-language").selectOption(locale);
      await page.waitForFunction((lang) => document.documentElement.lang === lang, locale);
      assert.equal(await page.locator("#studio-settings-language").inputValue(), locale);
      assert.equal(await page.locator("html").getAttribute("dir"), locale === "ar" ? "rtl" : "ltr");
      assert.deepEqual(await page.evaluate(modelState), before, "Model inputs changed in " + locale);
      if (locale === "ar") {
        await navigate(page, "jSDM Workflow");
        assert.equal(await page.locator(".tab-pane.active .studio-workflow-heading p")
          .evaluate((el) => getComputedStyle(el).unicodeBidi), "plaintext");
        await navigate(page, "Hmsc Workflow");
        const picker = page.waitForEvent("filechooser");
        await page.locator('[data-studio-control="hmsc_Y_file"] .btn-file').click();
        await picker;
      }
      const pack = locale === "en" ? {} : await page.request.get(new URL("studio-locale-" + locale + ".json", url).href)
        .then(async (res) => {
          assert.equal(res.status(), 200);
          const entries = await res.json();
          assert(Object.values(entries).every((value) => typeof value === "string" && value.trim() && !value.includes("\uFFFD")));
          return entries;
        });
      assert.equal(await page.locator("#studio-open-settings").getAttribute("aria-label"), pack.Settings || "Settings");

      for (const width of [1440, 390]) {
        await page.setViewportSize({ width, height: 900 });
        for (const value of pages) {
          await navigate(page, value);
          const view = await page.locator(".tab-pane.active").evaluate((el) => ({
            text: el.innerText,
            overflow: document.documentElement.scrollWidth - innerWidth
          }));
          assert(view.text.trim() && !view.text.includes("\uFFFD"), "Broken content in " + locale + " " + value);
          if (view.overflow > 1) layout.push([locale, width, value, view.overflow].join(" / "));
          if (screenshots && width === 390 && ["zh-CN", "ar", "bn"].includes(locale) && ["Project", "jSDM Workflow"].includes(value)) {
            await page.evaluate(() => window.scrollTo({ top: 0, behavior: "instant" }));
            await page.screenshot({ path: path.join(screenshots, locale + "-" + value.replaceAll(" ", "-") + ".png") });
          }
        }
        await page.locator("#studio-open-settings").click();
        const dialog = page.locator("#studio-settings");
        assert(await dialog.isVisible());
        assert(await dialog.evaluate((el) => el.scrollWidth <= el.clientWidth + 1), "Settings overflow in " + locale);
        await page.keyboard.press("Escape");
      }
      console.log("WORKFLOWS_OK", locale, pages.length * 2);
    }
    await page.locator("#studio-language").selectOption(initial);
    await page.waitForFunction((lang) => document.documentElement.lang === lang, initial);
    assert.deepEqual(await page.evaluate(modelState), before);
    assert.deepEqual(errors, []);
    assert.deepEqual(badHttp, []);
    assert.deepEqual(external, []);
    assert.deepEqual(layout, []);
    console.log("AUDIT_OK", locales.length * pages.length * 2, "page / locale / viewport combinations");
  } finally {
    await browser.close();
  }
}

run().catch((error) => { console.error(error); process.exitCode = 1; });
