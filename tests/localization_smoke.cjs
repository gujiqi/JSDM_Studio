const assert = require("node:assert/strict");
const fs = require("node:fs/promises");
const path = require("node:path");
const { chromium } = require("playwright");

const url = process.argv[2] || "http://127.0.0.1:4282/";
const screenshots = process.argv[3];
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const expectedHome = ["Home", "首页", "Etusivu", "Accueil", "홈", "ホーム", "Inicio", "Início", "Startseite",
  "Главная", "الرئيسية", "मुखपृष्ठ", "প্রচ্ছদ", "Beranda", "Trang chủ"];

async function language(page, loc, id = "#studio-language") {
  await page.locator(id).selectOption(loc);
  await page.waitForFunction((expected) => document.documentElement.lang === expected, loc);
}

async function navigate(page, target) {
  await page.evaluate((target) => window.studioNavigate(target), target);
  await page.locator(`.tab-pane.active[data-value="${target}"]`).waitFor();
  await page.locator(`#main_nav a.active[data-value="${target}"]`).waitFor({ state: "attached" });
}

async function main() {
  const browser = await chromium.launch({
    executablePath: process.env.JSDM_BROWSER_PATH, args: ["--disable-background-networking"]
  });
  if (screenshots) await fs.mkdir(screenshots, { recursive: true });
  try {
    const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
    const errors = [], external = [];
    page.on("pageerror", (error) => errors.push(error.message));
    await page.route("**/*", (route) => {
      if (new URL(route.request().url()).origin === new URL(url).origin) return route.continue();
      external.push(route.request().url());
      return route.abort();
    });
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => document.documentElement.dataset.studioTextSize);
    const choices = await page.locator("#studio-language option").evaluateAll((elements) => elements.map((el) => el.value));
    assert.deepEqual(choices, locales);
    await page.locator("#studio-open-settings").click();
    await page.locator("#studio-reset-settings").click();
    await page.keyboard.press("Escape");
    assert(!(await page.locator("#studio-settings").isVisible()));
    const brand = page.locator(".navbar-brand img");
    const favicon = page.locator('link[rel="icon"]');
    assert.equal(await brand.getAttribute("src"), await favicon.getAttribute("href"));
    assert.match(await (await page.request.get(new URL(await brand.getAttribute("src"), url).href)).text(), /id="spores"/);

    await navigate(page, "Project");
    await page.locator(".studio-project-profile details > summary").click();
    await page.locator("#project_name").fill("Home 01");
    await page.locator("#project_n_responses").fill("42");
    await page.locator("#project_has_traits").check();
    await page.evaluate(() => {
      document.querySelector("#project_response_structure").selectize.setValue("single response type");
      document.querySelector("#project_response_family").selectize.setValue("binary");
    });
    const projectState = () => page.evaluate(() => ({
      response: document.querySelector("#project_response_family").selectize.getValue(),
      structure: document.querySelector("#project_response_structure").selectize.getValue(),
      n: document.querySelector("#project_n_responses").value,
      traits: document.querySelector("#project_has_traits").checked,
      name: document.querySelector("#project_name").value
    }));
    const state = await projectState();
    const review = new Set(["zh-CN", "fi", "fr", "ja", "ko", "ar"]);
    for (let i = 0; i < locales.length; ++i) {
      await language(page, locales[i]);
      assert.equal((await page.locator('#main_nav a[data-value="Home"]').textContent()).trim(), expectedHome[i]);
      assert.equal(await page.locator("#studio-settings-language").inputValue(), locales[i]);
      assert.deepEqual(await projectState(), state);
      assert.equal(await page.locator("html").getAttribute("dir"), locales[i] === "ar" ? "rtl" : "ltr");
      assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1),
        `Desktop overflow in ${locales[i]}`);
      if (screenshots && review.has(locales[i])) {
        await page.evaluate(() => window.scrollTo({ top: 0, behavior: "instant" }));
        await page.screenshot({ path: path.join(screenshots, `Project-${locales[i]}.png`) });
      }
      console.log("LANGUAGE_OK", locales[i]);
    }

    if (screenshots) {
      await language(page, "zh-CN");
      await navigate(page, "Home");
      await page.mouse.move(15, 10);
      await page.screenshot({ path: path.join(screenshots, "Home-zh-CN.png") });
      await page.locator("#studio-open-settings").click();
      await page.screenshot({ path: path.join(screenshots, "Settings-zh-CN.png") });
      await page.keyboard.press("Escape");
      await navigate(page, "Project");
    }

    await language(page, "fi");
    assert.equal(await page.evaluate(() => {
      const control = document.querySelector("#project_response_family").selectize;
      return control.options.binary[control.settings.labelField];
    }),
      "Binäärinen esiintyminen (0/1)");

    await navigate(page, "Hmsc Workflow");
    await page.locator("#hmsc_Y_file").setInputFiles({
      name: "Home.csv", mimeType: "text/csv", buffer: Buffer.from("site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\n")
    });
    const fileDisplay = '.studio-setting[data-studio-control="hmsc_Y_file"] input[type="text"]';
    await page.waitForFunction((selector) => document.querySelector(selector)?.value === "Home.csv", fileDisplay);
    const help = page.locator("#hmsc_Y_file-meaning");
    const originalHelp = "Use one row per sampling unit and one column per species or response.";
    await page.locator("#studio-open-settings").click();
    await language(page, "zh-CN", "#studio-settings-language");
    await page.locator("#studio-settings-size").selectOption("largest");
    await page.waitForFunction(() => document.documentElement.dataset.studioTextSize === "largest");
    await page.locator("#studio-settings-help").selectOption("english");
    await page.waitForFunction(() => document.documentElement.dataset.studioInlineHelp === "english");
    await page.waitForFunction(({ selector, prefix }) =>
      document.querySelector(selector)?.textContent.trim().startsWith(prefix),
      { selector: "#hmsc_Y_file-meaning", prefix: originalHelp }, { timeout: 5000 }).catch(async error => {
      throw new Error(`${error.message}\nEnglish-help text: ${await help.textContent()}`);
    });
    await page.locator("#studio-settings-help").selectOption("hidden");
    await help.waitFor({ state: "hidden" });
    await page.locator("#studio-settings-help").selectOption("translated");
    await help.waitFor({ state: "visible" });
    assert.equal(await page.locator(fileDisplay).inputValue(), "Home.csv");
    await page.waitForTimeout(250);
    await page.reload({ waitUntil: "networkidle" });
    await page.waitForFunction(() => document.documentElement.lang === "zh-CN");
    assert.equal(await page.locator("html").getAttribute("data-studio-text-size"), "largest");

    await page.setViewportSize({ width: 390, height: 844 });
    await language(page, "ar");
    await page.locator("#studio-open-settings").click();
    await page.locator("#studio-settings").waitFor();
    assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1));
    assert(await page.locator("#studio-settings").evaluate((node) => node.scrollWidth <= node.clientWidth + 1));
    if (screenshots) await page.screenshot({ path: path.join(screenshots, "Settings-ar-390.png") });
    await page.locator("#studio-reset-settings").click();
    await page.waitForFunction(() => document.documentElement.lang === "en");
    await page.keyboard.press("Escape");
    await page.setViewportSize({ width: 320, height: 750 });
    assert(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth + 1));
    // Use an uncached locale in a new page to exercise failure rather than switching via cache.
    const fresh = await browser.newPage();
    await fresh.route("**/studio-locale-zh-CN.json?*", (route) => route.abort());
    await fresh.goto(url, { waitUntil: "networkidle" });
    await fresh.waitForFunction(() => document.documentElement.dataset.studioTextSize);
    await fresh.locator("#studio-open-settings").click();
    await fresh.locator("#studio-settings-language").selectOption("zh-CN");
    await fresh.waitForFunction(() => document.querySelector("#studio-settings-status").textContent.includes("could not be loaded"));
    assert.equal(await fresh.locator("html").getAttribute("lang"), "en");
    await fresh.close();
    assert.deepEqual(errors, []);
    assert.deepEqual(external, []);
    console.log("LOCALIZATION_OK: all locales, input state, settings persistence, RTL, error fallback");
  } finally {
    await browser.close();
  }
}

main().catch((error) => { console.error(error); process.exitCode = 1; });
