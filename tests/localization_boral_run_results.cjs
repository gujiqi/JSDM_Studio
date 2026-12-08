const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(report && stage && fixture && new URL(url).hostname === "127.0.0.1");
const read = file => fs.readFileSync(path.join(__dirname, "..", file));
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const source = read("i18n/reviewed-boral-run-results-01.psv");
const messages = source.toString("utf8").split(/\r?\n/u).filter(line => line && !line.startsWith("#")).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const packs = locales.map(locale => locale === "en" ? {} : JSON.parse(read("www/studio-locale-" + locale + ".json")));
const checked = locales.map(locale => ({ locale, displayed: 0 }));

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({ viewport: { width: 1180, height: 800 } });
    const errors = [], runs = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("boral Workflow");
      const pane = document.querySelector('.tab-pane[data-value="boral Workflow"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button => button.click());
      pane.querySelectorAll("details").forEach(details => { details.open = true; });
    });
    const pane = page.locator('.tab-pane[data-value="boral Workflow"]');
    const change = async i => {
      await page.selectOption("#studio-language", locales[i]);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locales[i]);
    };
    const fill = async (id, value) => {
      await page.locator("#" + id).fill(value);
      await page.locator("#" + id).press("Tab");
    };
    const look = (i, j) => {
      assert.equal(packs[i][messages[j][0]] ?? messages[j][0], messages[j][i]);
      return messages[j][i];
    };
    const state = async (i, status) => {
      const prefix = (packs[i].Status ?? "Status") + ": " + (packs[i]["status:" + status] ?? packs[i][status] ?? status);
      await page.waitForFunction(prefix => document.getElementById("boral_run_summary")?.textContent.startsWith(prefix + "\n"), prefix);
    };
    const idle = async i => {
      await change(i);
      for (let j = 0; j < 10; j++) await pane.getByText(look(i, j), { exact: true }).waitFor();
      assert(await page.locator("#boral_download_disabled").isDisabled());
      assert.equal(await page.locator("#boral_download").count(), 0);
      assert.equal(await page.locator("#boral_download_disabled").getAttribute("aria-describedby"), "boral_download_availability");
      await state(i, "Waiting");
      const emptyTable = packs[i]["No data available in table"] ?? "No data available in table";
      await page.locator("#boral_files").getByText(emptyTable, { exact: true }).waitFor();
      for (const width of [390, 1180]) {
        await page.setViewportSize({ width, height: 800 });
        const bounds = await page.locator("#boral_download_disabled").boundingBox();
        assert(bounds && bounds.x >= -1 && bounds.x + bounds.width <= width + 1, locales[i] + " " + width);
      }
      checked[i].displayed = 10;
    };
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const beforeIdle = names();
    for (const i of locales.keys()) await idle(i);
    assert.deepEqual(names(), beforeIdle);
    const upload = async (id, file) => {
      await page.locator("#" + id).setInputFiles(file);
      await page.locator("#" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await change(0);
    await upload("boral_Y_file", path.join(fixture, "Y.csv"));
    await upload("boral_X_file", path.join(fixture, "XData.csv"));
    await page.locator("#boral_family").evaluate(el => el.selectize.setValue("binomial"));
    await fill("boral_formula_X", "~ x001");
    await page.locator("#boral_check").click();
    const activity = page.locator("#boral_activity");
    for (const i of locales.keys()) {
      await change(i);
      await page.waitForFunction(text => document.getElementById("boral_activity")?.textContent?.includes(text), look(i, 10));
      checked[i].displayed++;
    }

    const run = async (locale, expected) => {
      await change(locales.indexOf(locale));
      const old = new Set(names());
      const previous = (await page.locator("#boral_run_summary").textContent()).split("\n").at(-1);
      await page.locator("#boral_run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("boral_run_summary")?.textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !old.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const dir = path.join(out, name);
      const status = JSON.parse(fs.readFileSync(path.join(dir, "diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, expected, JSON.stringify(status));
      runs.push({ name, locale, expected });
      return { dir, status };
    };
    await page.locator("#boral_do_fit").uncheck();
    await run("ja", "model_defined");
    for (const i of locales.keys()) {
      await change(i);
      await state(i, "model_defined");
    }
    await page.locator("#boral_do_fit").check();
    for (const [id, value] of [["boral_n_burnin", "1000"], ["boral_n_iteration", "2100"], ["boral_n_thin", "5"]])
      await fill(id, value);
    await run("vi", "fitted");
    for (const i of locales.keys()) {
      await change(i);
      await state(i, "fitted");
    }
    await fill("boral_prior_type", "normal");
    const failed = await run("ar", "fit_failed");
    const errorText = fs.readFileSync(path.join(failed.dir, "diagnostics/boral_fit_error.txt"), "utf8").trim();
    assert.match(errorText, /must each have four values/u);
    assert((await page.locator("#boral_log").textContent()).includes(errorText));
    const raw = await page.locator("#boral_log").textContent();
    for (const i of locales.keys()) {
      await change(i);
      const prefix = (packs[i].Status ?? "Status") + ": " + (packs[i]["status:fit_failed"] ?? "fit_failed");
      await page.waitForFunction(({ prefix, help }) => {
        const text = document.getElementById("boral_run_summary")?.textContent;
        return text?.startsWith(prefix + "\n") && text.includes(help);
      }, { prefix, help: look(i, 13) });
      const outputFolder = (await page.locator("#boral_run_summary").textContent()).split("\n")
        .find(line => line.startsWith((packs[i]["Output folder"] ?? "Output folder") + ": "))
        .replace(/^.*?: /u, "");
      const event = look(i, 11).replace("{folder}", outputFolder);
      await page.waitForFunction(text => document.getElementById("boral_activity")?.textContent?.includes(text), event);
      assert.equal(await page.locator("#boral_log").textContent(), raw, locales[i]);
      await page.locator("#boral_download").getByText(look(i, 2), { exact: true }).waitFor();
      checked[i].displayed += 2;
    }
    runs.at(-1).rawError = errorText;
    await change(0);
    await upload("boral_Y_file", { name: "Y.csv", mimeType: "text/csv", buffer: Buffer.from("species\ninvalid\n") });
    const badData = await run("vi", "check_failed");
    const hashes = {};
    for (const i of locales.keys()) {
      await change(i);
      await state(i, "check_failed");
      const event = look(i, 12).replace("{folder}", badData.dir.replaceAll("\\", "/"));
      const displayed = await activity.textContent();
      if (!displayed.includes(event)) {
        const prefix = look(i, 12).split("{folder}")[0];
        await page.waitForFunction(prefix => document.getElementById("boral_activity")?.textContent.includes(prefix), prefix);
      }
      assert(!(await page.locator("#boral_run_summary").textContent()).includes(look(i, 13)));
      checked[i].displayed++;
      if (["en", "ar", "vi"].includes(locales[i])) {
        const event = page.waitForEvent("download");
        await page.locator("#boral_download").click();
        const file = await event;
        hashes[locales[i]] = sha(fs.readFileSync(await file.path()));
        assert.equal(hashes[locales[i]], sha(fs.readFileSync(badData.dir + ".zip")));
      }
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({
      sha256: sha(source), sourceMessages: messages.map(row => row[0]), checked, runs, diagnosticZipHashes: hashes, errors
    }, null, 2) + "\n");
    console.log("Verified boral run and download interface in 15 locales across four real run states.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
