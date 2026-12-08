const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-gjam-grouping-progress-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = locales.map(locale => ({ locale, displayed: 0, invalidNames: [], progress: [] }));
    const errors = [], runs = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("GJAM Workflow");
      document.querySelector('.tab-pane[data-value="GJAM Workflow"]').querySelectorAll(".accordion-button.collapsed")
        .forEach(btn => btn.click());
      window.gjamProgressObserved = [];
      new MutationObserver(() => {
        for (const msg of document.querySelectorAll(".shiny-progress .progress-message, .shiny-notification .progress-message")) {
          if (msg.getClientRects().length) window.gjamProgressObserved.push(msg.textContent.trim());
        }
      }).observe(document.body, { subtree: true, childList: true, characterData: true, attributes: true });
    });
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#gjam_" + id);
    const fill = async (id, value) => { await field(id).fill(value); await field(id).press("Tab"); };
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    await change("en");
    await upload("Y_file", path.join(fixture, "Y.csv"));
    const orig = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const data = name => orig.map((line, i) => line + "," + (i ? ["north", "south", "west"][i % 3] : name)).join("\n") + "\n";
    const x = async name => upload("X_file", { name: "XData.csv", mimeType: "text/csv", buffer: Buffer.from(data(name)) });
    await fill("formula", "~ x001");
    await fill("typeNames_text", "PA");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["out_plots", "PREDICTX", "do_predict", "do_sensitivity"]) await field(id).uncheck();
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const run = async expected => {
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await page.evaluate(() => { window.gjamProgressObserved.length = 0; });
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("gjam_run_summary").textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const read = relative => fs.readFileSync(path.join(out, name, relative));
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, expected, JSON.stringify(status));
      const evidence = { name, status: expected, zipHash: sha(fs.readFileSync(path.join(out, name + ".zip"))) };
      return { read, evidence };
    };
    for (const column of ["group_id", "group-id"]) {
      await change("en");
      await x(column);
      await fill("random", column);
      const { read, evidence } = await run("check_failed");
      const raw = messages[0][0].replace("{column}", column);
      assert(read("diagnostics/data_check_messages.csv").toString("utf8").includes(raw));
      assert.deepEqual(await page.evaluate(() => window.gjamProgressObserved), []);
      for (const [i, locale] of locales.entries()) {
        await change(locale);
        await page.waitForFunction(text => document.getElementById("gjam_check_messages").textContent.split("\n").includes(text),
          messages[0][i].replace("{column}", column));
        assert.equal(await field("random").inputValue(), column);
        checked[i].invalidNames.push(column);
      }
      assert.equal(sha(fs.readFileSync(path.join(out, evidence.name + ".zip"))), evidence.zipHash);
      runs.push({ ...evidence, column });
    }
    await change("en");
    await x("grp");
    await fill("random", "grp");
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      for (const [real, status] of [[false, "model_defined"], [true, "fitted"]]) {
        await field("real_fit").setChecked(real);
        const { read, evidence } = await run(status);
        const progress = await page.evaluate(() => [...new Set(window.gjamProgressObserved)]);
        const label = messages[real ? 1 : 2][i];
        assert(progress.includes(label), JSON.stringify({ locale, status, label, progress }));
        if (real) assert.match(read("report/GJAM_report.html").toString("utf8"), /GJAM workflow report/u);
        checked[i].progress.push(status);
        runs.push({ ...evidence, locale, label });
      }
      checked[i].displayed = messages.length;
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]),
      checked, runs, errors }, null, 2) + "\n");
    console.log("Verified GJAM grouping diagnostics and visible live/scaffold progress in all 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
