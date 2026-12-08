const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture, failureFixture] = process.argv.slice(2);
assert(failureFixture && new URL(url).hostname === "127.0.0.1");
const repo = path.join(__dirname, "..");
const source = fs.readFileSync(path.join(repo, "i18n/reviewed-gjam-fit-status-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const normalize = text => text.replace(/\r\n/gu, "\n");
const packs = locales.map((locale, i) => i ? JSON.parse(fs.readFileSync(path.join(repo, "www/studio-locale-" + locale + ".json"))) : {});

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], runs = [], checked = locales.map(locale => ({ locale, displayed: 0, states: [] }));
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    await page.evaluate(() => {
      studioNavigate("GJAM Workflow");
      document.querySelector('.tab-pane[data-value="GJAM Workflow"]').querySelectorAll(".accordion-button.collapsed")
        .forEach(btn => btn.click());
    });
    const change = async locale => {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(locale => document.documentElement.lang === locale &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === locale, locale);
    };
    const field = id => page.locator("#gjam_" + id);
    const check = async (status, note, expectedCheck, diagnostic, result) => {
      for (const [i, locale] of locales.entries()) {
        await change(locale);
        const pack = packs[i], label = key => pack[key] ?? key;
        const statusLabel = pack["status:" + status] ?? label(status);
        const lines = [label("Status") + ": " + statusLabel];
        if (note !== undefined) lines.push(typeof note === "number" ? messages[note][i] : label(note));
        if (!result) lines.push(label("Output folder") + ": " + label("None yet"), label("ZIP") + ": " + label("None yet"));
        await page.waitForFunction(lines => lines.every((text, j) =>
          document.getElementById("gjam_run_summary").textContent.split("\n")[j] === text), lines);
        if (expectedCheck !== undefined) {
          const expected = typeof expectedCheck === "number" ? [messages[expectedCheck][i]] : expectedCheck.map(file =>
            i ? label("Required file could not be read: {file}.").replace("{file}", file) : file + " is required and could not be read.");
          await page.waitForFunction(expected => expected.every(line =>
            document.getElementById("gjam_check_messages").textContent.split("\n").includes(line)), expected);
        }
        if (diagnostic !== undefined) {
          const pre = field("fit_diagnostic").locator("pre");
          await pre.evaluate(el => { el.closest("details").open = true; });
          assert.equal(normalize(await pre.textContent()), diagnostic);
        } else assert.equal(await field("fit_diagnostic").locator("pre").count(), 0);
        if (result) {
          const info = normalize(await field("run_summary").textContent()).replaceAll("\\", "/");
          assert(info.includes(result.name + ".zip"));
          assert(info.includes(label("Output folder") + ": ") && info.includes(label("ZIP") + ": "));
        }
        checked[i].displayed += Number(typeof note === "number") + Number(typeof expectedCheck === "number");
        checked[i].states.push(status);
      }
      if (result) assert.equal(sha(fs.readFileSync(result.zip)), result.sha256);
      await change("en");
    };
    await check("Waiting", undefined, 0);
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const run = async expected => {
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("gjam_run_summary")?.textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative), zip = path.join(out, name + ".zip");
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, expected, JSON.stringify(status));
      const result = { name, zip, sha256: sha(fs.readFileSync(zip)), file };
      runs.push({ name, status: expected, sha256: result.sha256 });
      return result;
    };
    const invalid = await run("check_failed");
    await check("check_failed", 2, ["Y.csv", "XData.csv"], undefined, invalid);
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const files = async dir => {
      await upload("Y_file", path.join(dir, "Y.csv"));
      await upload("X_file", path.join(dir, "XData.csv"));
    };
    const fill = async (id, text) => { await field(id).fill(text); await field(id).press("Tab"); };
    await files(fixture);
    await fill("formula", "~ x001");
    await fill("typeNames_text", "PA");
    await fill("ng", "600");
    await fill("burnin", "100");
    for (const id of ["PREDICTX", "do_predict", "do_sensitivity", "out_plots", "real_fit"]) await field(id).uncheck();
    const scaffold = await run("model_defined");
    assert(!fs.existsSync(scaffold.file("models/gjam_model.rds")));
    await check("model_defined", 3, undefined, undefined, scaffold);
    await field("real_fit").check();
    const fitted = await run("fitted");
    assert.match(fs.readFileSync(fitted.file("report/GJAM_report.html"), "utf8"), /GJAM workflow report/u);
    await check("fitted", undefined, 1, undefined, fitted);
    await files(failureFixture);
    await fill("typeNames_text", "FC");
    await fill("FCgroups", "1,1,1");
    const failed = await run("fit_failed");
    const transcript = normalize(fs.readFileSync(failed.file("diagnostics/GJAM_real_fit_stdout_stderr.txt"), "utf8")).replace(/\n$/u, "");
    const diagnostic = JSON.parse(fs.readFileSync(failed.file("diagnostics/engine_status.json"), "utf8")).errors.join("\n") +
      "\n\n" + transcript;
    assert.match(diagnostic, /not positive/u);
    await check("fit_failed", "Fitting failed. Open the original diagnostic log or download the diagnostic files.",
      undefined, diagnostic, failed);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]),
      checked, runs, errors }, null, 2) + "\n");
    console.log("Verified five GJAM states in all 15 locales, unchanged archive hashes and exact raw diagnostics.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
