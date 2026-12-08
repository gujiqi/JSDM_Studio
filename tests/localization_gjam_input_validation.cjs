const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const repo = path.join(__dirname, "..");
const source = fs.readFileSync(path.join(repo, "i18n/reviewed-gjam-input-validation-01.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const random = "group_原名", covariates = "cov_missing, cov_原名";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const checked = [], errors = [];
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
    await change("en");
    const field = id => page.locator("#gjam_" + id);
    const fill = async (id, text) => { await field(id).fill(text); await field(id).press("Tab"); };
    const upload = async (id, file) => {
      await field(id).setInputFiles(file);
      await page.locator("#gjam_" + id + "_progress .progress-bar").getByText("Upload complete", { exact: true })
        .waitFor({ state: "attached" });
    };
    const x = fs.readFileSync(path.join(fixture, "XData.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const xrows = x.length - 2;
    const yrows = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u).length - 1;
    await upload("Y_file", path.join(fixture, "Y.csv"));
    await upload("X_file", { name: "XData.csv", mimeType: "text/csv", buffer: Buffer.from(x.slice(0, -1).join("\n") + "\n") });
    await fill("formula", "~ x001");
    await fill("typeNames_text", "PA,FALSE_FAMILY");
    await fill("random", random);
    await fill("notStandard", covariates);
    await fill("ng", "600");
    await fill("burnin", "600");
    await field("USE_EFFORT").check();
    const before = new Set(fs.existsSync(path.join(stage, "output")) ? fs.readdirSync(path.join(stage, "output")) : []);
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("gjam_run_summary").textContent),
      undefined, { timeout: 180000 });
    const out = path.join(stage, "output");
    const name = fs.readdirSync(out).find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
    assert(name);
    const file = relative => path.join(out, name, relative);
    const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
    assert.equal(status.status, "check_failed");
    const diagnostics = fs.readFileSync(file("diagnostics/data_check_messages.csv"), "utf8");
    const raw = [
      "typeNames length must be 1 or equal to number of Y columns. Current length=2, Y columns=3.",
      "Invalid GJAM typeNames: FALSE_FAMILY. Allowed: PA, CON, CA, DA, FC, CC, OC, CAT",
      "random column '" + random + "' is not present in XData.",
      "notStandard contains columns not found in XData: " + covariates,
      messages[4][0], "Use effort is checked, but effort.csv was not uploaded.",
      "Y and XData row numbers differ: Y=" + yrows + ", XData=" + xrows + "."
    ];
    for (const line of raw) assert(diagnostics.includes(line), line);
    const zip = path.join(out, name + ".zip"), zipHash = sha(fs.readFileSync(zip));
    const variables = { types: 2, columns: 3, invalid: "FALSE_FAMILY", allowed: "PA, CON, CA, DA, FC, CC, OC, CAT", column: random };
    for (const [i, locale] of locales.entries()) {
      await change(locale);
      const pack = i ? JSON.parse(fs.readFileSync(path.join(repo, "www/studio-locale-" + locale + ".json"))) : {};
      const replace = (s, values) => s.replace(/\{(\w+)\}/gu, (_, key) => values[key]);
      const expected = i ? messages.map((row, j) => replace(row[i], j === 3 ? { columns: covariates } : variables))
        .concat(pack[raw[5]], replace(pack["Y and XData must have the same number of rows. Y: {yrows}; XData: {xrows}."], { yrows, xrows })) : raw;
      assert(expected.every(text => typeof text === "string" && text.length));
      await page.waitForFunction(expected => expected.every(line =>
        document.getElementById("gjam_check_messages").textContent.split("\n").includes(line)), expected);
      for (const [id, value] of [["typeNames_text", "PA,FALSE_FAMILY"], ["random", random], ["notStandard", covariates], ["burnin", "600"]])
        assert.equal(await field(id).inputValue(), value);
      checked.push({ locale, displayed: messages.length, messagesVerified: raw.length, identifiersIntact: true });
    }
    assert.equal(fs.readFileSync(file("diagnostics/data_check_messages.csv"), "utf8"), diagnostics);
    assert.equal(sha(fs.readFileSync(zip)), zipHash);
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]),
      checked, run: { name, status: status.status, rawMessages: raw, zipHash }, errors }, null, 2) + "\n");
    console.log("Verified seven live GJAM validation messages in all 15 locales and unchanged raw diagnostics.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
