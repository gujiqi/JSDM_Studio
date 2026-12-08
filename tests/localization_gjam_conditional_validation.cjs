const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const repo = path.join(__dirname, "..");
const source = fs.readFileSync(path.join(repo, "i18n/reviewed-gjam-input-validation-02.psv"));
const messages = source.toString("utf8").trimEnd().split(/\r?\n/u).slice(1).map(line => line.split("|"));
const locales = ["en", "zh-CN", "fi", "fr", "ko", "ja", "es", "pt-BR", "de", "ru", "ar", "hi", "bn", "id", "vi"];
const sha = bytes => crypto.createHash("sha256").update(bytes).digest("hex");
const missingPredictor = "cov_原名";
const groupHeaders = ["FCgroups", "CCgroups"];
const holdout = "holdoutIndex.csv contains row indices outside 1:nrow(Y).";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], runs = [], checked = locales.map(locale => ({ locale, displayed: 0, messagesVerified: 0 }));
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
    const csv = (name, text) => ({ name, mimeType: "text/csv", buffer: Buffer.from(text) });
    const y = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u);
    const first = y[1].split(",");
    first[1] = "1.1";
    y[1] = first.join(",");
    await upload("Y_file", csv("Y.csv", y.join("\n") + "\n"));
    await upload("X_file", path.join(fixture, "XData.csv"));
    await upload("holdout_file", csv("holdoutIndex.csv", "index\n999\n"));
    await fill("formula", "~ " + missingPredictor);
    await fill("typeNames_text", "FC,FC,CC");
    await fill("FCgroups", "0,not_an_integer,0");
    await fill("CCgroups", "0,0,0");
    await field("do_traits").check();
    const out = path.join(stage, "output");
    const names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const render = (s, values) => s.replace(/\{(\w+)\}/gu, (_, key) => values[key]);
    for (const phase of ["missing trait files", "mismatched trait rows"]) {
      const second = phase === "mismatched trait rows";
      if (second) {
        await upload("trait_spec_file", csv("specByTrait.csv", "species_id,height\nsp00001,10\nsp00002,20\n"));
        await upload("trait_types_file", csv("traitTypes.csv", "typeName\nCON\n"));
        await fill("FCgroups", "1,1,0");
        await fill("CCgroups", "1,1");
      }
      const group = groupHeaders[Number(second)];
      const expectedRows = second ? [
        [1, group + " must have one integer value per Y column.", { parameter: group }], [5, messages[5][0], {}]
      ] : [
        [0, "GJAM formula variables missing from data: " + missingPredictor, { columns: missingPredictor }],
        [1, group + " must have one integer value per Y column.", { parameter: group }],
        [2, "CC response columns need positive CCgroups values.", { type: "CC", parameter: "CCgroups" }],
        [3, messages[3][0], {}], [4, messages[4][0], {}]
      ];
      const before = new Set(names()), previous = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(previous => {
        const last = document.getElementById("gjam_run_summary").textContent.split("\n").at(-1);
        return last !== previous && /\.zip\s*$/u.test(last);
      }, previous, { timeout: 180000 });
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out, n, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "check_failed");
      const diagnostics = fs.readFileSync(file("diagnostics/data_check_messages.csv"));
      for (const raw of expectedRows.map(row => row[1]).concat(holdout)) assert(diagnostics.toString("utf8").includes(raw), raw);
      const zip = path.join(out, name + ".zip"), zipHash = sha(fs.readFileSync(zip));
      for (const [i, locale] of locales.entries()) {
        await change(locale);
        const pack = i ? JSON.parse(fs.readFileSync(path.join(repo, "www/studio-locale-" + locale + ".json"))) : {};
        const expected = expectedRows.map(([j, raw, vars]) => i ? render(messages[j][i], vars) : raw).concat(pack[holdout] ?? holdout);
        const stale = second ? messages[4][i] : messages[5][i];
        await page.waitForFunction(({ expected, stale }) => {
          const lines = document.getElementById("gjam_check_messages").textContent.split("\n");
          return expected.every(line => lines.includes(line)) && !lines.includes(stale);
        }, { expected, stale });
        assert.equal(await field("formula").inputValue(), "~ " + missingPredictor);
        assert.equal(await field("FCgroups").inputValue(), second ? "1,1,0" : "0,not_an_integer,0");
        assert.equal(await field("CCgroups").inputValue(), second ? "1,1" : "0,0,0");
        checked[i].displayed += expectedRows.filter(([j]) => !second || j !== 1).length;
        checked[i].messagesVerified += expected.length;
      }
      assert.deepEqual(fs.readFileSync(file("diagnostics/data_check_messages.csv")), diagnostics);
      assert.equal(sha(fs.readFileSync(zip)), zipHash);
      runs.push({ phase, name, status: status.status, zipHash, raw: expectedRows.map(row => row[1]).concat(holdout) });
      await change("en");
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: sha(source), sourceMessages: messages.map(row => row[0]), checked, runs, errors }, null, 2) + "\n");
    console.log("Verified two real GJAM conditional validation runs in all 15 locales.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
