const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-sampler-01.psv"));
const rows = bytes.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage();
    const errors = [], checked = [];
    page.on("pageerror", error => errors.push(error.message));
    await page.goto(url, { waitUntil: "networkidle" });
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const field = key => page.locator("#hmschpc_" + key);
    async function language(locale) {
      await page.selectOption("#studio-language", locale);
      await page.waitForFunction(l => document.documentElement.lang === l && Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    }
    async function open(tab) {
      const pane = page.locator('.tab-pane[data-value="' + tab + '"]');
      await page.evaluate(tab => studioNavigate(tab), tab);
      await pane.waitFor();
      await pane.evaluate(async el => {
        for (let i = 0; i < 8; i++) {
          el.querySelectorAll("details:not([open])").forEach(node => node.open = true);
          el.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
          if (!el.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
          await new Promise(resolve => setTimeout(resolve, 100));
        }
      });
    }
    await language("en");
    await open("Hmsc-HPC Workflow");
    const fill = async (id, value) => { await field(id).fill(value); await field(id).press("Tab"); };
    const choice = (id, code) => field(id).evaluate((el, value) => el.selectize.setValue(value), code);
    const values = { samples: "6", transient: "12", thin: "2", chains: "2", verbose: "4" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    await fill("chains_to_run", "9");
    await choice("precision", "32");
    await field("check").click();
    const shared = [
      ["samples", "Posterior draws retained per chain after burn-in and thinning."],
      ["transient", "Initial MCMC iterations discarded before collecting posterior draws."],
      ["thin", "Number of MCMC iterations between saved draws. At 1, every draw after burn-in is saved. A larger interval reduces storage but does not improve chain mixing."]
    ];
    const keys = ["chains","chains_to_run","verbose","precision"];
    const checkOutput = (text, visible) => page.waitForFunction(({text, visible}) =>
      document.getElementById("hmschpc_check_messages")?.textContent.split("\n").includes(text) === visible, {text, visible});
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("Hmsc-HPC Workflow");
      const pack = locale === "en" ? {} : require("../www/studio-locale-" + locale + ".json");
      for (const [j, id] of keys.entries())
        await page.locator("#hmschpc_" + id + "-meaning").getByText(rows[j][i], { exact: true }).waitFor();
      for (const [id, text] of shared)
        await page.locator("#hmschpc_" + id + "-meaning").getByText(pack[text] ?? text, { exact: true }).waitFor();
      await checkOutput(rows[4][i], true);
      for (const [id, value] of Object.entries(values)) {
        assert.equal(await field(id).inputValue(), value);
        await page.locator("label[for='hmschpc_" + id + "_range'] [translate='no']").getByText(id, { exact: true }).waitFor();
      }
      assert.equal(await field("chains_to_run").inputValue(), "9");
      assert.equal(await field("precision").inputValue(), "32");
      checked.push({ locale, displayed: rows.length, sharedHelp: shared.length, protectedInputs: true });
    }
    await language("en");
    await checkOutput(rows[4][0], true);
    const invalid = ["9", "0,typo", "1.5", "1,"];
    for (const input of invalid) {
      await fill("chains_to_run", "1");
      await field("check").click();
      await checkOutput(rows[4][0], false);
      await fill("chains_to_run", input);
      await field("check").click();
      await checkOutput(rows[4][0], true).catch(async cause => {
        throw Error(input + ": " + await field("check_messages").textContent(), { cause });
      });
    }
    const upload = async (id, file) => {
      await field(id).setInputFiles(path.join(fixture, file));
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    };
    await upload("Y_file", "Y.csv");
    await upload("X_file", "XData.csv");
    await fill("XFormula", "~ x001");
    await choice("distribution", "probit");
    await field("out_plots").uncheck();
    await field("run_sampler").check();
    await language("pt-BR");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const runs = [];
    for (const [selected, precision, expected] of [["1","32",[1]], ["","64",[0,1]]]) {
      await fill("chains_to_run", selected);
      await choice("precision", precision);
      const before = new Set(names()), previous = await field("run_summary").textContent();
      await field("run").click();
      await page.waitForFunction(previous => {
        const text = document.getElementById("hmschpc_run_summary")?.textContent || "";
        return text !== previous && /\.zip\s*$/u.test(text);
      }, previous, { timeout: 180000 });
      const name = names().find(name => !before.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
      assert(name);
      const file = relative => path.join(out, name, relative);
      const status = JSON.parse(fs.readFileSync(file("diagnostics/engine_status.json"), "utf8"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      const log = fs.readFileSync(file("diagnostics/HmscHPC_sample.log"), "utf8");
      assert(log.includes("fp=" + precision));
      assert(log.includes("Running TF Gibbs sampler for " + expected.length + " chains with indices [" + expected.join(", ") + "]"));
      const verified = execFileSync(path.join(stage, "runtimes/python310/python.exe"), [
        "-c", "import h5py,json,sys; f=h5py.File(sys.argv[1]); print(json.dumps({'shape':f['Beta'].shape,'dtype':str(f['Beta'].dtype)}))",
        file("samples/posterior.h5")], { encoding: "utf8" });
      const beta = JSON.parse(verified.trim());
      assert.deepEqual(beta.shape.slice(0, 2), [expected.length, 6]);
      runs.push({ locale: "pt-BR", name, precision: +precision, chains: expected, posteriorBeta: beta });
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, invalid, runs, errors }, null, 2) + "\n");
    console.log("Verified 15 locales and real Hmsc-HPC runs for selected and all chains.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
