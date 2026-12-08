const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-seed-replay-01.psv"));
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
    const seed = "91023";
    await fill("seed", seed);
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("Hmsc-HPC Workflow");
      await page.locator("#hmschpc_seed-meaning").getByText(rows[0][i], { exact: true }).waitFor();
      await page.locator('.tab-pane.active .warn').getByText(rows[1][i], { exact: true }).waitFor();
      assert.equal(await field("seed").inputValue(), seed);
      assert.equal(await page.locator("label[for='hmschpc_seed_range'] [translate='no']").textContent(), "rngseed");
      checked.push({ locale, displayed: rows.length, protectedSeed: true });
    }
    await language("en");
    const upload = async (id, file) => {
      await field(id).setInputFiles(path.join(fixture, file));
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    };
    await upload("Y_file", "Y.csv");
    await upload("X_file", "XData.csv");
    for (const [id, value] of Object.entries({ samples: "6", transient: "10", thin: "1", chains: "1", XFormula: "~ x001" }))
      await fill(id, value);
    await choice("distribution", "probit");
    await field("out_plots").uncheck();
    await language("ja");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("hmschpc_run_summary")?.textContent || ""), null, { timeout: 180000 });
    const name = names().find(name => !before.has(name) && fs.existsSync(path.join(out, name, "diagnostics/engine_status.json")));
    assert(name);
    const original = path.join(out, name);
    const src = path.join(stage, "external_packages/hmsc-hpc-main/hmsc/run_gibbs_sampler.py");
    const python = path.join(stage, "runtimes/python310/python.exe");
    execFileSync(python, ["-c",
      "import ast,pathlib,sys; t=ast.parse(pathlib.Path(sys.argv[1]).read_text(encoding='utf-8')); f=next(n for n in t.body if isinstance(n,ast.FunctionDef) and n.name=='run_gibbs_sampler'); assert not any(isinstance(n,ast.Name) and n.id=='rng_seed' and isinstance(n.ctx,ast.Load) for n in ast.walk(f))",
      src], { stdio: "pipe" });
    const shaFile = file => crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
    const posteriorBefore = shaFile(path.join(original, "samples/posterior.h5"));
    const replay = fs.mkdtempSync(path.join(stage, "Independent replay "));
    for (const item of ["used_config.yml", "data", "workflow_scripts", "reproducible_script"])
      fs.cpSync(path.join(original, item), path.join(replay, item), { recursive: true });
    assert(!fs.existsSync(path.join(replay, "samples")));
    execFileSync(path.join(stage, "runtimes/R-4.5.3/bin/x64/Rscript.exe"), ["--vanilla",
      path.join(replay, "reproducible_script/run_this_HmscHPC_analysis.R")],
      { cwd: stage, stdio: "pipe", timeout: 120000 });
    const runs = [];
    for (const root of [original, replay]) {
      const read = file => fs.readFileSync(path.join(root, file), "utf8");
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      assert.equal(status.status, "fitted", JSON.stringify(status));
      assert.match(read("used_config.yml"), /^  seed: 91023\s*$/mu);
      assert.match(read("diagnostics/HmscHPC_sample.log"), /--rngseed 91023\b/u);
      for (const file of ["results/README_HmscHPC_results.txt", "report/Hmsc-HPC_report.html"]) {
        assert.match(read(file), /--rngseed is recorded but is not applied to individual chains/u);
        assert.match(read(file), /Identical posterior draws are not guaranteed/u);
      }
      const h5 = path.join(root, "samples/posterior.h5");
      const result = JSON.parse(execFileSync(python, ["-c",
        "import h5py,hashlib,json,sys; f=h5py.File(sys.argv[1]); print(json.dumps({'shape':f['Beta'].shape,'sha':hashlib.sha256(f['Beta'][:].tobytes()).hexdigest()}))",
        h5], { encoding: "utf8" }).trim());
      assert.deepEqual(result.shape.slice(0, 2), [1, 6]);
      runs.push({ root, posteriorBeta: result, seed: +seed, status: status.status, englishReports: true });
    }
    assert.equal(shaFile(path.join(original, "samples/posterior.h5")), posteriorBefore);
    assert.equal(shaFile(path.join(original, "used_config.yml")), shaFile(path.join(replay, "used_config.yml")));
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors,
      bundledSamplerSha256: shaFile(src), seedNotUsedByBundledChainLoop: true, originalUntouched: true }, null, 2) + "\n");
    console.log("Verified 15 locales, English seed disclosure, and an independent same-environment replay.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
