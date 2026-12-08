const assert = require("node:assert/strict");
const { execFileSync } = require("node:child_process");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const bytes = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-hmschpc-advanced-01.psv"));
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
    const values = { hmcleapfrog: "7", hmcthin: "0", samples: "5", transient: "8", thin: "1", chains: "1" };
    for (const [id, value] of Object.entries(values)) await fill(id, value);
    const flags = { update_beta_eta: true, save_eta: false, eager: true, profile: true };
    for (const [id, yes] of Object.entries(flags)) await field(id).setChecked(yes);
    const keys = ["tnlib","hmcleapfrog","hmcthin","update_beta_eta","save_eta","eager","profile"];
    await choice("tnlib", "scipy");
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await open("Hmsc-HPC Workflow");
      for (const [j, id] of keys.entries())
        await page.locator("#hmschpc_" + id + "-meaning").getByText(rows[j][i], { exact: true }).waitFor();
      for (const [id, value] of Object.entries(values)) assert.equal(await field(id).inputValue(), value);
      for (const [id, yes] of Object.entries(flags)) assert.equal(await field(id).isChecked(), yes);
      assert.equal(await field("tnlib").inputValue(), "scipy");
      checked.push({ locale, displayed: keys.length, flagsAndRawValuesPreserved: true });
    }
    await language("en");
    async function upload(key, name, data) {
      await field(key).setInputFiles(data ? { name, mimeType: "text/csv", buffer: Buffer.from(data) } : path.join(fixture, name));
      await field(key + "_progress").locator(".progress-bar").getByText("Upload complete", { exact: true }).waitFor({ state: "attached" });
    }
    await upload("Y_file", "Y.csv");
    await upload("X_file", "XData.csv");
    const sites = fs.readFileSync(path.join(fixture, "Y.csv"), "utf8").trimEnd().split(/\r?\n/u).slice(1).map(row => row.split(",")[0]);
    await upload("study_file", "studyDesign.csv", "site_id,plot\n" + sites.map((id, i) => id + ",plot_" + Math.floor(i / 4)).join("\n") + "\n");
    await fill("XFormula", "~ x001");
    await choice("distribution", "probit");
    await choice("random_mode", "iid");
    await field("run_sampler").check();
    await field("out_plots").uncheck();
    await language("de");
    const out = path.join(stage, "output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const runs = [];
    for (const backend of ["tf", "scipy"]) {
      await choice("tnlib", backend);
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
      assert(JSON.stringify(status.warnings).includes("runner forced --fse 1"));
      const log = fs.readFileSync(file("diagnostics/HmscHPC_sample.log"), "utf8");
      for (const key of ["--tnlib " + backend, "--hmcleapfrog 7", "--hmcthin 0", "--updbe 1", "--fse 1", "--profile 1", "--eager 1"])
        assert(log.includes(key), key);
      const trace = fs.readdirSync(file("logdir"), { recursive: true }).find(p => /\.xplane\.pb$/u.test(p));
      assert(trace && fs.statSync(file(path.join("logdir", trace))).size > 0, "TensorFlow trace");
      const details = JSON.parse(execFileSync(path.join(stage, "runtimes/python310/python.exe"), ["-c",
        "import h5py,hashlib,json,sys; f=h5py.File(sys.argv[1]); names=[]; f.visit(names.append); print(json.dumps({'beta':hashlib.sha256(f['Beta'][:].tobytes()).hexdigest(),'eta':[n for n in names if n.startswith('random_levels/') and n.endswith('/Eta') and isinstance(f[n],h5py.Dataset)]}))",
        file("samples/posterior.h5")], { encoding: "utf8" }).trim());
      assert(details.eta.length > 0, JSON.stringify(details));
      runs.push({ backend, locale: "de", name, ...details, trace });
    }
    const bundledSampler = path.join(stage, "external_packages/hmsc-hpc-main/hmsc/gibbs_sampler.py");
    execFileSync(path.join(stage, "runtimes/python310/python.exe"), ["-c",
      "import ast,pathlib,sys; t=ast.parse(pathlib.Path(sys.argv[1]).read_text(encoding='utf-8')); f=next(n for n in ast.walk(t) if isinstance(n,ast.FunctionDef) and n.name=='sampling_routine'); assert any(a.arg=='truncated_normal_library' for a in f.args.args); assert not any(isinstance(n,ast.Name) and n.id=='truncated_normal_library' for n in ast.walk(f))",
      bundledSampler], { stdio: "pipe" });
    for (const [i, locale] of locales.entries()) {
      await language(locale);
      await page.waitForFunction(text => document.getElementById("hmschpc_run_summary")?.textContent.split("\n").includes(text), rows[7][i]);
      checked[i].displayed++;
    }
    assert.deepEqual(errors, []);
    fs.writeFileSync(report, JSON.stringify({ sha256: crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages: rows.map(row => row[0]), checked, runs, errors,
      bundledSamplerSha256: crypto.createHash("sha256").update(fs.readFileSync(bundledSampler)).digest("hex"),
      backendArgumentUnusedInBundledRoutine: true }, null, 2) + "\n");
    console.log("Verified 15 locales, current backend limitation, Eta override, and profiling trace.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
