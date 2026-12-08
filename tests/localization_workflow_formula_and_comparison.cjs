const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-priority-workflow-prose-03.psv"));
const rows = source.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({viewport:{width:1180,height:800}});
    const checked = [], errors = [], runs = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url, {waitUntil:"networkidle"});
    await page.waitForFunction(() => window.Shiny?.shinyapp?.isConnected());
    const open = async tab => {
      await page.evaluate(async tab => {
        studioNavigate(tab);
        const pane = document.querySelector('.tab-pane[data-value="' + tab + '"]');
        for (let i = 0; i < 8; i++) {
          pane.querySelectorAll("details:not([open])").forEach(node => node.open = true);
          pane.querySelectorAll(".accordion-button.collapsed").forEach(node => node.click());
          if (!pane.querySelector(".accordion-button.collapsed,.accordion-collapse.collapsing")) break;
          await new Promise(resolve => setTimeout(resolve,100));
        }
      },tab);
      return page.locator('.tab-pane.active[data-value="' + tab + '"]');
    };
    const language = async locale => {
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l => document.documentElement.lang === l &&
        Shiny.shinyapp.$inputValues.studio_ui_locale === l, locale);
    };
    const field = id => page.locator("#jsdm_" + id);
    const fill = async (id,value) => {await field(id).fill(value); await field(id).press("Tab");};
    const waitCheck = (text, present = true) => page.waitForFunction(({text,present}) => {
      const contents = document.getElementById("jsdm_check_messages")?.textContent;
      return contents && contents.includes(text) === present;
    },{text,present});
    await language("en");
    await open("jSDM Workflow");
    await field("model_type").evaluate(el => el.selectize.setValue("binomial_probit"));
    await field("constrained_latent").uncheck();
    await field("include_intercept").uncheck();
    await fill("site_formula","~ 0 + x001");
    await fill("n_latent","2");
    for (const [id,file] of [["Y_file","Y.csv"],["X_file","XData.csv"]]) {
      await field(id).setInputFiles(path.join(fixture,file));
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    }
    await field("check").click();
    await page.waitForFunction(() => {
      const value = document.getElementById("jsdm_check_messages")?.textContent.trim();
      return value && !value.includes("not been checked yet");
    });
    await waitCheck(rows[4][0], false);
    await waitCheck(rows[1][0]);
    await field("constrained_latent").check();
    await field("check").click();
    await waitCheck(rows[4][0]);
    const out = path.join(stage,"output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    async function run() {
      const before = new Set(names());
      const last = (await field("run_summary").textContent()).split("\n").at(-1);
      await field("run").click();
      await page.waitForFunction(last => {
        const next = document.getElementById("jsdm_run_summary")?.textContent.split("\n").at(-1);
        return next !== last && /\.zip\s*$/u.test(next);
      },last,{timeout:180000});
      const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out,n,"diagnostics/engine_status.json")));
      assert(name);
      const root = path.join(out,name);
      const read = file => fs.readFileSync(path.join(root,file),"utf8");
      const status = JSON.parse(read("diagnostics/engine_status.json"));
      runs.push({root,status:status.status});
      return {read,status};
    }
    const rejected = await run();
    assert.equal(rejected.status.status,"check_failed");
    assert(rejected.read("diagnostics/data_check_messages.csv").includes(rows[4][0]));
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      await open("jSDM Workflow");
      for (const [id,k] of [["jsdm_constrained_latent",0],["jsdm_include_intercept",1]])
        await page.locator("#" + id + "-meaning").getByText(rows[k][i],{exact:true}).waitFor();
      await waitCheck(rows[4][i]);
      await waitCheck(rows[1][i]);
      assert.equal(await field("model_type").inputValue(),"binomial_probit");
      assert.equal(await field("site_formula").inputValue(),"~ 0 + x001");
      assert(await field("constrained_latent").isChecked());
      assert(!(await field("include_intercept").isChecked()));
      await open("s-jSDM Workflow");
      await page.locator("#sjsdm_env_formula-meaning").getByText(rows[2][i],{exact:true}).waitFor();
      const bench = await open("Universal Benchmark");
      await bench.getByText(rows[3][i],{exact:true}).waitFor();
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      await page.locator(selector).last().waitFor();
      const query = page.locator("#parameter_dictionary_table .dataTables_filter input");
      for (const [id,k] of [["jsdm_constrained_latent",0],["jsdm_include_intercept",1],["sjsdm_env_formula",2]]) {
        await query.fill(id);
        await page.waitForFunction(({selector,id,expected}) =>
          [...document.querySelectorAll(selector + " tbody tr")].some(row =>
            row.cells[1]?.textContent === id && row.cells[3]?.textContent === expected),
        {selector,id,expected:rows[k][i]});
      }
      checked.push({locale,displayed:rows.length,preservedFormulaAndModel:true,parameterIndex:true});
    }
    await language("en");
    await open("jSDM Workflow");
    const response = fs.readFileSync(path.join(fixture,"Y.csv"),"utf8").trimEnd().split(/\r?\n/u);
    await field("Y_file").setInputFiles({name:"Y.csv",mimeType:"text/csv",buffer:Buffer.from(
      response.map((line,i) => line + (i ? "," + Number(i % 5 === 1 || i % 5 === 4) : ',"sp00004"')).join("\n") + "\n")});
    await field("Y_file_progress").locator(".progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    await fill("site_formula","~ x001");
    await field("include_intercept").check();
    await field("check").click();
    await waitCheck(rows[4][0],false);
    await waitCheck(rows[1][0],false);
    const accepted = await run();
    assert.equal(accepted.status.status,"fitted",JSON.stringify(accepted.status));
    assert.doesNotMatch(JSON.stringify(accepted.status.warnings), /no fitted posterior/u);
    assert.match(accepted.read("report/jSDM_report.html"), /binomial_probit_sp_constrained/u);
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({sha256:crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages:rows.map(r => r[0]),checked,errors,runs},null,2)+"\n");
    console.log("Verified formulas and comparison help in 15 locales and both constrained-probit outcomes.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
