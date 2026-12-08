const assert = require("node:assert/strict");
const crypto = require("node:crypto");
const fs = require("node:fs");
const path = require("node:path");
const { chromium } = require("playwright");

const [url, report, stage, fixture] = process.argv.slice(2);
assert(fixture && new URL(url).hostname === "127.0.0.1");
const source = fs.readFileSync(path.join(__dirname, "../i18n/reviewed-priority-workflow-prose-02.psv"));
const rows = source.toString("utf8").split(/\r?\n/u).filter(s => s && !s.startsWith("#")).map(s => s.split("|"));
const locales = ["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const call = "sjSDM(Y, env, biotic, spatial, family, iter, step_size, learning_rate, se, sampling, parallel, control, device, dtype, seed, verbose)";

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.JSDM_BROWSER_PATH });
  try {
    const page = await browser.newPage({viewport:{width:1180,height:800}});
    const checked = [], errors = [];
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
    const field = id => page.locator("#sjsdm_" + id);
    const choose = (id, code) => field(id).evaluate((el,code) => el.selectize.setValue(code),code);
    await language("en");
    await open("s-jSDM Workflow");
    await choose("env_model","intercept-only");
    await field("se").check();
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      const occ = await open("spOccupancy Workflow");
      await occ.locator("details.studio-workflow-notes[open]").getByText(rows[0][i],{exact:true}).waitFor();
      const sj = await open("s-jSDM Workflow");
      for (const [id,k] of [["env_model",1],["se",2]])
        await page.locator("#sjsdm_" + id + "-meaning").getByText(rows[k][i],{exact:true}).waitFor();
      await sj.getByText(rows[3][i],{exact:true}).waitFor();
      assert.equal(await sj.locator('code[translate="no"]').filter({hasText:call}).textContent(),call);
      assert.equal(await field("env_model").inputValue(),"intercept-only");
      assert(await field("se").isChecked());
      const boral = await open("boral Workflow");
      await boral.getByText(rows[4][i],{exact:true}).waitFor();
      await boral.locator(".studio-workflow-requirement").filter({hasText:rows[5][i]}).waitFor();
      await open("Guides");
      const selector = "#parameter_dictionary_table table.studio-table-lang-" + locale;
      const table = page.locator(selector).last();
      await table.waitFor();
      const query = page.locator("#parameter_dictionary_table .dataTables_filter input");
      for (const [id,k] of [["sjsdm_env_model",1],["sjsdm_se",2]]) {
        await query.fill(id);
        await page.waitForFunction(({selector,id,expected}) =>
          [...document.querySelectorAll(selector + " tbody tr")].some(row =>
            row.cells[1]?.textContent === id && row.cells[3]?.textContent === expected),
        {selector,id,expected:rows[k][i]});
      }
      checked.push({locale,displayed:rows.length,preservedCall:true,parameterIndex:true});
    }
    await language("en");
    await open("s-jSDM Workflow");
    await choose("env_model","linear");
    for (const [id,file] of [["Y_file","Y.csv"],["env_file","XData.csv"]]) {
      await field(id).setInputFiles(path.join(fixture,file));
      await field(id + "_progress").locator(".progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    }
    for (const [id,value] of Object.entries({iter:"14",sampling:"100",step_size:"11",env_formula:"~ x001",biotic_df:"2"})) {
      await field(id).fill(value);
      await field(id).press("Tab");
    }
    for (const id of ["do_anova","do_internal","do_assembly","do_predict","do_rsquared","do_importance","do_weights",
      "do_residuals","do_plots"]) await field(id).uncheck();
    await language("ja");
    const out = path.join(stage,"output"), names = () => fs.existsSync(out) ? fs.readdirSync(out) : [];
    const before = new Set(names());
    await field("run").click();
    await page.waitForFunction(() => /\.zip\s*$/u.test(document.getElementById("sjsdm_run_summary").textContent),
      undefined,{timeout:180000});
    const name = names().find(n => !before.has(n) && fs.existsSync(path.join(out,n,"diagnostics/engine_status.json")));
    assert(name);
    const read = file => fs.readFileSync(path.join(out,name,file),"utf8");
    const status = JSON.parse(read("diagnostics/engine_status.json"));
    assert.equal(status.status,"fitted",JSON.stringify(status));
    assert(read("tables/standard_errors.csv").trim().split(/\r?\n/u).length > 1);
    assert.match(read("tables/p_values.csv"), /"p_value",NA,"sjSDM 1\.0\.7 getSe returns standard-error objects/u);
    assert.match(read("tables/sjSDM_result_workflow_map.csv"), /p_values\.csv records that p-value estimates are not exported/u);
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({sha256:crypto.createHash("sha256").update(source).digest("hex"),
      sourceMessages:rows.map(r => r[0]),checked,errors,run:{name,locale:"ja",status:status.status,englishExport:true}},null,2)+"\n");
    console.log("Verified three workflows and Guides in 15 locales, and actual sjSDM standard-error exports.");
  } finally {
    await browser.close();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
