// Trigger validators with local fixtures rather than injecting rendered outputs.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const crypto = require("node:crypto");
const {chromium} = require("playwright");

const [url,report,batch="01"] = process.argv.slice(2);
const fixtures = {
  "02":"./localization_hmsc_spatial_cases.cjs", "03":"./localization_hmsc_trait_cases.cjs",
  "04":"./localization_hmsc_prediction_cases.cjs", "05":"./localization_hmsc_advanced_cases.cjs"
};
assert(url && report && (batch==="01" || Object.hasOwn(fixtures,batch)) && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_hmsc_validation.cjs QA_LOOPBACK_URL REPORT [01|02|03|04|05]");
const readCatalog=batch=>fs.readFileSync(path.join(__dirname,"../i18n/reviewed-hmsc-validation-"+batch+".psv"));
const parseRows=buffer=>buffer.toString("utf8").split(/\r?\n/u).filter(x=>x && !x.startsWith("#")).map(x=>x.split("|"));
const catalog=readCatalog(batch);
const rows=parseRows(catalog);
const keys=new Set(rows.map(row=>row[0]));
const messages=batch==="01"?rows:[...rows,...parseRows(readCatalog("01"))];
if (batch==="03") messages.push(...parseRows(fs.readFileSync(path.join(__dirname,"../i18n/reviewed-hmsc-runtime-01.psv"))));
if (batch==="04") messages.push(...parseRows(fs.readFileSync(path.join(__dirname,"../i18n/validation.psv"))));
if (batch==="05") messages.push(...parseRows(readCatalog("02")));
const numeric = ["Numeric predictors in Hmsc XData: {variables}",{variables:"Home"}];
const engine = {engine:"HMSC"};
const nonFinite = ["The {engine} response matrix contains non-finite values.",engine];
const cases = [
  {
    name:"binary-data-with-non-numeric-and-infinite-values",
    family:"probit", formula:"~ (",
    y:"site_id,sp_a,sp_b\ns1,not_numeric,2\ns2,Inf,0\ns3,1,1\n",
    x:"site_id,Home,habitat\ns1,3,forest\ns2,4,meadow\n",
    messages:[
      ["{matrix} contains response values that cannot be converted to numbers.",{matrix:"HMSC Y"}],
      nonFinite,["Binary responses for {engine} must be 0 or 1. Use NA for missing values.",engine],
      ["Y and XData must have the same number of rows. Y: {yrows}; XData: {xrows}.",{yrows:3,xrows:2}],
      ["XFormula is not a valid R formula: {formula}",{formula:"~ ("}],
      ["Text columns in XData.csv become numeric if all nonmissing values can be parsed as numbers; otherwise they become factors: {variables}",{variables:"habitat"}],
      ["Categorical predictors in Hmsc XData: {variables}",{variables:"habitat"}],
      numeric
    ]
  },
  {
    name:"invalid-counts-and-reversed-row-ids",
    family:"poisson", formula:"~ `Home field` + Outlier",
    y:"site_id,sp_a,sp_b\ns1,-1,0\ns2,1.5,2\n",
    x:"site_id,Home\ns2,3\ns1,4\n",
    messages:[
      ["Counts for {engine} cannot be negative.",engine],
      ["Counts for {engine} must be integers.",engine],
      ["{file} contains the same row IDs in a different order. Reorder its rows to match the response matrix.",{file:"XData.csv"}],
      ["Variables in XFormula are missing from XData.csv: {variables}",{variables:"Home field, Outlier"}],
      numeric
    ]
  },
  {
    name:"normal-response-with-na-and-different-row-ids",
    family:"normal", formula:"~ Home",
    y:"site_id,sp_a,sp_b\ns1,NA,1\ns2,2.5,0\n",
    x:"site_id,Home\ns9,3\ns10,4\n",
    messages:[
      nonFinite,
      ["Normal responses for {engine} contain NA. Check whether the selected workflow supports missing responses.",engine],
      ["The row IDs in {file} do not match those in the response matrix.",{file:"XData.csv"}],
      numeric
    ]
  }
];

(async()=>{
  const browser = await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const errors=[], checked=[];
    const groups = batch==="01" ? [cases] : require(fixtures[batch]);
    for (const group of groups) {
      const page = await browser.newPage();
      page.on("pageerror",error=>errors.push(error.message));
      await page.goto(url,{waitUntil:"networkidle"});
      await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
      const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
      assert(messages.every(row=>row.length===locales.length));
      if (!checked.length) checked.push(...locales.map(locale=>({locale,cases:[],keys:new Set()})));
      else assert.deepEqual(checked.map(x=>x.locale),locales);
      const language=async locale=>{
        await page.selectOption("#studio-language",locale);
        await page.waitForFunction(locale=>document.documentElement.lang===locale,locale);
      };
      const upload=async (id,name,data)=>{
        const file="#"+id;
        await page.locator(file).setInputFiles({name,mimeType:"text/csv",buffer:Buffer.from(data)});
        await page.locator(file+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
      };
      const label=(i,[key,fields,prefix="",suffix])=>{
        const row=messages.find(row=>row[0]===key);
        assert(row,key);
        return prefix+row[i].replace(/\{(\w+)\}/g,(_,name)=>{
          assert(Object.hasOwn(fields,name),name);
          return fields[name];
        })+(suffix?" "+label(i,[suffix,{}]):"");
      };
      const assertLines=async (id,expected)=>{
        const loc=page.locator("#"+id);
        await page.waitForFunction(({id,expected})=>{
          const text=document.getElementById(id)?.textContent ?? "";
          const body=id.endsWith("_run_summary") ? text.split(/\r?\n\r?\n/u)[1] ?? "" : text;
          const lines=body.split(/\r?\n/u);
          const keys=id.endsWith("_run_summary") ? lines.slice(1) : lines;
          return expected.length===keys.length && expected.every(text=>keys.includes(text));
        },{id,expected},{timeout:10000}).catch(async error=>{
          throw Error(id+" expected "+JSON.stringify(expected)+"; got "+await loc.textContent(),{cause:error});
        });
      };
      await page.evaluate(()=>studioNavigate("Hmsc Workflow"));
      const reveal=async id=>{
        const el=page.locator("#"+id);
        await el.evaluate(node=>{
          node.closest(".accordion-item")?.querySelector(".accordion-button.collapsed")?.click();
          for (let panel=node.closest("details"); panel; panel=panel.parentElement.closest("details")) panel.open=true;
        });
        return el;
      };
      const family=await reveal("hmsc_distr"), formula=page.locator("#hmsc_XFormula"), check=await reveal("hmsc_check");
      if (group.some(test=>test.failure)) {
        await reveal("hmsc_run");
        await page.locator("#hmsc_log_raw").locator("xpath=ancestor::details[1]/summary").click();
      }
      for (const test of group) {
        await language("en");
        if (test.y) await upload("hmsc_Y_file","qa-response.csv",test.y);
        if (test.x) await upload("hmsc_X_file","qa-predictors.csv",test.x);
        for (const [id,data] of Object.entries(test.files??{}))
          await upload(id, data.name ?? id+".csv",data.body ?? data);
        await family.evaluate((el,value)=>el.selectize.setValue(value),test.family);
        await formula.fill(test.formula);
        if (test.addGrouping) {
          await (await reveal("hmsc_add_group")).click();
          await page.waitForFunction(([id,value])=>document.getElementById(id)?.selectize?.options[value],
            ["hmsc_group_col_1",test.settings.hmsc_group_col_1]);
        }
        for (const [id,value] of Object.entries(test.settings??{})) {
          const el=await reveal(id);
          if (id==="hmsc_random_mode" || id.startsWith("hmsc_group_col_"))
            await el.evaluate((el,value)=>el.selectize.setValue(value),value);
          else if (typeof value==="boolean") await el.setChecked(value);
          else await el.fill(value);
        }
        // The browser clamps number fields. Exercise the server's defensive checks independently.
        if (test.defensiveSettings) await page.evaluate(values=>{
          for (const [id,value] of Object.entries(values)) Shiny.setInputValue(id,value,{priority:"event"});
        },test.defensiveSettings);
        await check.click();
        await assertLines("hmsc_check_messages",test.messages.map(m=>label(0,m)));
        if (!test.checkOnly) {
          await (await reveal("hmsc_run")).click();
          await page.waitForFunction(code=>document.getElementById("hmsc_run_summary")?.textContent.startsWith("Status: "+code),
            test.failure ? "fit_failed" : "check_failed");
        }
        for (const [i,locale] of locales.entries()) {
          await language(locale);
          const expected=test.messages.map(m=>label(i,m));
          await assertLines("hmsc_check_messages",expected);
          if (test.failure) {
            const {message,raw}=test.failure;
            const expectedError=label(i,["Hmsc could not finish the analysis: {detail}",{detail:label(i,message)}]);
            await page.waitForFunction(text=>document.querySelector("#hmsc_log")?.textContent.includes(text),expectedError);
            assert((await page.locator("#hmsc_log_raw").textContent()).includes("HMSC S1-S7 failed: "+raw));
            checked[i].keys.add(message[0]);
          } else if (!test.checkOnly) await assertLines("hmsc_run_summary",expected);
          assert.equal(await formula.inputValue(),test.formula);
          assert.equal(await family.inputValue(),test.family);
          for (const [id,value] of Object.entries(test.settings??{})) {
            const el=page.locator("#"+id);
            assert.equal(await (typeof value==="boolean"?el.isChecked():el.inputValue()),value);
          }
          for (const [key] of test.messages) if (keys.has(key)) checked[i].keys.add(key);
          checked[i].cases.push(test.name);
        }
      }
      await page.close();
    }
    assert.deepEqual(errors,[]);
    assert(checked.every(r=>r.keys.size===rows.length));
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(catalog).digest("hex"),sourceMessages:rows.map(row=>row[0]),
      checked:checked.map(({keys,...r})=>({...r,displayed:keys.size})),errors
    },null,2)+"\n");
    console.log("PASS:", checked[0].cases.length, "real validation cases in each of", checked.length, "locales.");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
