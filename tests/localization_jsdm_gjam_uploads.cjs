const assert=require("node:assert/strict");
const fs=require("node:fs");
const path=require("node:path");
const crypto=require("node:crypto");
const {chromium}=require("playwright");

const [url,evidenceDirectory]=process.argv.slice(2);
assert(url && evidenceDirectory && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_jsdm_gjam_uploads.cjs QA_LOOPBACK_URL EVIDENCE_DIRECTORY");
const readCatalog=id=>{
  const bytes=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-"+id+".psv"));
  const rows=bytes.toString("utf8").split(/\r?\n/u).filter(l=>l && !l.startsWith("#")).map(l=>l.split("|"));
  return {id,rows,sha256:crypto.createHash("sha256").update(bytes).digest("hex")};
};
const ids=(engine,files)=>files.map(f=>engine+"_"+f+"_file");
const suites=[
  {...readCatalog("jsdm-upload-01"),tab:"jSDM Workflow",
    ids:ids("jsdm",["Y","X","trait","long","trials","newdata","prediction_ids"])},
  {...readCatalog("gjam-upload-01"),tab:"GJAM Workflow",
    ids:[...ids("gjam",["Y","X","type","censor","effort","newdata","trait_spec","trait_types","holdout","prior"]),
      "gjam_use_prior_template","gjam_prior_mode"]}
];
assert(suites.every(s=>s.ids.length===s.rows.length));
const diagnostics=readCatalog("jsdm-gjam-upload-errors-01");
const existingError="Y.csv and XData.csv are required for matrix-format jSDM models.";
const existing=fs.readFileSync(path.join(__dirname,"../i18n/empty-input-checks.psv"),"utf8").split(/\r?\n/u)
  .find(l=>l.startsWith(existingError+"|")).split("|");
const [missingLong,tooFewTrials,badTypes,missingEffort,badIndex]=diagnostics.rows;
const y="site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\ns3,0,1\n";
const x="site_id,Home\ns1,11\ns2,12\ns3,13\n";
const long="site,species,presence,Home\ns1,sp_a,0,11\ns1,sp_b,1,11\ns2,sp_a,1,12\ns2,sp_b,0,12\n";
const trialBad="site_id,n\ns1,1\ns2,1\ns3,1\n",trialGood="site_id,n\ns1,2\ns2,2\ns3,2\n";

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:1180,height:800}});
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    assert([...suites.flatMap(s=>s.rows),...diagnostics.rows,existing].every(row=>row.length===locales.length));
    const records=new Map([...suites,diagnostics].map(s=>[s.id,{sha256:s.sha256,sourceMessages:s.rows.map(r=>r[0]),
      checked:locales.map(locale=>({locale,displayed:0,cases:[]}))}]));
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(locale=>document.documentElement.lang===locale,locale);
    };
    const reveal=async tab=>{
      await page.evaluate(tab=>studioNavigate(tab),tab);
      const pane=page.locator('.tab-pane.active[data-value="'+tab+'"]');
      await pane.waitFor();
      await pane.evaluate(e=>{
        e.querySelectorAll("details").forEach(d=>d.open=true);
        e.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
      });
      return pane;
    };
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      const expected={};
      for (const suite of suites) {
        const pane=await reveal(suite.tab);
        for (const [j,id] of suite.ids.entries()) {
          const value=suite.rows[j][i];
          const help=pane.locator("#"+id+"-meaning");
          assert(i===0 || value!==suite.rows[j][0],id+" missing "+locale);
          await help.getByText(value,{exact:true}).waitFor({timeout:12000});
          expected[id]=value;
        }
        const step=records.get(suite.id).checked[i];
        step.displayed=suite.ids.length;
        step.cases=suite.ids;
      }
      await reveal("Guides");
      const table=page.locator('#parameter_dictionary_table table.studio-table-lang-'+locale+':has(tbody)');
      await table.waitFor({state:"visible"});
      await table.evaluate((e,ids)=>{
        const dt=window.jQuery(e).DataTable();
        dt.search("").columns().search("");
        dt.column(1).search("^("+ids.join("|")+")$",true,false);
        dt.page.len(100).draw();
      },Object.keys(expected));
      await page.waitForFunction(({locale,expected})=>{
        const rows=document.querySelectorAll('#parameter_dictionary_table table.studio-table-lang-'+locale+' tbody tr');
        return rows.length===Object.keys(expected).length &&
          [...rows].every(row=>expected[row.cells[1]?.textContent]===row.cells[3]?.textContent);
      },{locale,expected},{timeout:12000}).catch(async cause=>{
        const rows=await table.locator("tbody tr").evaluateAll(es=>es.map(e=>[e.cells[1]?.textContent,e.cells[3]?.textContent]));
        throw Error(locale+" / Guide guidance: "+JSON.stringify(rows.filter(([id,t])=>expected[id]!==t)),{cause});
      });
      console.log(locale+": "+Object.keys(expected).length+" upload descriptions match Guides");
    }
    for (const suite of suites) {
      const record=records.get(suite.id);
      fs.writeFileSync(path.join(evidenceDirectory,suite.id+".json"),JSON.stringify({...record,errors},null,2)+"\n");
    }

    const upload=async(id,text)=>{
      await page.locator("#"+id).setInputFiles({name:id+".csv",mimeType:"text/csv",buffer:Buffer.from(text)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const choice=async(id,value)=>page.locator("#"+id).evaluate((el,value)=>el.selectize.setValue(value),value);
    const checkLine=async(prefix,line,shown)=>{
      const id=prefix+"_check_messages";
      await page.waitForFunction(({id,line,shown})=>{
        const text=document.getElementById(id)?.textContent;
        return Boolean(text) && text.split(/\r?\n/u).includes(line)===shown;
      },{id,line,shown},{timeout:12000}).catch(async cause=>{
        throw Error(id+" expected "+JSON.stringify({line,shown})+" got "+await page.locator("#"+id).textContent(),{cause});
      });
    };
    const runCheck=prefix=>page.locator("#"+prefix+"_check").click();
    const verifyError=async(prefix,row,recorded)=>{
      await runCheck(prefix);
      for (const [i,locale] of locales.entries()) {
        await language(locale);
        await checkLine(prefix,row[i],true);
        for (const [id,value] of Object.entries(recorded))
          assert.equal(await page.locator("#"+id).inputValue(),value,id+" in "+locale);
        const checked=records.get(diagnostics.id).checked[i];
        checked.cases.push(row[0]);
        if (row!==existing) checked.displayed++;
      }
      await language("en");
      await checkLine(prefix,row[0],true);
    };
    const verifyCorrection=async(prefix,row)=>{
      await runCheck(prefix);
      await checkLine(prefix,row[0],false);
    };

    await language("en");
    await reveal("jSDM Workflow");
    await choice("jsdm_model_type","binomial_probit_long_format");
    await page.locator("#jsdm_site_formula").fill("~ species + species:Home");
    await verifyError("jsdm",missingLong,{jsdm_model_type:"binomial_probit_long_format",jsdm_site_formula:"~ species + species:Home"});
    await upload("jsdm_long_file",long);
    await verifyCorrection("jsdm",missingLong);

    await choice("jsdm_model_type","binomial_probit");
    await page.locator("#jsdm_site_formula").fill("~ Home");
    await verifyError("jsdm",existing,{jsdm_model_type:"binomial_probit",jsdm_site_formula:"~ Home"});
    await upload("jsdm_Y_file",y.replace("s1,0,1","s1,2,1"));
    await upload("jsdm_X_file",x);
    await verifyCorrection("jsdm",existing);
    await choice("jsdm_model_type","binomial_logit");
    await upload("jsdm_trials_file",trialBad);
    await verifyError("jsdm",tooFewTrials,{jsdm_model_type:"binomial_logit",jsdm_site_formula:"~ Home"});
    await upload("jsdm_trials_file",trialGood);
    await verifyCorrection("jsdm",tooFewTrials);

    await reveal("GJAM Workflow");
    await page.locator("#gjam_formula").fill("~ Home");
    await upload("gjam_Y_file",y);
    await upload("gjam_X_file",x);
    await upload("gjam_type_file","response,typeName\nsp_a,DA\nsp_a,PA\n");
    await verifyError("gjam",badTypes,{gjam_formula:"~ Home"});
    await upload("gjam_type_file","response,typeName\nsp_b,PA\nsp_a,DA\n");
    await verifyCorrection("gjam",badTypes);
    await page.locator("#gjam_USE_EFFORT").check();
    await verifyError("gjam",missingEffort,{gjam_formula:"~ Home"});
    await upload("gjam_effort_file","effort\n2\n3\n4\n");
    await verifyCorrection("gjam",missingEffort);
    await upload("gjam_holdout_file","index\n0\n7\n");
    await verifyError("gjam",badIndex,{gjam_formula:"~ Home"});
    await upload("gjam_holdout_file","index\n1\n");
    await verifyCorrection("gjam",badIndex);

    assert.deepEqual(errors,[]);
    const record=records.get(diagnostics.id);
    assert(record.checked.every(r=>r.displayed===diagnostics.rows.length && r.cases.length===diagnostics.rows.length+1));
    fs.writeFileSync(path.join(evidenceDirectory,diagnostics.id+".json"),JSON.stringify({...record,
      correctionsCheckedIn:"en",errors},null,2)+"\n");
    console.log("Six real diagnostic cases in "+locales.length+" locales; correction checks passed.");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
