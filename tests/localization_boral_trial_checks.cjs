const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report,settingsReport]=process.argv.slice(2);
assert(url && report && settingsReport && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_boral_trial_checks.cjs QA_LOOPBACK_URL DIAGNOSTIC_REPORT SETTING_REPORT");
const read=name=>fs.readFileSync(path.join(__dirname,"../i18n",name));
const list=bytes=>bytes.toString("utf8").split(/\r?\n/u).filter(line=>line&&!line.startsWith("#")).map(line=>line.split("|"));
const bytes=read("reviewed-boral-trial-checks-01.psv");
const settingBytes=read("reviewed-boral-trial-setting-01.psv");
const rows=list(bytes);
const [unreadable,nonnumeric,length,notInteger,outOfRange,passed]=rows;
const [setting]=list(settingBytes);
const exportEvidence=(target,source,expected,checked,errors,cases)=>fs.writeFileSync(target,JSON.stringify({
  sha256:crypto.createHash("sha256").update(source).digest("hex"),sourceMessages:expected,checked,errors,cases
},null,2)+"\n");

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:1180,height:800}});
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(el=>el.value));
    assert.equal(locales.length,15);
    assert([...rows,setting].every(row=>row.length===locales.length));
    const checked=locales.map(locale=>({locale,displayed:0,cases:[]}));
    const checkedSetting=[];
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const reveal=async tab=>page.evaluate(name=>{
      studioNavigate(name);
      const pane=document.querySelector('.tab-pane[data-value="'+name+'"]');
      if (!pane) throw Error("Missing pane: "+name);
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button=>button.click());
      pane.querySelectorAll("details").forEach(d=>d.open=true);
    },tab);
    const upload=async(id,body)=>{
      await page.locator("#"+id).setInputFiles({name:id+".csv",mimeType:"text/csv",buffer:Buffer.from(body)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const checks=page.locator("#boral_check_messages");
    const expect=async text=>page.waitForFunction(expected=>
      document.getElementById("boral_check_messages")?.textContent.trim()===expected,
    text,{timeout:12000}).catch(async cause=>{
      throw Error("Expected "+text+"; got "+await checks.textContent(),{cause});
    });
    const runCheck=()=>page.locator("#boral_check").click();
    const compare=async(row,fields={})=>{
      await runCheck();
      for (const [i,locale] of locales.entries()) {
        await language(locale);
        const expected=row[i].replace(/\{(\w+)\}/g,(_,key)=>fields[key]);
        await expect(expected);
        assert.equal(await page.locator("#boral_trial_size").inputValue(),"1");
        assert.equal(await page.locator("#boral_family").inputValue(),"binomial");
        checked[i].displayed++;
        checked[i].cases.push(row[0]);
      }
      await language("en");
    };
    await language("en");
    await reveal("boral Workflow");
    await page.locator("#boral_family").evaluate(el=>el.selectize.setValue("binomial"));
    await page.locator("#boral_n_thin").fill("20");
    await page.locator("#boral_n_thin").press("Tab");
    const y="site_id,X,Home field\ns1,0,1\ns2,1,5\ns3,0,0\ns4,1,4\n";
    await upload("boral_Y_file",y);
    await compare(outOfRange,{response:"Home field",trials:"1"});
    const trials=body=>upload("boral_trials_file",body);
    await trials("\n");
    await compare(unreadable);
    await trials("trials\nword\n");
    await compare(nonnumeric);
    await trials("trials\n1\n5\n6\n");
    await compare(length);
    await trials("X,Home field\n1,4.5\n");
    await compare(notInteger,{response:"Home field"});
    await trials("X,Home field\n1,5\n");
    await compare(passed);
    await upload("boral_Y_file",y.replace("s2,1,5","s2,2,5"));
    await runCheck();
    await expect("Binomial responses for 'X' must be integer counts from 0 to trial.size=1.");
    await trials("trials\n5\n");
    await runCheck();
    await expect(passed[0]);

    for (const [i,locale] of locales.entries()) {
      await language(locale);
      await reveal("boral Workflow");
      await page.locator("#boral_trial_size-meaning").getByText(setting[i],{exact:true}).waitFor();
      await reveal("Guides");
      const selector='#parameter_dictionary_table table.studio-table-lang-'+locale+':has(tbody)';
      const table=page.locator(selector);
      await table.waitFor();
      await table.evaluate(el=>{
        const api=window.jQuery(el).DataTable();
        api.search("").columns().search("");
        api.column(1).search("^boral_trial_size$",true,false).draw();
      });
      await page.waitForFunction(({selector,expected})=>
        [...document.querySelectorAll(selector+" tbody tr")].some(row=>
          row.cells[1]?.textContent==="boral_trial_size" && row.cells[2]?.textContent==="trial.size" &&
          row.cells[3]?.textContent===expected),{selector,expected:setting[i]});
      checkedSetting.push({locale,displayed:1,cases:["boral_trial_size"]});
    }
    assert.deepEqual(errors,[]);
    exportEvidence(report,bytes,rows.map(row=>row[0]),checked,errors,
      ["scalar fallback","unreadable file","nonnumeric data","wrong vector length","fractional trial count",
        "per-response counts including one","first response still bounded by one","shared uploaded scalar"]);
    exportEvidence(settingsReport,settingBytes,[setting[0]],checkedSetting,errors,["workflow setting","Guides"]);
    console.log("Six trials/check messages and the scalar help in all 15 locales; positional and scalar bounds verified.");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
