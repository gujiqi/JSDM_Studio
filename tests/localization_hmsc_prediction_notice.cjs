const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report]=process.argv.slice(2);
assert(url && report && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_hmsc_prediction_notice.cjs QA_LOOPBACK_URL REPORT");
const read=name=>fs.readFileSync(path.join(__dirname,"../i18n",name));
const rows=bytes=>bytes.toString("utf8").split(/\r?\n/u).filter(l=>l&&!l.startsWith("#")).map(l=>l.split("|"));
const catalog=read("reviewed-hmsc-prediction-notice-01.psv");
const [notice,noPredictors]=rows(catalog);
const ignored=rows(read("reviewed-hmsc-validation-04.psv"))
  .find(row=>row[0]==="{file} will be ignored because newdata.csv is missing.")
  .map(text=>text.replace("{file}","newcoords.csv"));
ignored[0]="newcoords.csv was uploaded but newdata.csv is missing; it will be ignored.";
const predictionRows=rows(read("reviewed-hmsc-validation-02.psv")).find(row=>row[0]==="Prediction uses {rows} rows from newdata.csv.");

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
    assert(rows(catalog).every(row=>row.length===locales.length));
    const checked=locales.map(locale=>({locale,displayed:0,widths:[],cases:[]}));
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    await language("en");
    await page.evaluate(()=>{
      studioNavigate("Hmsc Workflow");
      const pane=document.querySelector('.tab-pane[data-value="Hmsc Workflow"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button=>button.click());
      pane.querySelectorAll("details").forEach(d=>d.open=true);
    });
    const upload=async(id,name,body)=>{
      const file=page.locator("#"+id);
      await file.setInputFiles({name,mimeType:"text/csv",buffer:Buffer.from(body)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const help=page.locator("#hmsc-prediction-input-notice");
    const filename=id=>page.locator("#"+id).evaluate(el=>el.closest(".input-group").querySelector("input[readonly]").value);
    const mode=page.locator("#hmsc_random_mode");
    const formula=page.locator("#hmsc_XFormula");
    await formula.fill("~ 1");
    await formula.press("Tab");
    await mode.evaluate(el=>el.selectize.setValue("spatial_full"));
    await upload("hmsc_Y_file","Y.csv","site_id,Home sp,other\ns1,0,1\ns2,1,0\ns3,0,0\ns4,1,1\n");
    await upload("hmsc_X_file","XData.csv","site_id,elevation\ns1,100\ns2,200\ns3,300\ns4,400\n");
    await upload("hmsc_coord_file","coordinates.csv","site_id,longitude,latitude\ns1,23,61\ns2,24,62\ns3,25,63\ns4,26,64\n");
    await upload("hmsc_newcoords_file","newcoords.csv","site_id,longitude,latitude\np2,24,61.1\np1,25,61.2\n");
    const check=()=>page.locator("#hmsc_check").click();
    const state=async (found,absent)=>page.waitForFunction(({found,absent})=>{
      const body=document.getElementById("hmsc_check_messages")?.textContent.split(/\r?\n/u).map(s=>s.trim())??[];
      return found.every(line=>body.includes(line)) && absent.every(line=>!body.includes(line));
    },{found,absent},{timeout:10000}).catch(async cause=>{
      throw Error(JSON.stringify({found,absent})+" / "+await page.locator("#hmsc_check_messages").textContent(),{cause});
    });
    const settings=async()=>{
      assert.equal(await formula.inputValue(),"~ 1");
      assert.equal(await mode.inputValue(),"spatial_full");
      assert.equal(await filename("hmsc_newcoords_file"),"newcoords.csv");
    };

    await check();
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      await state([ignored[i]],[noPredictors[i]]);
      await settings();
      checked[i].cases.push("coordinates without newdata.csv");
      for (const width of [1180,390]) {
        await page.setViewportSize({width,height:800});
        await help.getByText(notice[i],{exact:true}).waitFor();
        await page.waitForFunction(()=>{
          const el=document.getElementById("hmsc-prediction-input-notice");
          const box=el.getBoundingClientRect();
          return box.left>=-1 && box.right<=window.innerWidth+1 && el.scrollWidth<=el.clientWidth+1;
        });
        checked[i].widths.push(width);
      }
      checked[i].displayed++;
    }
    await language("en");
    await upload("hmsc_newdata_file","newdata.csv","site_id\np1\np2\n");
    await check();
    for (const [i,locale] of locales.entries()) {
      await language(locale);
      await state([noPredictors[i],predictionRows[i].replace("{rows}","2")],[ignored[i]]);
      await settings();
      assert.equal(await filename("hmsc_newdata_file"),"newdata.csv");
      checked[i].displayed++;
      checked[i].cases.push("site IDs with spatial coordinates and ~ 1");
    }
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages:rows(catalog).map(row=>row[0]),checked,errors
    },null,2)+"\n");
    console.log("Hmsc notice and two live validation states passed across 15 locales; notice fits both viewports.");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
