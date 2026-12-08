const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report]=process.argv.slice(2);
assert(url && report && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_spocc_sjsdm_upload_checks.cjs QA_LOOPBACK_URL REPORT");
const bytes=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-spocc-sjsdm-upload-checks-01.psv"));
const rows=bytes.toString("utf8").split(/\r?\n/u).filter(l=>l && !l.startsWith("#")).map(l=>l.split("|"));
const [singleVisit,invalidHistory,missingPredictionCoordinates,missingResponse,interceptNotice,eigenvectorCoordinates]=rows;
const requiredEnv=fs.readFileSync(path.join(__dirname,"../i18n/empty-input-checks.psv"),"utf8").split(/\r?\n/u)
  .find(l=>l.startsWith("env.csv / XData.csv is required unless")).split("|");
const visits="site_id,rep1,rep2\ns1,1,0\ns2,0,NA\ns3,0,1\n";
const y="site_id,sp_a,sp_b\ns1,0,1\ns2,1,0\ns3,0,1\n";
const coords="site_id,x,y\ns1,500000,2000000\ns2,500100,2000300\ns3,500200,2000450\n";

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage();
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    assert.equal(locales.length,15);
    assert([...rows,requiredEnv].every(row=>row.length===locales.length));
    const checked=locales.map(locale=>({locale,displayed:0,cases:[]}));
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const reveal=async(tab)=>page.evaluate(tab=>{
      studioNavigate(tab);
      const pane=document.querySelector('.tab-pane[data-value="'+tab+'"]');
      pane.querySelectorAll("details").forEach(d=>d.open=true);
      pane.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
    },tab);
    const choice=(id,value)=>page.locator("#"+id).evaluate((node,v)=>node.selectize.setValue(v),value);
    const upload=async(id,body)=>{
      await page.locator("#"+id).setInputFiles({name:id+".csv",mimeType:"text/csv",buffer:Buffer.from(body)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const check=prefix=>page.locator("#"+prefix+"_check").click();
    const expect=async(prefix,line,shown)=>{
      const id=prefix+"_check_messages";
      await page.waitForFunction(({id,line,shown})=>{
        const value=document.getElementById(id)?.textContent;
        return Boolean(value) && value.split(/\r?\n/u).includes(line)===shown;
      },{id,line,shown},{timeout:12000}).catch(async cause=>{
        throw Error(id+" "+JSON.stringify({line,shown})+" got "+await page.locator("#"+id).textContent(),{cause});
      });
    };
    const run=async(prefix,row,settings)=>{
      await check(prefix);
      for (const [i,locale] of locales.entries()) {
        await language(locale);
        await expect(prefix,row[i],true);
        for (const [id,v] of Object.entries(settings)) assert.equal(await page.locator("#"+id).inputValue(),v,id);
        checked[i].cases.push(row[0]);
        if (row!==requiredEnv) checked[i].displayed++;
      }
      await language("en");
      await expect(prefix,row[0],true);
    };
    const clears=async(prefix,row)=>{
      await check(prefix);
      await expect(prefix,row[0],false);
    };

    await language("en");
    await reveal("spOccupancy Workflow");
    await choice("spocc_model_type","PGOcc");
    await upload("spocc_y_file","site_id,rep1\ns1,1\ns2,0\ns3,1\n");
    await run("spocc",singleVisit,{spocc_model_type:"PGOcc"});
    await upload("spocc_y_file",visits.replace("s1,1,0","s1,2,0"));
    await clears("spocc",singleVisit);
    await run("spocc",invalidHistory,{spocc_model_type:"PGOcc"});
    await upload("spocc_y_file",visits);
    await clears("spocc",invalidHistory);
    await choice("spocc_model_type","spPGOcc");
    await page.locator("#spocc_NNGP").uncheck();
    await page.locator("#spocc_do_predict").check();
    await upload("spocc_coords_file",coords);
    await upload("spocc_newdata_file","site_id,Home\ns4,7\ns5,8\n");
    await run("spocc",missingPredictionCoordinates,{spocc_model_type:"spPGOcc"});
    await upload("spocc_newcoords_file","site_id,x,y\ns4,500300,2000510\ns5,500400,2000680\n");
    await clears("spocc",missingPredictionCoordinates);

    await reveal("s-jSDM Workflow");
    await choice("sjsdm_env_model","linear");
    await upload("sjsdm_Y_file",y.replace("s2,1,0","s2,1,NA"));
    await run("sjsdm",missingResponse,{sjsdm_env_model:"linear"});
    await upload("sjsdm_Y_file",y);
    await clears("sjsdm",missingResponse);
    await run("sjsdm",requiredEnv,{sjsdm_env_model:"linear"});
    await choice("sjsdm_env_model","intercept-only");
    await clears("sjsdm",requiredEnv);
    await run("sjsdm",interceptNotice,{sjsdm_env_model:"intercept-only"});
    await choice("sjsdm_spatial_model","eigenvectors");
    await page.locator("#sjsdm_generate_spatial_ev").check();
    await upload("sjsdm_spatial_file","site_id,x\ns1,500000\ns2,500100\ns3,500200\n");
    await run("sjsdm",eigenvectorCoordinates,{sjsdm_env_model:"intercept-only",sjsdm_spatial_model:"eigenvectors"});
    await upload("sjsdm_spatial_file",coords);
    await clears("sjsdm",eigenvectorCoordinates);

    assert.deepEqual(errors,[]);
    assert(checked.every(x=>x.displayed===rows.length && x.cases.length===rows.length+1));
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages:rows.map(row=>row[0]),checked,correctionsCheckedIn:"en",errors
    },null,2)+"\n");
    console.log("Seven real input-check states across "+locales.length+" locales; six corrections checked.");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
