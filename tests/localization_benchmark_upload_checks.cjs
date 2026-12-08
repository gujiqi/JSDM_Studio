const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report]=process.argv.slice(2);
assert(url && report && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_benchmark_upload_checks.cjs QA_LOOPBACK_URL REPORT");
const bytes=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-benchmark-upload-checks-01.psv"));
const rows=bytes.toString("utf8").split(/\r?\n/u).filter(l=>l&&!l.startsWith("#")).map(l=>l.split("|"));
const [insufficient,pair,visitsTooFew,disagree,missingNewdata]=rows;
const fixture=Array.from({length:10},(_,i)=>["site"+(i+1),i%2,Number(i%3===0)]);
const incidence="site_id,Home,sp_two\n";
const visitHeader="site_id,visit_id,Home,sp_two\n";
const training=incidence+fixture.map(row=>row.join(",")).join("\n");
const allVisits=fixture.flatMap(([site,a,b])=>[site+",v1,"+a+","+b,site+",v2,0,0"]);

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
    assert(rows.every(row=>row.length===locales.length));
    const checked=locales.map(locale=>({locale,displayed:0,cases:[]}));
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    await language("en");
    await page.evaluate(()=>studioNavigate("Universal Benchmark"));
    const pane=page.locator('.tab-pane.active[data-value="Universal Benchmark"]');
    await pane.waitFor();
    const mode=pane.locator('input[name="univ_data_source"][value="empirical"]');
    await mode.check();
    await pane.evaluate(node=>{
      node.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
      node.querySelectorAll("details").forEach(d=>d.open=true);
    });
    const upload=async(suffix,body)=>{
      const id="univ_empirical_"+suffix;
      await page.locator("#"+id).setInputFiles({name:suffix+".csv",mimeType:"text/csv",buffer:Buffer.from(body+"\n")});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const check=()=>page.locator("#univ_empirical_check").click();
    const summary=page.locator("#univ_data_summary");
    const exact=text=>page.waitForFunction(text=>document.getElementById("univ_data_summary")?.textContent.trim()===text,
      text,{timeout:12000}).catch(async cause=>{
        throw Error("Expected "+text+"; got "+await summary.textContent(),{cause});
      });
    const positive=text=>summary.getByText(text,{exact:false}).waitFor();
    const compare=async row=>{
      const toast=text=>page.locator(".shiny-notification-content-text").getByText(text,{exact:true}).last();
      const dismiss=()=>page.locator(".shiny-notification-close")
        .evaluateAll(buttons=>buttons.forEach(button=>button.click()));
      await dismiss();
      await check();
      await toast(row[0]).waitFor();
      await language(locales[1]);
      await exact(row[1]);
      await toast(row[1]).waitFor();
      await dismiss();
      for (const [i,locale] of locales.entries()) {
        await language(locale);
        await check();
        await exact(row[i]);
        await toast(row[i]).waitFor();
        assert(await mode.isChecked(),"Observed data mode changed");
        await dismiss();
        checked[i].displayed++;
        checked[i].cases.push(row[0]);
      }
      await language("en");
      await exact(row[0]);
      console.log("Verified all locales:",row[0]);
    };
    const covariates="site_id,Home\n"+fixture.map(([site],i)=>site+","+(i+1)).join("\n");
    await upload("x",covariates);
    await upload("y",incidence+fixture.slice(0,9).map(row=>row.join(",")).join("\n"));
    await compare(insufficient);
    await upload("y",training);
    await check();
    await positive("spOccupancy requires observed repeat surveys.");

    const writeVisits=items=>upload("visits",visitHeader+items.join("\n"));
    await writeVisits(allVisits.slice(1));
    await compare(visitsTooFew);
    await writeVisits([...allVisits,allVisits[0]]);
    await compare(pair);
    await writeVisits(["site1,v1,1,1",...allVisits.slice(1)]);
    await compare(disagree);
    await writeVisits(allVisits);
    await check();
    await positive("Observed visits per site: 2");

    await upload("test_y",incidence+"new,0,1");
    await compare(missingNewdata);
    await upload("new_x","site_id,Home\nnew,8.5");
    await check();
    await positive("Independent test observations: Yes");
    assert.deepEqual(errors,[]);
    const sourceMessages=rows.map(row=>row[0]);
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(bytes).digest("hex"),
      sourceMessages,checked,errors,corrections:3
    },null,2)+"\n");
    console.log("Five real observed-input errors in both summary and notification across 15 locales; three corrected inputs pass.");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
