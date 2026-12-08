const assert=require("node:assert/strict");
const fs=require("node:fs");
const {chromium}=require("playwright");

const [url,report]=process.argv.slice(2);
assert(url && report && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_benchmark_summary_inventory.cjs QA_LOOPBACK_URL REPORT");
const summaryIds=["univ_data_summary","univ_run_summary","univ_matrix_summary"];
const fixture=Array.from({length:10},(_,i)=>["site"+(i+1),i%2,Number(i%3===0)]);
const y="site_id,Home,stream_sp\n"+fixture.map(row=>row.join(",")).join("\n");
const x="site_id,Home\n"+fixture.map(([site],i)=>site+","+(i+1)).join("\n");
const visits="site_id,visit_id,Home,stream_sp\n"+
  fixture.flatMap(([site,a,b])=>[site+",v1,"+a+","+b,site+",v2,0,0"]).join("\n");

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
    const language=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    await language("en");
    await page.evaluate(()=>{
      studioNavigate("Universal Benchmark");
      const pane=document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button=>button.click());
      pane.querySelectorAll("details").forEach(d=>d.open=true);
    });
    const setMode=value=>page.locator('input[name="univ_data_source"][value="'+value+'"]').check();
    const upload=async(suffix,body)=>{
      const id="univ_empirical_"+suffix;
      await page.locator("#"+id).setInputFiles({name:suffix+".csv",mimeType:"text/csv",buffer:Buffer.from(body+"\n")});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const expect=(id,phrase)=>page.waitForFunction(({id,phrase})=>document.getElementById(id)?.textContent.includes(phrase),
      {id,phrase},{timeout:45000}).catch(async cause=>{
        const notifications=await page.locator(".shiny-notification-content-text").allTextContents();
        throw Error("Expected "+phrase+"; "+id+": "+await page.locator("#"+id).textContent()+
          "; notifications: "+notifications.join(" / "),{cause});
      });
    const seen={};
    const save=complete=>fs.writeFileSync(report,JSON.stringify({
      scope:"Rendered baseline before dynamic summary review",complete,url,locales,seen,errors
    },null,2)+"\n");
    const capture=async name=>{
      seen[name]={};
      for (const locale of locales) {
        await language(locale);
        seen[name][locale]=await page.evaluate(ids=>Object.fromEntries(ids.map(id=>{
          const el=document.getElementById(id);
          return [id,el && el.getClientRects().length?el.textContent:null];
        })),summaryIds);
      }
      await language("en");
      save(false);
      console.log("Captured actual benchmark state:",name);
    };
    await setMode("empirical");
    await expect("univ_data_summary","No observed data checked yet.");
    await capture("observed-awaiting-check");
    const check=()=>page.locator("#univ_empirical_check").click();
    await upload("y",y);
    await upload("x",x);
    await check();
    await expect("univ_data_summary","not applicable without observed repeat visits");
    await capture("observed-no-repeats-or-independent-test");
    await upload("visits",visits);
    await upload("new_x","site_id,Home\nnew,8.5");
    await upload("test_y","site_id,Home,stream_sp\nnew,0,1");
    await check();
    await expect("univ_data_summary","Independent observed outcomes supplied");
    await capture("observed-with-repeats-and-independent-test");
    await setMode("synthetic");
    await page.locator("#univ_generate").click();
    await expect("univ_run_summary","Status: Data generated");
    await capture("simulation-preview-generated");
    await setMode("builtin");
    const demo=page.locator("#univ_builtin_case");
    await demo.waitFor({state:"attached"});
    await page.waitForFunction(()=>document.getElementById("univ_builtin_case")?.selectize);
    await demo.evaluate(el=>{
      const cases=Object.keys(el.selectize.options);
      if (!cases.length) throw Error("No valid built-in benchmark option.");
      el.selectize.setValue(cases[Math.min(1,cases.length-1)]);
    });
    await page.locator("#univ_use_builtin").click();
    await expect("univ_run_summary","Status: Using built-in case ");
    await capture("built-in-case-loaded");
    assert.deepEqual(errors,[]);
    save(true);
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
