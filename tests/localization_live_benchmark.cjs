// Starts real fits. Use only an isolated installation and bundled runtimes.
const fs=require("node:fs");
const path=require("node:path");
const assert=require("node:assert/strict");
const { chromium }=require("playwright");
const [url,out]=process.argv.slice(2);
const fitTimeout=Number(process.env.JSDM_QA_FIT_TIMEOUT_MS??900000);
(async()=>{
 const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
 try{
  const page=await browser.newPage(),errors=[];
  page.on("pageerror",e=>errors.push(e.message));
  await page.goto(url,{waitUntil:"networkidle"});
  await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
  async function setLocale(locale){
    await page.selectOption("#studio-language",locale);
    await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    return locale==="en"?{}:(await page.request.get(url+"/studio-locale-"+locale+".json")).json();
  }
  const locales=await page.locator("#studio-language option").evaluateAll(nodes=>nodes.map(n=>n.value));
  const pack=await setLocale("zh-CN");
  await page.evaluate(()=>studioNavigate("Universal Benchmark"));
  await page.locator("#univ_data_source input[value=synthetic]").check();
  await page.evaluate(()=>{Shiny.setInputValue("univ_n_sites",40);Shiny.setInputValue("univ_n_species",6)});
  const status=page.locator("#univ_run_summary");
  const live=page.getByText(pack["Running universal benchmark"],{exact:true});
  await page.locator("#univ_run_all").click();
  await live.waitFor({timeout:10000});
  await page.screenshot({path:path.join(out,"benchmark-running-zh.png")});
  const running=["zh-CN"];
  for(const locale of locales.filter(l=>l!=="zh-CN")){
    const message=(await setLocale(locale))["Running universal benchmark"]??"Running universal benchmark";
    await page.getByText(message,{exact:true}).waitFor({timeout:10000});
    running.push(locale);
    if(locale==="fr")await page.screenshot({path:path.join(out,"benchmark-running-fr.png")});
  }
  const fr=await setLocale("fr");
  await page.waitForFunction(msg=>document.getElementById("univ_run_summary").textContent.includes(msg),
    fr["Run complete. Review per-engine status and diagnostics."],{timeout:fitTimeout})
    .catch(async err=>{throw Error("Benchmark completion was not displayed: "+await status.textContent(),{cause:err})});
  const completed=[];
  for(const locale of locales){
    const messages=await setLocale(locale);
    const msg=messages["Run complete. Review per-engine status and diagnostics."]??"Run complete. Review per-engine status and diagnostics.";
    await page.waitForFunction(msg=>document.getElementById("univ_run_summary").textContent.includes(msg),msg);
    const table=page.locator("#univ_status_table table.studio-table-lang-"+locale+" tbody tr");
    await table.nth(6).waitFor({timeout:20000});
    const rows=await table.allTextContents();
    completed.push({locale,fitted:rows.filter(s=>s.includes(messages["status:fitted"]??"fitted")).length});
  }
  fs.writeFileSync(path.join(out,"live-benchmark.json"),JSON.stringify({running,completed,summary:await status.textContent(),errors},null,2));
  assert.deepEqual(errors,[]);
  assert(completed.every(x=>x.fitted===7),JSON.stringify(completed));
  console.log("PASS real benchmark: running and complete in all 15 languages, seven fitted engines");
 }finally{await browser.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
