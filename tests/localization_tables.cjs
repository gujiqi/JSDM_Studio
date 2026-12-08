const fs=require("node:fs");
const assert=require("node:assert/strict");
const { chromium }=require("playwright");
const [url,master,report]=process.argv.slice(2);
const engines=["Hmsc","Hmsc-HPC","jSDM","GJAM","spOccupancy","sjSDM","boral"];
const inputs=["hmsc","hmschpc","jsdm","gjam","spocc","sjsdm","boral"];
const benchmarkTables=["univ_preflight_table","univ_status_table","univ_effects_table","univ_predictions_table","univ_associations_table","univ_detection_table","univ_compare_table","univ_comparable_table","univ_files"];
(async()=>{
 const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
 try{
  const page=await browser.newPage(),results=[];
  await page.goto(url,{waitUntil:"networkidle"});
  await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
  const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
  async function go(tab){
    await page.evaluate(tab=>studioNavigate(tab),tab);
    const pane=page.locator('.tab-pane.active[data-value="'+tab+'"]');
    await pane.waitFor();
    await pane.evaluate(e=>{
      e.querySelectorAll("details").forEach(d=>d.open=true);
      e.querySelectorAll(".accordion-button.collapsed").forEach(btn=>btn.click());
    });
  }
  async function table(id,locale){
    const sel="#"+id+" table.studio-table-lang-"+locale;
    await page.locator(sel+" tbody td").first().waitFor({state:"attached",timeout:20000});
    return page.locator(sel).filter({has:page.locator("tbody")}).first();
  }
  const language=async l=>{
    await page.selectOption("#studio-language",l);
    await page.waitForFunction(l=>document.documentElement.lang===l,l);
    return l==="en"?{}:(await page.request.get(url+"/studio-locale-"+l+".json")).json();
  };
  for(const locale of locales){
    const pack=await language(locale), tr=s=>pack[s]??s;
    await go("Compare Models");
    const runs=await table("compare_table",locale);
    assert((await runs.locator("tbody").innerText()).includes(tr("No run folders inspected yet.")));
    await go("Universal Benchmark");
    for(const id of benchmarkTables){
      const dt=await table(id,locale);
      if(id==="univ_status_table") assert((await dt.locator("tbody").innerText()).includes(tr("No universal benchmark output has been generated yet.")));
    }
    await go("Guides");
    const dictionary=await table("parameter_dictionary_table",locale);
    assert((await dictionary.locator("tbody").innerText()).includes(tr("The quantity or process to estimate. This does not set a model formula.")));
    assert((await dictionary.locator("tbody").innerText()).includes("question_template"));
    if(locale!=="en"){
      const placeholder = page.locator("#parameter_dictionary_table .dataTables_scrollHead input[placeholder]").first();
      await page.waitForFunction(text=>document.querySelector("#parameter_dictionary_table .dataTables_scrollHead input[placeholder]")?.placeholder===text,tr("All"));
      assert.equal(await placeholder.getAttribute("placeholder"),tr("All"));
    }
    const filter=page.locator("#parameter_dictionary_table .dataTables_filter input");
    await filter.fill(tr("Question template"));
    await page.waitForFunction(q=>jQuery("#parameter_dictionary_table .dataTables_scrollBody table").DataTable().search()===q,tr("Question template"));
    await page.waitForFunction(()=>!document.querySelector("#parameter_dictionary_table .dataTables_processing")?.checkVisibility());
    assert((await dictionary.locator("tbody").innerText()).includes("question_template"));
    await filter.fill("");
    results.push([locale,"empty tables and localized search"]);
  }
  await page.locator("#parameter_dictionary_download").evaluate(e=>e.scrollIntoView());
  const download = page.waitForEvent("download");
  await page.locator("#parameter_dictionary_download").click();
  const csv = fs.readFileSync(await (await download).path(),"utf8");
  assert.match(csv,/^"workflow","input_id","label","explanation"/);
  assert(csv.includes('"question_template","Question template"'));
  await go("Compare Models");
  for(const [i,engine] of engines.entries()){
    const folder=master+"/03_engine_outputs/"+engine;
    assert(fs.existsSync(folder+"/diagnostics/engine_status.json"));
    const id="#compare_"+inputs[i]+"_dir";
    await page.locator(id).fill(folder);
  }
  await page.locator("#compare_run").click();
  for(const locale of locales){
    const pack=await language(locale);
    const runs=await table("compare_table",locale);
    await runs.locator("tbody tr").filter({hasText:pack["status:fitted"]??"fitted"}).first().waitFor();
    const rows=await runs.locator("tbody tr").allTextContents();
    assert.equal(rows.length,engines.length);
    for(const engine of engines)assert(rows.some(x=>x.startsWith(engine)&&(x.includes(pack["status:fitted"]??"fitted"))));
    results.push([locale,"seven completed engine outputs"]);
  }
  await page.locator("#compare_hmsc_dir").fill(master+"/this-folder-does-not-exist");
  await page.locator("#compare_run").click();
  for(const locale of locales){
    const pack=await language(locale),runs=await table("compare_table",locale);
    await runs.locator("tbody tr").filter({hasText:pack["status:missing_folder"]??"missing_folder"}).first().waitFor();
    results.push([locale,"missing output folder"]);
  }
  fs.writeFileSync(report,JSON.stringify(results,null,2));
  console.log("PASS",results.length,"locale/state checks");
 }finally{await browser.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
