const assert=require("node:assert/strict");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");
const registry=require("../www/studio-file-preview-roles.json");

const [url,report]=process.argv.slice(2);
assert(url && report && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_upload_form_inventory.cjs QA_LOOPBACK_URL REPORT");
const forms=[
  ...Object.entries(registry).map(([name,entries])=>({
    tab:(name==="sjSDM"?"s-jSDM":name)+" Workflow",ids:Object.keys(entries)
  })),
  {tab:"Universal Benchmark",source:"empirical",
    ids:["univ_empirical_y","univ_empirical_x","univ_empirical_visits","univ_empirical_new_x","univ_empirical_test_y"]},
  {tab:"Universal Benchmark",source:"upload",ids:["univ_data_zip"]}
];

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage();
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    const locales=await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    const observed={},base=new Map();
    for (const locale of locales) {
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
      const catalog=locale==="en"?{}:
        JSON.parse(fs.readFileSync(path.join(__dirname,"../www/studio-locale-"+locale+".json"),"utf8"));
      const results=[];
      for (const {tab,source,ids} of forms) {
        await page.evaluate(tab=>studioNavigate(tab),tab);
        const pane=page.locator('.tab-pane.active[data-value="'+tab+'"]');
        await pane.waitFor();
        await pane.evaluate(node=>{
          node.querySelectorAll("details").forEach(d=>d.open=true);
          node.querySelectorAll(".accordion-button.collapsed").forEach(b=>b.click());
        });
        if (source) await pane.locator('input[name="univ_data_source"][value="'+source+'"]').check();
        for (const id of ids) {
          const control=pane.locator('[data-studio-control="'+id+'"]');
          await control.waitFor();
          const item=await control.evaluate((node,id)=>{
            const get=selector=>node.querySelector(selector)?.textContent.replace(/\s+/gu," ").trim()??"";
            return {label:get("label"),help:get("#"+id+"-meaning"),accept:node.querySelector("input[type=file]")?.accept??""};
          },id);
          if(locale==="en") base.set(id,item);
          const english=base.get(id);
          assert.equal(item.accept,english.accept,id+" accept types changed");
          assert(item.label,id+" label not found");
          assert.equal(Boolean(item.help),Boolean(english.help),id+" help disappeared during language switch");
          const unchanged=locale==="en"?[]:["label","help"].filter(k=>english[k] && item[k]===english[k]);
          const withoutExactCatalogKey=locale==="en"?[]:["label","help"].filter(k=>english[k] && !catalog[english[k]]);
          results.push({id,page:tab,source:source??"workflow",...item,unchanged,withoutExactCatalogKey});
        }
      }
      assert.equal(results.length,new Set(forms.flatMap(f=>f.ids)).size);
      observed[locale]=results;
      console.log(locale+": "+results.length+" upload controls; unchanged "
        + results.filter(f=>f.unchanged.includes("label")).length+" labels, "
        + results.filter(f=>f.unchanged.includes("help")).length+" descriptions");
    }
    assert.deepEqual(errors,[]);
    fs.writeFileSync(report,JSON.stringify({
      interpretation:"Unchanged text is a review candidate, not a count of confirmed mistakes. Changed text still needs a semantic check.",
      locales,observed,errors
    },null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
