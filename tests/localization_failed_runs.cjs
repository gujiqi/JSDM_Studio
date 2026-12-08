// Run against an isolated QA copy; these are real failed runs with diagnostic outputs.
const assert=require("node:assert/strict");
const fs=require("node:fs");
const {chromium}=require("playwright");
const workflows={
 hmsc:"Hmsc Workflow",hmschpc:"Hmsc-HPC Workflow",jsdm:"jSDM Workflow",gjam:"GJAM Workflow",
 spocc:"spOccupancy Workflow",sjsdm:"s-jSDM Workflow",boral:"boral Workflow"
};
(async()=>{
 const b=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
 try{
   const [url,report]=process.argv.slice(2),p=await b.newPage();
   await p.goto(url,{waitUntil:"networkidle"});
   await p.waitForFunction(()=>Shiny.shinyapp.isConnected());
   await p.selectOption("#studio-language","en");
   await p.waitForFunction(()=>document.documentElement.lang==="en");
   for(const [id,tab] of Object.entries(workflows)){
     await p.evaluate(name=>studioNavigate(name),tab);
     const run=p.locator("#"+id+"_run");
     await run.evaluate(el=>{
       const button=el.closest(".accordion-item")?.querySelector(".accordion-button.collapsed");
       button?.click();
     });
     await run.click();
     await p.waitForFunction(id=>document.querySelector("#"+id+"_run_summary")?.textContent.includes("Status: check_failed"),id,{timeout:35000})
       .catch(async err=>{throw Error(id+" run did not reach check_failed: "+await p.locator("#"+id+"_run_summary").textContent(),{cause:err})});
   }
   const locales=await p.locator("#studio-language option").evaluateAll(e=>e.map(o=>o.value));
   const results=[];
   for(const l of locales){
     await p.selectOption("#studio-language",l);
     await p.waitForFunction(l=>document.documentElement.lang===l,l);
     const pack=l==="en"?{}:await(await p.request.get(url+"/studio-locale-"+l+".json")).json();
     for(const [id,tab] of Object.entries(workflows)){
       await p.evaluate(name=>studioNavigate(name),tab);
       const summary=await p.locator("#"+id+"_run_summary").textContent();
       const expected=pack["status:check_failed"]??"check_failed";
       assert(summary.includes(expected),l+" "+id+": "+summary);
       results.push({locale:l,workflow:id,status:expected});
     }
   }
   fs.writeFileSync(report,JSON.stringify(results,null,2));
   console.log("PASS",results.length,"real failed-run summaries");
 }finally{await b.close()}
})().catch(e=>{console.error(e);process.exitCode=1});
