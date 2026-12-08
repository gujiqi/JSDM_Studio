// Record exact English sentences still visible in default panels; no study data is collected.
const fs=require("node:fs");
const {chromium}=require("playwright");
const pages=["Home","Project","Engine Guide","Support","Hmsc Workflow","Hmsc-HPC Workflow","jSDM Workflow","GJAM Workflow","spOccupancy Workflow","s-jSDM Workflow","boral Workflow","Universal Benchmark","Compare Models","Guides"];
async function main(){
  const b=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const p=await b.newPage();
    await p.goto(process.argv[2],{waitUntil:"networkidle"});
    const locs=await p.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    const remaining={},original={};
    for (const l of locs) {
      await p.selectOption("#studio-language",l);
      await p.waitForFunction(x=>document.documentElement.lang===x,l);
      remaining[l]={};
      for(const pg of pages){
        await p.evaluate(x=>window.studioNavigate(x),pg);
        const pane=p.locator('.tab-pane.active[data-value="'+pg+'"]');
        await pane.waitFor();
        const lines=await pane.evaluate(el=>{
          const out=new Set(), w=document.createTreeWalker(el,NodeFilter.SHOW_TEXT);
          for(let t=w.nextNode();t;t=w.nextNode()){
            const e=t.parentElement,s=t.textContent.trim().replace(/\s+/g," ");
            if(!e||!/[a-z]+ [a-z]+ [a-z]+/i.test(s)||e.closest("pre,code,samp,select,textarea,script,style,table,[translate=no]"))continue;
            const r=new Range();r.selectNodeContents(t);
            if(r.getClientRects().length&&getComputedStyle(e).visibility==="visible")out.add(s);
          }
          return [...out];
        });
        if(l==="en")original[pg]=lines;
        else remaining[l][pg]=lines.filter(s=>original[pg].includes(s));
      }
    }
    delete remaining.en;
    fs.writeFileSync(process.argv[3],JSON.stringify(remaining,null,2));
    for(const [l,v] of Object.entries(remaining))console.log(l,new Set(Object.values(v).flat()).size);
  } finally {await b.close();}
}
main().catch(e=>{console.error(e);process.exitCode=1});
