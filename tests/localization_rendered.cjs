// Run only against an isolated QA process with a separate preferences file.
const fs = require("node:fs");
const path = require("node:path");
const assert = require("node:assert/strict");
const {chromium} = require("playwright");
const pages = ["Home","Project","Engine Guide","Support","Hmsc Workflow","Hmsc-HPC Workflow","jSDM Workflow","GJAM Workflow","spOccupancy Workflow","s-jSDM Workflow","boral Workflow","Universal Benchmark","Compare Models","Guides"];
const engines = ["hmsc","hmschpc","jsdm","gjam","spocc","sjsdm","boral"];
const packageNames = ["Hmsc","Hmsc-HPC","jSDM","GJAM","spOccupancy","sjSDM","boral"];
const replayKey = "Start with used_config.yml, input snapshots, diagnostics/engine_status.json and the exported replay script. Engine-specific files can be absent or contain NA when an output is unavailable. A ZIP is not proof that the model converged.";
const reviewedDir = path.join(__dirname, "../i18n");
const reviewedText = new Set(fs.readdirSync(reviewedDir).filter(name => /^reviewed-.+\.psv$/.test(name))
  .flatMap(name => fs.readFileSync(path.join(reviewedDir,name),"utf8").split(/\r?\n/)
    .filter(line => line && !line.startsWith("#")).map(line => line.split("|",1)[0])));
const normalize = value => value.trim().replace(/\s+/gu," ");
async function main(){
  const b=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const p=await b.newPage(), errors=[];
    p.on("pageerror",e=>errors.push(e.message));
    await p.goto(process.argv[2],{waitUntil:"networkidle"});
    await p.waitForFunction(()=>Shiny.shinyapp.isConnected());
    assert.equal(await p.locator("html").getAttribute("translate"),"no");
    assert.equal(await p.locator('meta[name="google"]').getAttribute("content"),"notranslate");
    const locales=await p.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value));
    async function lang(l){
      await p.selectOption("#studio-language",l);
      await p.waitForFunction(l=>document.documentElement.lang===l,l);
    }
    async function go(name){
      await p.evaluate(name=>studioNavigate(name),name);
      const pane=p.locator('.tab-pane.active[data-value="'+name+'"]');
      await pane.waitFor();
      await pane.evaluate(async e=>{
        // Some accordions are still transitioning when navigation finishes.
        // Retry expansion after Bootstrap completes the pending transition.
        for(let attempt=0;attempt<8;attempt++){
          e.querySelectorAll("details:not([open])").forEach(d=>d.open=true);
          const buttons=[...e.querySelectorAll(".accordion-button.collapsed")];
          if(!buttons.length&&!e.querySelector(".accordion-collapse.collapsing"))break;
          for(const btn of buttons){
            const panel=document.getElementById(btn.getAttribute("aria-controls"));
            if(!panel?.classList.contains("collapsing"))btn.click();
          }
          await new Promise(resolve=>setTimeout(resolve,100));
        }
      });
      return pane;
    }
    await lang("en");
    await go("Project");
    await p.fill("#project_name","Home");
    await p.waitForFunction(()=>document.querySelector("#project_metadata_table tbody")?.innerText.includes("Home"));
    const baseline={},suspects={},failures=[],folded={},baselineChoices={},choices={},reviewedChecks={};
    for(const l of locales){
      await lang(l); suspects[l]={}; folded[l]={}; choices[l]={};
      const expectedPack=l==="en"?{}:require(path.join(__dirname,"../www/studio-locale-"+l+".json"));
      reviewedChecks[l]=0;
      for(const [i,name] of packageNames.entries()){
        const link=p.locator('#main_nav .dropdown-menu a[data-value="'+pages[i+4]+'"]');
        assert.equal((await link.textContent()).trim(),name);
        assert.equal((await link.locator("[translate=no]").textContent()).trim(),name);
      }
      for(const [i,pg] of pages.entries()){
        const pane=await go(pg), eng=engines[i-4];
        if(pg==="Engine Guide") await p.locator("#comparison_meaning_table tbody td").first().waitFor({state:"attached"});
        if(eng) await p.waitForFunction(id=>document.querySelector("#"+id+"_check_messages")?.textContent.trim(),eng);
        if(eng) await p.locator("#"+eng+"_data_table tbody td").first().waitFor({state:"attached"});
        if(eng==="spocc" || eng==="hmschpc"){
          const model = eng==="spocc" ? "spOccupancy" : "Hmsc-HPC";
          for(const [id, key] of [[eng+"_activity", "No "+model+" activity yet."],[eng+"_log","No original diagnostic output yet."]]){
            await p.waitForFunction(({id, text})=>document.getElementById(id)?.textContent.trim()===text,
              {id, text:expectedPack[key] ?? key});
          }
        }
        const rendered = await pane.evaluate((el, locale) => Promise.all(Array.from(el.querySelectorAll(".datatables"))
          .filter(x=>x.getClientRects().length && x.querySelector("table")).map(x=>{
            const sel="table.studio-table-lang-"+CSS.escape(locale)+" tbody td";
            if(x.querySelector(sel))return null;
            return new Promise(resolve=>{
              const observer=new MutationObserver(()=>{if(x.querySelector(sel))finish(null);});
              const timeout=setTimeout(()=>finish({
                id:x.id, hidden:Shiny.shinyapp.$inputValues[".clientdata_output_"+x.id+"_hidden"],
                lang:Shiny.shinyapp.$inputValues.studio_ui_locale,
                tables:[...x.querySelectorAll("table")].map(t=>[t.className,!!t.querySelector("tbody td")]),
                text:x.textContent.slice(0,160)
              }),15000);
              function finish(ok){observer.disconnect();clearTimeout(timeout);resolve(ok);}
              observer.observe(x,{childList:true,subtree:true});
            });
          })),l);
        assert(rendered.every(x=>!x),l+" "+pg+" stale table: "+JSON.stringify(rendered.filter(Boolean)));
        if(pg==="Project") assert.equal(await p.locator("#project_metadata_table tbody tr").filter({has:p.locator("td:nth-child(2)",{hasText:/^Home$/})}).count(),1);
        const {lines,sections,closed,options}=await pane.evaluate(el=>{
          const lines=new Set(), sections={}, add=(s,e)=>{
            s=s?.trim().replace(/\s+/g," ");
            if(!s)return;
            lines.add(s);
            const owner=e.closest(".accordion-item");
            const name=owner?.getAttribute("data-value") ?? "(outside accordions)";
            (sections[name]??=new Set()).add(s);
          };
          const w=document.createTreeWalker(el,NodeFilter.SHOW_TEXT);
          for(let t=w.nextNode();t;t=w.nextNode())if(!t.parentElement.closest("script,style,svg,textarea,code,kbd,select.selectized"))for(const s of t.data.split("\n"))add(s,t.parentElement);
          for(const e of el.querySelectorAll("[placeholder],[title],[aria-label]"))for(const a of ["placeholder","title","aria-label"])add(e.getAttribute(a),e);
          const closed=Array.from(el.querySelectorAll("details:not([open]),.accordion-button.collapsed")).map(e=>e.textContent.trim().slice(0,100));
          const options=Object.fromEntries([...el.querySelectorAll("select.selectized")].filter(s=>s.selectize).map(s=>[
            s.id,Object.fromEntries(Object.entries(s.selectize.options).map(([v,opt])=>[v,opt[s.selectize.settings.labelField]]))
          ]));
          return {lines:[...lines],sections:Object.fromEntries(Object.entries(sections).map(([k,v])=>[k,[...v]])),closed,options};
        });
        assert.deepEqual(closed,[],l+" "+pg+" collapsed sections");
        if(l==="en"){
          baseline[pg]=new Set(lines);
          baselineChoices[pg]=options;
        }
        else {
          const unchanged=s=>/[A-Za-z]{2}/.test(s) && baseline[pg].has(s);
          suspects[l][pg]=lines.filter(unchanged);
          folded[l][pg]=Object.fromEntries(Object.entries(sections).map(([k,v])=>[k,v.filter(unchanged)]));
          const found=new Set(lines);
          for(const src of reviewedText){
            if(!baseline[pg].has(src))continue;
            const target=expectedPack[src];
            if(!target || target===src || !found.has(normalize(target))) failures.push([l,pg,"Reviewed text not rendered",src]);
            else reviewedChecks[l]++;
          }
          choices[l][pg]=Object.fromEntries(Object.entries(options).map(([id,items])=>[
            id,Object.values(Object.fromEntries(Object.entries(items).filter(([v,label])=>label && label===baselineChoices[pg]?.[id]?.[v])))
          ]).filter(([,labels])=>labels.length));
        }
        if(pg==="Guides"){
          const expected=l==="en"?replayKey:await p.evaluate(async ({l,key})=>(await(await fetch("studio-locale-"+l+".json")).json())[key],{l,key:replayKey});
          assert(expected && (await pane.textContent()).includes(expected),l+" replay guide");
        }
        if(eng && l!=="en"){
          const state=await p.locator("#"+eng+"_check_messages").textContent();
          if(state.includes("data have not been checked yet"))failures.push([l,eng,state]);
          const pack=await p.evaluate(async l=>{
            const c=window.__qaLocalePacks??=(Object.create(null));
            return c[l]??=(await(await fetch("studio-locale-"+l+".json")).json());
          },l);
          assert.equal((await p.locator("#"+eng+"_data_table thead th").first().innerText()).trim(),pack.File,l+" "+eng+" file header");
          const firstRow=await p.locator("#"+eng+"_data_table tbody tr").first().textContent();
          assert(firstRow.includes(pack["Not uploaded or unreadable"]),l+" "+eng+" file status");
          assert((await p.locator("#"+eng+"_run_summary").textContent()).includes(pack.Waiting),l+" "+eng+" summary");
        }
      }
    }
    await lang("en");
    const missing={};
    for(const [i,eng] of engines.entries()){
      await go(pages[i+4]);
      await p.locator("#"+eng+"_check").evaluate(e=>e.click());
      await p.waitForFunction(id=>{const v=document.querySelector("#"+id+"_check_messages")?.textContent;return v&&!v.includes("not been checked yet")},eng);
      missing[eng]=await p.locator("#"+eng+"_check_messages").textContent();
    }
    const live={};
    for(const l of locales){
      await lang(l);live[l]={};
      for(const eng of engines){
        const lines=(live[l][eng]=await p.locator("#"+eng+"_check_messages").textContent()).split("\n");
        assert.equal(lines.length,missing[eng].split("\n").length,l+" "+eng+" line count");
        if(l!=="en")for(const line of missing[eng].split("\n"))if(lines.includes(line))failures.push([l,eng,line]);
      }
    }
    await go("Hmsc Workflow");
    await p.locator("#hmsc_Y_file").setInputFiles({name:"language-check.csv",mimeType:"text/csv",buffer:Buffer.from("Field,Status\nHome,Waiting\n")});
    await p.waitForFunction(()=>document.querySelector("#hmsc_file_preview_table tbody")?.textContent.includes("Waiting"));
    for(const l of locales){
      await lang(l);
      const t="#hmsc_file_preview_table table.studio-table-lang-"+l;
      await p.locator(t+" tbody td").first().waitFor({state:"attached"});
      const preview=await p.locator(t+" tbody tr").first().evaluate(tr=>({
        name:tr.closest("table").tHead.rows[0].cells[0].textContent.trim(),
        values:[...tr.cells].map(cell=>cell.textContent.trim())
      }));
      assert.equal(preview.name,"Field");
      assert.deepEqual(preview.values,["Home","Waiting"]);
    }
    fs.writeFileSync(process.argv[3],JSON.stringify({suspects,folded,choices,missing,live,reviewedChecks,failures,errors},null,2));
    assert.deepEqual(errors,[]);assert.deepEqual(failures,[]);
    const counts=Object.fromEntries(Object.entries(suspects).filter(([l])=>l!=="en")
      .map(([l,pages])=>[l,new Set(Object.values(pages).flat().filter(s=>s.split(" ").length>=7)).size]));
    console.log("Unchanged seven-word candidates",JSON.stringify(counts));
    if(process.env.JSDM_STRICT_LOCALIZATION==="1")assert(Object.values(counts).every(n=>n===0),
      "Unchanged English candidates require review before release; see the JSON report.");
    console.log("PASS: "+locales.length+" locales, "+pages.length+" pages, seven empty-input validations; unchanged English candidates include intentional identifiers and cognates.");
  }finally{await b.close()}
}
main().catch(e=>{console.error(e);process.exitCode=1});
