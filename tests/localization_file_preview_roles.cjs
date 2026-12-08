const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report,oldInventory]=process.argv.slice(2);
assert(url && report && oldInventory && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_file_preview_roles.cjs QA_LOOPBACK_URL REPORT BASELINE_INVENTORY");
const read=relative=>fs.readFileSync(path.join(__dirname,"..",relative));
const catalog=read("i18n/reviewed-file-preview-roles-01.psv");
const rows=new Map(catalog.toString("utf8").split(/\r?\n/u).filter(l=>l && !l.startsWith("#"))
  .map(l=>[l.split("|")[0],l.split("|")]));
const registry=read("www/studio-file-preview-roles.json");
const roles=JSON.parse(registry);
const baseline=JSON.parse(fs.readFileSync(oldInventory,"utf8")).inputs;
const declared=Object.values(roles).flatMap(Object.entries);
assert.deepEqual(declared.map(([id])=>id),baseline.map(r=>r.id),"Upload IDs and declaration order changed");
for (const [i,[id,[fileName]]] of declared.entries()) {
  assert.equal(fileName,baseline[i].english.match(/^([\w.]+\.(?:csv|nwk|rds))\s/u)?.[1]??"",id);
}

const tabs={
  Hmsc:["Hmsc Workflow","hmsc"], "Hmsc-HPC":["Hmsc-HPC Workflow","hmschpc"],
  jSDM:["jSDM Workflow","jsdm"], GJAM:["GJAM Workflow","gjam"],
  spOccupancy:["spOccupancy Workflow","spocc"], sjSDM:["s-jSDM Workflow","sjsdm"], boral:["boral Workflow","boral"]
};
const locales=["en","zh-CN","fi","fr","ko","ja","es","pt-BR","de","ru","ar","hi","bn","id","vi"];
const widths=[1180,390];
const values=declared.map(([id,[fileName]])=>({id,fileName}));
const packs=Object.fromEntries(locales.slice(1).map(code=>[code,JSON.parse(read("www/studio-locale-"+code+".json"))]));
const t=(locale,key)=>packs[locale]?.[key]??key;

(async()=>{
  const browser=await chromium.launch({executablePath:process.env.JSDM_BROWSER_PATH});
  try {
    const page=await browser.newPage({viewport:{width:widths[0],height:800}});
    const errors=[];
    page.on("pageerror",error=>errors.push(error.message));
    await page.goto(url,{waitUntil:"networkidle"});
    await page.waitForFunction(()=>window.Shiny?.shinyapp?.isConnected());
    assert.deepEqual(await page.locator("#studio-language option").evaluateAll(es=>es.map(e=>e.value)),locales);
    const checked=locales.map(locale=>({locale,displayed:new Set(),cases:[],dropdownOptionsByWidth:{}}));
    const change=async locale=>{
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const reveal=async locator=>locator.evaluate(node=>{
      node.closest(".accordion-item")?.querySelector(".accordion-button.collapsed")?.click();
      for(let d=node.closest("details");d;d=d.parentElement.closest("details")) d.open=true;
    });
    const upload=async(id,name,body)=>{
      const input=page.locator("#"+id);
      await input.setInputFiles({name,mimeType:"text/csv",buffer:Buffer.from(body)});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const state=async(select,opts,recorded)=>{
      await page.waitForFunction(({select,opts,recorded})=>{
        const sel=document.querySelector(select);
        const all=sel?.selectize?.options;
        return all && sel.value===recorded && Object.keys(all).length===opts.length &&
          opts.every(([value,text])=>all[value]?.[sel.selectize.settings.labelField]===text);
      },{select,opts,recorded},{timeout:12000}).catch(async error=>{
        const actual=await page.locator(select).evaluate(sel=>({
          value:sel.value,
          options:Object.entries(sel.selectize?.options??{}).map(([v,o])=>[v,o[sel.selectize.settings.labelField]])
        })).catch(()=>null);
        throw Error(select+" wanted "+JSON.stringify({recorded,opts})+" got "+JSON.stringify(actual),{cause:error});
      });
    };
    for (const [engine,inputs] of Object.entries(roles)) {
      const [tab,prefix]=tabs[engine], select="#"+prefix+"_file_preview_choice";
      const meta="#"+prefix+"_file_preview_meta", table="#"+prefix+"_file_preview_table";
      await change("en");
      await page.evaluate(tab=>studioNavigate(tab),tab);
      await reveal(page.locator(table));
      const files=Object.entries(inputs).map(([id,[fileName,key]],i)=>({
        id,fileName,key,value:String(i+1),
        uploadedName:i===0?fileName:"Yes - "+id+"-Ärztliche-Daten-001.csv"
      }));
      for (const item of files) await upload(item.id,item.uploadedName,"Message\n"+item.id+"\n");
      const menuLabel=(locale,item)=>{
        const fileHint=item.fileName && item.fileName!==item.uploadedName?" ("+item.fileName+")":"";
        return t(locale,item.key)+fileHint+" - "+item.uploadedName;
      };
      const picker=page.locator(select+" + .selectize-control");
      const selectedItem=picker.locator(".selectize-input .item");
      const button=picker.locator(".selectize-input");
      const menu=picker.locator(".selectize-dropdown");
      let selected="1";
      for (const [index,locale] of locales.entries()) {
        await change(locale);
        const opts=files.map(f=>[f.value,menuLabel(locale,f)]);
        await state(select,opts,selected);
        for (const width of widths) {
          await page.setViewportSize({width,height:800});
          await button.click();
          await menu.waitFor();
          const rendered=await menu.locator("[data-selectable]").evaluateAll(nodes=>
            nodes.map(n=>[n.dataset.value,n.textContent,n.scrollWidth<=n.clientWidth+1]));
          assert.deepEqual(rendered,opts.map(([v,x])=>[v,x,true]),engine+" / "+locale+" / "+width);
          const menuBounds=await menu.boundingBox();
          assert(menuBounds.x>=-1 && menuBounds.x+menuBounds.width<=width+1,engine+" / "+locale+" / "+width);
          await page.keyboard.press("Escape");
          await menu.waitFor({state:"hidden"});
          const fits=await selectedItem.evaluate(e=>e.scrollWidth<=e.clientWidth+1);
          assert(fits,engine+" current option clips at "+width);
          const widths=checked[index].dropdownOptionsByWidth;
          widths[width]=(widths[width]??0)+opts.length;
        }
        for (const f of files) {
          const row=rows.get(f.key);
          if(row) {
            assert.equal(t(locale,f.key),row[index]);
            checked[index].displayed.add(f.key);
          }
          await page.locator(select).evaluate((el,v)=>el.selectize.setValue(v),f.value);
          const role=t(locale,f.key)+(f.fileName?" ("+f.fileName+")":"");
          const expected=[t(locale,"Input")+": "+role,t(locale,"File")+": "+f.uploadedName];
          await page.waitForFunction(({meta,expected})=>{
            const lines=document.querySelector(meta)?.textContent.split("\n")??[];
            return expected.every(line=>lines.includes(line));
          },{meta,expected},{timeout:10000});
          await page.waitForFunction(({table,locale,expected})=>{
            const widget=document.querySelector(table+" table.studio-table-lang-"+locale+":has(tbody)");
            return widget?.querySelector("thead th")?.textContent.trim()==="Message" &&
              widget?.querySelector("tbody td")?.textContent===expected;
          },{table,locale,expected:f.id},{timeout:10000});
          assert.equal(await selectedItem.textContent(), menuLabel(locale,f));
          checked[index].cases.push([engine,f.id,f.key]);
          selected=f.value;
        }
      }
      await page.setViewportSize({width:widths[0],height:800});
      console.log(engine+": "+files.length+" files in "+locales.length+" locales, both widths.");
    }
    assert.deepEqual(errors,[]);
    assert(checked.every(x=>x.displayed.size===rows.size &&
      x.cases.length===values.length && widths.every(w=>x.dropdownOptionsByWidth[w]===values.length)));
    const sha256=bytes=>crypto.createHash("sha256").update(bytes).digest("hex");
    fs.writeFileSync(report,JSON.stringify({sha256:sha256(catalog),registrySha256:sha256(registry), widths,
      sourceMessages:[...rows.keys()],checked:checked.map(x=>({...x,displayed:x.displayed.size})),errors},null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(e=>{console.error(e);process.exitCode=1;});
