const assert=require("node:assert/strict");
const crypto=require("node:crypto");
const fs=require("node:fs");
const path=require("node:path");
const {chromium}=require("playwright");

const [url,report,stagePath,fixtureDir]=process.argv.slice(2);
assert(url && report && stagePath && fixtureDir && new URL(url).hostname==="127.0.0.1",
  "Usage: node tests/localization_benchmark_summaries.cjs QA_URL REPORT STAGE_ROOT ZIP_FIXTURES");
const catalog=fs.readFileSync(path.join(__dirname,"../i18n/reviewed-benchmark-summaries-01.psv"));
const rows=catalog.toString("utf8").split(/\r?\n/u).filter(l=>l&&!l.startsWith("#")).map(l=>l.split("|"));
const sourceMessages=rows.map(row=>row[0]);
const fileKey="truth/derived_phylogeny_correlation_reference.csv";
const hash=file=>crypto.createHash("sha256").update(fs.readFileSync(file)).digest("hex");
const stage=fs.realpathSync(stagePath);
const demo=path.join(stage,"examples","universal_benchmark");
const fixture=Array.from({length:10},(_,i)=>["site"+(i+1),i%2,Number(i%3===0)]);
const y="site_id,Home,stream_sp\n"+fixture.map(row=>row.join(",")).join("\n");
const x="site_id,Home\n"+fixture.map(([site],i)=>site+","+(i+1)).join("\n");
const visits="site_id,visit_id,Home,stream_sp\n"+
  fixture.flatMap(([site,a,b])=>[site+",v1,"+a+","+b,site+",v2,0,0",...(site==="site1"?[site+",v3,0,0"]:[])]).join("\n");
const shortStatus="univ_run_summary";
const shortData="univ_data_summary";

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
    assert(rows.every(row=>row.length===locales.length));
    const packs=Object.fromEntries(locales.slice(1).map(code=>[code,JSON.parse(fs.readFileSync(path.join(__dirname,"../www/studio-locale-"+code+".json"),"utf8"))]));
    const observed=locales.map(locale=>({locale,displayed:0,cases:[],widths:[],keys:new Set()}));
    let i=0;
    const language=async locale=>{
      i=locales.indexOf(locale);
      await page.selectOption("#studio-language",locale);
      await page.waitForFunction(l=>document.documentElement.lang===l,locale);
    };
    const t=(key,mark=true)=>{
      const row=rows.find(row=>row[0]===key);
      const value=packs[locales[i]]?.[key]??key;
      if(i!==0) assert(Object.hasOwn(packs[locales[i]],key),"Missing "+key+" / "+locales[i]);
      if(row) {
        assert.equal(value,row[i],key+" / "+locales[i]);
        if(mark) observed[i].keys.add(key);
      }
      return value;
    };
    const line=(key,value)=>t(key)+": "+value;
    const lines=async(id,expected)=>page.waitForFunction(({id,expected})=>{
      const text=document.getElementById(id)?.textContent;
      return text && expected.every(s=>text.trim().split(/\r?\n/u).includes(s));
    },{id,expected},{timeout:15000}).catch(async cause=>{
      throw Error(locales[i]+" / "+id+" wanted "+JSON.stringify(expected)+"; got "+await page.locator("#"+id).textContent(),{cause});
    });
    const every=async(name,check)=>{
      for(const locale of locales) {
        await language(locale);
        await check();
        observed[i].cases.push(name);
      }
      await language("en");
      fs.writeFileSync(report+".partial",JSON.stringify({
        scope:"Partial suite evidence, not a complete checkpoint",
        checked:observed.map(row=>({...row,keys:[...row.keys]})),errors
      },null,2)+"\n");
      console.log("Verified benchmark summary:",name);
    };
    const narrow=async()=>{
      const width=390;
      await page.setViewportSize({width,height:800});
      await page.waitForFunction(()=>[...document.querySelectorAll(".studio-benchmark-summary")].filter(e=>e.getClientRects().length)
        .every(e=>e.scrollWidth<=e.clientWidth+1 && e.getBoundingClientRect().left>=-1 && e.getBoundingClientRect().right<=innerWidth+1));
      observed[i].widths.push(width);
      await page.setViewportSize({width:1180,height:800});
    };
    await language("en");
    await page.evaluate(()=>{
      studioNavigate("Universal Benchmark");
      const pane=document.querySelector('.tab-pane[data-value="Universal Benchmark"]');
      pane.querySelectorAll(".accordion-button.collapsed").forEach(button=>button.click());
      pane.querySelectorAll("details").forEach(d=>d.open=true);
    });
    const mode=value=>page.locator('input[name="univ_data_source"][value="'+value+'"]');
    const setMode=value=>mode(value).check();
    const upload=async(suffix,body)=>{
      const id="univ_empirical_"+suffix;
      await page.locator("#"+id).setInputFiles({name:suffix+".csv",mimeType:"text/csv",buffer:Buffer.from(body+"\n")});
      await page.locator("#"+id+"_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const zip=async(name)=>{
      await page.locator("#univ_data_zip").setInputFiles(path.join(fixtureDir,name));
      await page.locator("#univ_data_zip_progress .progress-bar").getByText("Upload complete",{exact:true}).waitFor({state:"attached"});
    };
    const command=id=>page.locator("#"+id).click();
    await setMode("empirical");
    await every("observed awaiting validation",async()=>{
      for(const [code,key] of Object.entries({synthetic:"Simulate data",builtin:"Demonstration case",upload:"Import benchmark ZIP"}))
        await mode(code).locator("..").getByText(t(key),{exact:true}).first().waitFor();
      await lines(shortData,[t("No observed data checked yet.")]);
      await lines(shortStatus,[line("Status",t("Waiting")),line("Result mode",t("None yet"))]);
      assert(await mode("empirical").isChecked());
    });
    await upload("y",y);
    await upload("x",x);
    await command("univ_empirical_check");
    const observedRows=()=>[line("Training sites",10),line("Species",2),line("Design matrix columns",1)];
    await every("observed without repeats or independent observations",async()=>{
      await lines(shortData,[...observedRows(),line("Prediction sites",0),line("Independent test observations",t("No")),
        t("spOccupancy requires observed repeat surveys.")]);
      await lines(shortStatus,[line("Status",t("Observed inputs passed checks"))]);
    });
    await upload("visits",visits);
    await upload("new_x","site_id,Home\nnew,8.5");
    await upload("test_y","site_id,Home,stream_sp\nnew,0,1");
    await command("univ_empirical_check");
    await every("observed with repeats and independent observations",async()=>{
      await lines(shortData,[...observedRows(),line("Prediction sites",1),line("Independent test observations",t("Yes")),
        "spOccupancy: "+line("Observed visits per site","2-3")]);
    });
    await setMode("synthetic");
    await every("simulation not generated",async()=>{
      await lines(shortData,[t("Benchmark data have not been generated yet.")]);
      await lines("univ_matrix_summary",[t("No two-structure matrix has been run in this session.")]);
    });
    await command("univ_generate");
    await page.waitForFunction(()=>document.getElementById("univ_run_summary")?.textContent.includes("Status: Data generated"),null,{timeout:60000});
    const readValue=async(id,key)=>{
      const row=(await page.locator("#"+id).textContent()).trim().split(/\r?\n/u).find(s=>s.startsWith(key+": "));
      assert(row,key);
      return row.slice(key.length+2);
    };
    const simFolder=await readValue(shortData,"Data folder");
    const simStatusFolder=await readValue(shortStatus,"Benchmark data");
    assert.equal(fs.realpathSync(simFolder),fs.realpathSync(simStatusFolder));
    const simStats=Object.fromEntries(await Promise.all(["Sites","Species","Predictor columns","Trait columns","Simulation truth files"]
      .map(async k=>[k,await readValue(shortData,k)])));
    const escapedDemo=demo.replace(/\\/gu,"/");
    await every("simulation generated",async()=>{
      await lines(shortStatus,[line("Status",t("Data generated")),line("Benchmark data",simStatusFolder)]);
      await lines(shortData,[line("Data folder",simFolder),line("Data source",i===0?"Simulated data":t("mode:simulation")),
        line("Generating structure",t("Latent probit structure")+" (probit_latent)"),line("Package-native simulation",t("No")),
        ...Object.entries(simStats).map(([k,v])=>line(k,v))]);
      await narrow();
    });
    await setMode("builtin");
    const select=page.locator("#univ_builtin_case");
    await select.waitFor({state:"attached"});
    await page.waitForFunction(()=>Boolean(document.getElementById("univ_builtin_case")?.value));
    const chosen=await select.inputValue();
    assert.equal(chosen,escapedDemo);
    await command("univ_use_builtin");
    await every("built-in packaged case",async()=>{
      await lines(shortStatus,[line("Status",t("Using built-in case {case}").replace("{case}","universal_benchmark"))]);
      await lines(shortData,[line("Data folder",escapedDemo),line("Data source",t("Demonstration case"))]);
      await page.locator("#univ_builtin_case_ui").getByText(t("Built-in simulation example"),{exact:true}).waitFor();
      assert.equal(await select.inputValue(),chosen);
    });
    await setMode("upload");
    const inventory=[];
    await every("ZIP required-files table",async()=>{
      const selector="#univ_required_files table.studio-table-lang-"+locales[i]+":has(tbody)";
      const table=page.locator(selector);
      await table.waitFor();
      await table.evaluate(el=>window.jQuery(el).DataTable().page.len(50).draw());
      await page.waitForFunction(s=>document.querySelectorAll(s+" tbody tr").length===28,selector);
      const tableRows=await table.locator("tbody tr").evaluateAll(els=>els.map(row=>[row.cells[0].textContent,row.cells[1].textContent]));
      assert.equal(tableRows.find(row=>row[0]===fileKey)?.[1],t("Derived phylogenetic correlation reference"));
      const names=tableRows.map(row=>row[0]).sort();
      assert.equal(names.length,28);
      assert.equal(new Set(names).size,28);
      if(inventory.length) assert.deepEqual(names,inventory);
      else inventory.push(...names);
    });
    await zip("benchmark-summary-missing-reference.zip");
    await every("ZIP rejected for missing reference",async()=>{
      await command("univ_import_zip");
      const expected=t("The benchmark ZIP is incomplete. Examples of missing files: {files}").replace("{files}",fileKey);
      await page.locator(".shiny-notification-content-text").getByText(expected,{exact:true}).last().waitFor();
      await page.locator(".shiny-notification-close").evaluateAll(buttons=>buttons.forEach(button=>button.click()));
    });
    await zip("benchmark-summary-complete.zip");
    await command("univ_import_zip");
    await lines(shortStatus,["Status: Uploaded benchmark ZIP imported"]);
    const imported=await readValue(shortData,"Data folder");
    const extract=fs.realpathSync(imported);
    const rel=path.relative(stage,extract);
    assert(!path.isAbsolute(rel) && rel.startsWith("qa-temp"+path.sep),rel);
    const compared=inventory.filter(file=>file!=="truth/data_generation_config.yml");
    for(const file of compared) assert.equal(hash(path.join(extract,file)),hash(path.join(demo,file)),file);
    await every("ZIP accepted, missing optional generating structure metadata",async()=>{
      await lines(shortStatus,[line("Status",t("Uploaded benchmark ZIP imported")),line("Benchmark data",imported)]);
      await lines(shortData,[line("Data folder",imported),line("Data source",t("Imported ZIP")),line("Generating structure",t("Not recorded"))]);
      assert(await mode("upload").isChecked());
    });
    assert.deepEqual(errors,[]);
    for(const row of observed) {
      assert.deepEqual([...row.keys].sort(),sourceMessages.slice().sort(),row.locale);
      row.displayed=row.keys.size;
      delete row.keys;
    }
    fs.writeFileSync(report,JSON.stringify({
      sha256:crypto.createHash("sha256").update(catalog).digest("hex"),
      sourceMessages,checked:observed,errors,zipContract:inventory,unchangedExtractedFiles:compared,simStats
    },null,2)+"\n");
  } finally {
    await browser.close();
  }
})().catch(error=>{console.error(error);process.exitCode=1;});
